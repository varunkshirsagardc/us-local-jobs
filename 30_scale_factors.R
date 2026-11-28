# 30_scale_factors.R
# Factors that bring LODES jobs into line with the BLS Quarterly Census of Employment and Wages (QCEW).
# Run from the project folder:  source("30_scale_factors.R")
#
# Private jobs are scaled. Government jobs are left as LODES records them.
#
#   private factor   QCEW private employment divided by LODES private jobs (job type JT02), for every county
#                    of the study areas and every year. Every private block of the county is multiplied by it.
#                    A factor outside factor_range is taken to mean that LODES has no usable data for that
#                    county and year. It is set to 1 and the case is listed.
#
#   government       LODES government jobs (all jobs less private jobs) are not scaled. The difference from
#                    QCEW is concentrated at particular sites: federal jobs that LODES does not cover are
#                    mostly at military and intelligence installations, and some local governments report all
#                    their employees at one address. Spreading such a difference over every government block of
#                    a county would misplace it. The table instead records government_not_placed for each county
#                    and year: QCEW government employment less LODES government jobs. A positive value is jobs
#                    that exist in the county and that LODES places nowhere. A negative value is jobs that LODES
#                    places in the county and that QCEW counts elsewhere.
#
# With this rule, scaled private jobs plus LODES government jobs plus government_not_placed equal the QCEW
# total of each county and year.
#
# The factors are applied by read_jobs() in common.R, which every later script uses to read jobs by block.
#
# Limitations: the difference in private jobs between the sources is assumed to be spread evenly across the
# private blocks of a county; QCEW is an annual average and LODES refers to the start of the second quarter.
#
# Output, in data/derived: scale_factors.csv

source("common.R")
need_packages(c("data.table", "R.utils"))
library(data.table)

counties <- unique(as.data.table(area_table())[, .(cty, ctyname, st)])
states <- sort(unique(counties$st))
factor_range <- c(0.5, 2)   # a private factor outside this range is set to 1 and listed

factors <- rbindlist(lapply(years, function(yr) {
  zip <- file.path(raw, "qcew", sprintf("%d_annual_by_area.zip", yr))
  work <- c(wac_files(states, "JT00", yr), wac_files(states, "JT02", yr))
  if (!file.exists(zip) || !all(file.exists(work))) { cat(yr, ": a file is missing, year left out\n"); return(NULL) }
  cat("Reading", yr, "\n")
  inside <- unzip(zip, list = TRUE)$Name
  pick <- inside[sub(".*annual ([0-9A-Z]{5}) .*", "\\1", inside) %in% counties$cty]
  folder <- file.path(tempdir(), paste0("qcew_", yr))
  unzip(zip, files = pick, exdir = folder)
  q <- rbindlist(lapply(file.path(folder, pick), function(f) {
    d <- fread(f, select = c("area_fips", "own_code", "agglvl_code", "annual_avg_emplvl"), colClasses = list(character = "area_fips"))
    d[agglvl_code %in% c(70, 71), .(cty = area_fips, own_code, jobs = as.numeric(annual_avg_emplvl))]
  }))
  q <- q[, .(qcew_all = sum(jobs[own_code == 0]), qcew_private = sum(jobs[own_code == 5])), by = cty]
  by_county <- function(jt) rbindlist(lapply(wac_files(states, jt, yr), function(f) {
    d <- fread(f, select = c("w_geocode", "C000"), colClasses = list(numeric = "w_geocode"))
    d[, .(jobs = sum(C000)), by = .(cty = sprintf("%05d", as.integer(floor(w_geocode / 1e10))))]
  }))
  x <- merge(q, by_county("JT00")[, .(cty, lodes_all = jobs)], by = "cty")
  x <- merge(x, by_county("JT02")[, .(cty, lodes_private = jobs)], by = "cty")
  x[, year := yr]
  x
}))
factors[, private_factor := qcew_private / lodes_private]
bad <- factors[!is.finite(private_factor) | private_factor < factor_range[1] | private_factor > factor_range[2]]
factors[!is.finite(private_factor) | private_factor < factor_range[1] | private_factor > factor_range[2], private_factor := 1]
factors[, government_factor := 1]
factors[, lodes_government := lodes_all - lodes_private]
factors[, qcew_government := qcew_all - qcew_private]
factors[, government_not_placed := round(qcew_government - lodes_government)]
factors <- merge(counties[, .(cty, ctyname)], factors, by = "cty")
setorder(factors, cty, year)
fwrite(factors[, .(cty, ctyname, year, lodes_all, lodes_private, lodes_government, qcew_all, qcew_private, qcew_government,
                   private_factor = round(private_factor, 4), government_factor, government_not_placed)], file.path(derived, "scale_factors.csv"))

cat("\nCounties and years in the table:", nrow(factors), "\n")
if (nrow(bad) > 0) { cat("\nPrivate factor outside the range, set to 1:\n"); print(bad[, .(cty, year, lodes_private, qcew_private)]) }
cat("\nPrivate factor, distribution across counties and years\n"); print(round(quantile(factors$private_factor, c(0, .05, .25, .5, .75, .95, 1)), 3))
latest <- factors[year == max(year)]
cat("\nGovernment jobs in", max(factors$year), ": QCEW", round(sum(latest$qcew_government)), ", LODES", round(sum(latest$lodes_government)),
    ", not placed", sum(latest$government_not_placed), "\n")
cat("\nCounties with the largest government_not_placed in the latest year, positive and negative\n")
print(latest[order(-abs(government_not_placed))][1:25, .(ctyname, qcew_government = round(qcew_government), lodes_government, government_not_placed)])
cat("\nThe table is in", file.path(derived, "scale_factors.csv"), "\n")
