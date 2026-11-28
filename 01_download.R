# 01_download.R
# Downloads the public inputs for every metro area listed in config/metros.csv.
# Run from the project folder:  source("01_download.R")
# Uses base R and data.table. Files already present are not downloaded again.

source("common.R")
need_packages(c("data.table", "R.utils"))
library(data.table)

rows <- list()
add <- function(source, url, dest) rows[[length(rows) + 1]] <<- data.frame(source = source, url = url, dest = file.path(raw, dest))

# Step 1. Geography crosswalks for all states. These identify the blocks, tracts, counties
#         and states of every metro area, so no list of states has to be typed by hand.
all_states <- tolower(c(state.abb, "DC"))
for (st in all_states) {
  f <- sprintf("%s_xwalk.csv.gz", st)
  add("lodes_xwalk", sprintf("%s/%s/%s", lodes_url, st, f), file.path("lodes", "xwalk", f))
}
download_list(do.call(rbind, rows), "download_manifest_crosswalks.csv")

# Step 2. Find the states of each metro area and check the metro codes against the crosswalks
metros <- read_metros()
have <- all_states[file.exists(file.path(raw, "lodes", "xwalk", paste0(all_states, "_xwalk.csv.gz")))]
xw <- rbindlist(lapply(have, function(st) {
  d <- fread(file.path(raw, "lodes", "xwalk", paste0(st, "_xwalk.csv.gz")),
             select = c("st", "stusps", "stname", "cty", "trct", "cbsa", "cbsaname"), colClasses = "character")
  unique(d[cbsa %in% metros$cbsa])
}))
not_found <- metros$cbsa[!metros$cbsa %in% xw$cbsa]
if (length(not_found) > 0) stop("Metro codes not found in the crosswalks: ", paste(not_found, collapse = ", "))

definitions <- xw[, .(name_in_lodes = cbsaname[1], states = paste(sort(unique(stusps)), collapse = " "),
                      counties = uniqueN(cty), tracts = uniqueN(trct)), by = cbsa]
definitions <- merge(as.data.table(metros), definitions, by = "cbsa")
dir.create(derived, recursive = TRUE, showWarnings = FALSE)
fwrite(definitions, file.path(derived, "metro_definitions.csv"))
cat("\nMetro areas as defined in the LODES crosswalks. Check that each name is the one intended.\n")
print(definitions[, .(short, name_in_lodes, states, counties, tracts)])

ms <- unique(merge(as.data.table(metros), xw[, .(cbsa, st = tolower(stusps), fips = st, stname)], by = "cbsa"))
fwrite(ms, file.path(derived, "metro_states.csv"))
states <- sort(unique(ms$st))
fips   <- sort(unique(ms$fips))
cat("\nStates needed:", toupper(paste(states, collapse = " ")), "\n\n")

# Step 3. Everything else, for the states that the metro areas span
rows <- list()

# LODES workplace files (jobs by block and industry), three job types
for (st in states) for (jt in job_types) for (yr in years) {
  f <- sprintf("%s_wac_S000_%s_%d.csv.gz", st, jt, yr)
  add("lodes_wac", sprintf("%s/%s/wac/%s", lodes_url, st, f), file.path("lodes", "wac", f))
}
# LODES residence files (employed residents by home block), all jobs
for (st in states) for (yr in years) {
  f <- sprintf("%s_rac_S000_JT00_%d.csv.gz", st, yr)
  add("lodes_rac", sprintf("%s/%s/rac/%s", lodes_url, st, f), file.path("lodes", "rac", f))
}
# Census 2020 tract boundaries
for (fp in fips) {
  f <- sprintf("tl_2020_%s_tract.zip", fp)
  add("tiger_tract", paste0("https://www2.census.gov/geo/tiger/TIGER2020/TRACT/", f), file.path("tiger", f))
}
# QCEW annual averages by area for the LODES years, and quarterly files from 2024 onward
for (yr in years) {
  f <- sprintf("%d_annual_by_area.zip", yr)
  add("qcew_annual", sprintf("https://data.bls.gov/cew/data/files/%d/csv/%s", yr, f), file.path("qcew", f))
}
for (yr in 2024:2026) {
  f <- sprintf("%d_qtrly_by_area.zip", yr)
  add("qcew_quarterly", sprintf("https://data.bls.gov/cew/data/files/%d/csv/%s", yr, f), file.path("qcew", f))
}
# FHFA annual house price index by census tract (single-family homes, repeat sales)
add("fhfa_hpi_tract", "https://www.fhfa.gov/hpi/download/annually/hpi_at_bdl_tract.csv",
    file.path("prices", "hpi_at_bdl_tract.csv"))

download_list(do.call(rbind, rows), "download_manifest.csv")
