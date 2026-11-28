# 02_build_panels.R
# Builds the tract panel for every metro area in config/metros.csv.
# Run from the project folder:  source("02_build_panels.R")
# A metro area whose panel already exists is skipped. Delete its folder in data/derived to rebuild it.
# Outputs, in data/derived/<metro>: tract_panel.csv, tract_attributes.csv, tracts.gpkg,
#   totals_by_year.csv, totals_by_county.csv, panel_summary.txt

source("common.R")
need_packages(c("data.table", "R.utils", "sf"))
library(data.table)
library(sf)

industries <- sprintf("CNS%02d", 1:20)
job_cols   <- c("C000", industries)
metros     <- read_areas()
tiger_dir  <- file.path(raw, "tiger", "unzipped")

for (m in seq_len(nrow(metros))) {
  short <- metros$short[m]
  out   <- metro_dir(short)
  ms     <- metro_states(short)
  states <- ms$st
  # Years in which every state of the metro area has all three job types
  use_years <- complete_years(function(yr) unlist(lapply(job_types, function(jt) wac_files(states, jt, yr))))
  if (length(use_years) == 0) { cat(short, ": workplace files missing for every year, run 01_download.R again\n"); next }
  if (built_through(file.path(out, "totals_by_year.csv")) >= max(use_years)) { cat(short, ": already built\n"); next }
  zips   <- file.path(raw, "tiger", sprintf("tl_2020_%s_tract.zip", unique(ms$fips)))
  if (!all(file.exists(zips))) { cat(short, ": tract boundary files missing, run 01_download.R again\n"); next }
  cat(short, ": building\n")

  # Blocks in the metro area
  blocks <- rbindlist(lapply(states, function(st) {
    fread(file.path(raw, "lodes", "xwalk", paste0(st, "_xwalk.csv.gz")),
          select = c("tabblk2020", "cty", "ctyname", "trct", "cbsa", "blklatdd", "blklondd"), colClasses = "character")
  }))
  blocks <- blocks[cty %in% area_counties(short)]
  blocks[, blklatdd := as.numeric(blklatdd)]
  blocks[, blklondd := as.numeric(blklondd)]
  setnames(blocks, c("tabblk2020", "trct"), c("block", "tract"))

  # Jobs by tract, year and job type. Block totals for all jobs are kept for the centroids.
  tract_rows <- list()
  block_rows <- list()
  for (yr in use_years) for (jt in job_types) for (st in states) {
    d <- fread(wac_files(st, jt, yr), select = c("w_geocode", job_cols), colClasses = list(character = "w_geocode"))
    d <- merge(d, blocks[, .(block, tract, blklatdd, blklondd)], by.x = "w_geocode", by.y = "block")
    a <- d[, lapply(.SD, sum), by = tract, .SDcols = job_cols]
    a[, job_type := jt]
    a[, year := yr]
    tract_rows[[length(tract_rows) + 1]] <- a
    if (jt == "JT00") block_rows[[length(block_rows) + 1]] <- d[, .(block = w_geocode, tract, C000, blklatdd, blklondd)]
  }
  panel <- rbindlist(tract_rows)
  setcolorder(panel, c("tract", "year", "job_type"))
  setorder(panel, tract, job_type, year)
  fwrite(panel, file.path(out, "tract_panel.csv"))

  # Job-weighted centroid of each tract, pooled over all years so that it is fixed over time
  bl <- rbindlist(block_rows)[, .(C000 = sum(C000), blklatdd = blklatdd[1], blklondd = blklondd[1]), by = .(block, tract)]
  cent <- bl[C000 > 0, .(lat_jobs = weighted.mean(blklatdd, C000), lon_jobs = weighted.mean(blklondd, C000),
                         mean_jobs = sum(C000) / length(use_years)), by = tract]

  # Tract boundaries
  for (fp in unique(ms$fips)) {
    if (!file.exists(file.path(tiger_dir, sprintf("tl_2020_%s_tract.shp", fp))))
      unzip(file.path(raw, "tiger", sprintf("tl_2020_%s_tract.zip", fp)), exdir = tiger_dir)
  }
  tracts <- do.call(rbind, lapply(unique(ms$fips), function(fp)
    st_read(file.path(tiger_dir, sprintf("tl_2020_%s_tract.shp", fp)), quiet = TRUE)[, c("GEOID", "ALAND", "AWATER")]))
  metro_tracts <- unique(blocks$tract)
  tracts <- tracts[tracts$GEOID %in% metro_tracts, ]
  names(tracts)[names(tracts) == "GEOID"] <- "tract"

  county <- unique(blocks[, .(tract, cty, ctyname)])
  attrs  <- merge(as.data.table(st_drop_geometry(tracts)), county, by = "tract", all.x = TRUE)
  attrs  <- merge(attrs, cent, by = "tract", all.x = TRUE)
  fwrite(attrs, file.path(out, "tract_attributes.csv"))
  st_write(merge(tracts, as.data.frame(cent), by = "tract", all.x = TRUE), file.path(out, "tracts.gpkg"),
           delete_dsn = TRUE, quiet = TRUE)

  # Summaries for checking
  totals <- dcast(panel[, .(jobs = sum(C000)), by = .(year, job_type)], year ~ job_type, value.var = "jobs")
  fwrite(totals, file.path(out, "totals_by_year.csv"))
  last_year <- max(use_years)
  by_county <- merge(panel[job_type == "JT00" & year == last_year], county, by = "tract")[
    , .(jobs = sum(C000), tracts_with_jobs = .N), by = ctyname][order(-jobs)]
  fwrite(by_county, file.path(out, "totals_by_county.csv"))

  sink(file.path(out, "panel_summary.txt"))
  cat("Area:", metros$label[m], "\n")
  cat("States:", toupper(paste(states, collapse = " ")), "\n")
  cat("Years with complete data:", min(use_years), "to", max(use_years), "(", length(use_years), "years )\n")
  cat("Years without complete data:", paste(setdiff(years, use_years), collapse = " "), "\n")
  cat("Tracts in metro area:", length(metro_tracts), "\n")
  cat("Tracts with boundaries:", nrow(tracts), "\n")
  cat("Tracts with any jobs:", uniqueN(panel$tract), "\n\n")
  print(totals)
  cat("\nJobs by county in", last_year, "\n")
  print(by_county)
  sink()
  cat(short, ": done,", length(metro_tracts), "tracts,", length(use_years), "years\n")
}
