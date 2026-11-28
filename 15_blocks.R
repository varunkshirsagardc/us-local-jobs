# 15_blocks.R
# Builds jobs by census block for every area. A block is the smallest census unit: about a city
# block downtown and about an office park or a large parcel in the outer suburbs.
# Run from the project folder:  source("15_blocks.R")
#
# Step 1 downloads the Census 2020 block files for the states of the areas. Only the table of
# each file is used: the land area of every block and the location of its interior point.
# Step 2 adds jobs in every year from the LODES workplace files already in the project.
# An area whose file exists is skipped. Delete the file to build it again.
# To build one area only, set it first, for example:  metro <- "washington"
#
# Output, in data/derived/areas/<area>:
#   block_jobs.csv   one row per block: tract, county, location, land area, jobs in each year

source("common.R")
need_packages(c("data.table", "foreign", "R.utils"))
library(data.table)

areas     <- read_areas()
if (exists("metro")) areas <- areas[areas$short == metro, ]
counties  <- as.data.table(area_table())
block_dir <- file.path(raw, "tiger", "tabblock20")

# Step 1. Block files, one for each state
state_fips <- sort(unique(substr(counties[area %in% areas$short, cty], 1, 2)))
block_zip  <- function(fp) file.path(block_dir, sprintf("tl_2020_%s_tabblock20.zip", fp))
files <- data.frame(source = "tiger_block",
                    url = sprintf("https://www2.census.gov/geo/tiger/TIGER2020/TABBLOCK20/tl_2020_%s_tabblock20.zip", state_fips),
                    dest = block_zip(state_fips))
download_list(files, "download_manifest_blocks.csv")

# Land area and location of every block in one state, read from the table inside the block file
block_attributes <- function(fp) {
  table_name <- sprintf("tl_2020_%s_tabblock20.dbf", fp)
  table_file <- file.path(block_dir, "tables", table_name)
  if (!file.exists(table_file)) unzip(block_zip(fp), files = table_name, exdir = file.path(block_dir, "tables"))
  d <- as.data.table(foreign::read.dbf(table_file, as.is = TRUE))
  d[, .(block = as.character(GEOID20), land_sq_miles = as.numeric(ALAND20) / 2589988,
        lat = as.numeric(INTPTLAT20), lon = as.numeric(INTPTLON20))]
}

# Step 2. Jobs by block and year for each area
for (m in seq_len(nrow(areas))) {
  short <- areas$short[m]
  out   <- metro_dir(short)
  # An area is built again when the scale factors are newer than its block file
  built <- file.path(out, "block_jobs.csv"); scale_file <- file.path(derived, "scale_factors.csv")
  if (!file.exists(scale_file)) stop("Run 30_scale_factors.R first. It writes ", scale_file)
  if (file.exists(built) && file.mtime(built) > file.mtime(scale_file)) { cat(short, ": already built\n"); next }
  ms <- metro_states(short)
  if (!all(file.exists(block_zip(unique(ms$fips))))) { cat(short, ": block files missing, run the script again\n"); next }
  use_years <- complete_years(function(yr) wac_files(ms$st, "JT00", yr))
  if (length(use_years) == 0) { cat(short, ": workplace files missing\n"); next }
  cat(short, ": building\n")
  own <- counties[area == short]

  blocks <- rbindlist(lapply(unique(ms$fips), block_attributes))
  blocks <- blocks[substr(block, 1, 5) %in% own$cty]

  jobs <- rbindlist(lapply(use_years, function(yr) rbindlist(lapply(ms$st, function(st) {
    d <- read_jobs(st, yr, "C000")
    d[substr(w_geocode, 1, 5) %in% own$cty, .(block = w_geocode, year = yr, jobs = C000)]
  }))))
  not_matched <- jobs[!block %in% blocks$block, sum(jobs)]
  if (nrow(jobs) == 0) { cat(short, ": no jobs were matched to the counties of this area, so it is skipped. Check that its county codes match the block codes.\n"); next }
  wide <- dcast(jobs, block ~ year, value.var = "jobs", fill = 0)
  setnames(wide, as.character(use_years), paste0("jobs_", use_years))
  blocks <- merge(blocks, wide, by = "block", all.x = TRUE)
  job_columns <- paste0("jobs_", use_years)
  for (column in job_columns) set(blocks, which(is.na(blocks[[column]])), column, 0)
  blocks[, tract := substr(block, 1, 11)]
  blocks[, cty := substr(block, 1, 5)]
  blocks <- merge(blocks, unique(own[, .(cty, ctyname)]), by = "cty")
  setcolorder(blocks, c("block", "tract", "cty", "ctyname", "lat", "lon", "land_sq_miles"))
  fwrite(blocks, file.path(out, "block_jobs.csv"))

  last <- job_columns[length(job_columns)]
  cat(short, ": done,", nrow(blocks), "blocks,", sum(blocks[[last]] > 0), "with jobs in", max(use_years), ",",
      format(sum(blocks[[last]]), big.mark = ","), "jobs. Jobs in blocks not found in the block files:", format(not_matched, big.mark = ","), "\n")
}
