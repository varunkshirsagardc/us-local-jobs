# common.R
# Shared settings and helper functions. Every numbered script begins by reading this file.
# The list of metro areas is in config/metros.csv. Add or remove a row there to change it.

raw       <- file.path("data", "raw")
derived   <- file.path("data", "derived")
years     <- 2010:2024   # LODES 8.5, released 5 November 2026, added 2024
job_types <- c("JT00", "JT02", "JT04")   # all jobs, all private jobs, all federal jobs
lodes_url <- "https://lehd.ces.census.gov/data/lodes/LODES8"

options(timeout = 7200)

need_packages <- function(packages) {
  missing <- packages[!packages %in% rownames(installed.packages())]
  if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")
}

read_metros <- function() read.csv(file.path("config", "metros.csv"), colClasses = "character")

# The areas used in the analysis. An area is one official metro area, or two treated as one,
# widened to nearby counties with strong commuting ties. config/metros.csv names the area of each
# official metro area, and config/area_counties.csv lists the counties of each area.
read_areas <- function() {
  m <- read_metros()
  unique(data.frame(short = m$area, label = m$area_label))
}
# The type of each area, from the column type of config/metros.csv. Returns a list with one entry per type,
# holding the labels of its areas. To move an area to another type, change that column.
area_types <- function() {
  m <- unique(read_metros()[, c("area_label", "type")])
  split(m$area_label, m$type)
}
area_table <- function() {
  # The counties of each area, from config/area_counties.csv. A table in data/derived is used when one exists.
  f <- file.path(derived, "area_counties.csv")
  if (!file.exists(f)) f <- file.path("config", "area_counties.csv")
  if (!file.exists(f)) stop("The table of counties is missing: config/area_counties.csv")
  read.csv(f, colClasses = "character")
}
area_counties <- function(short_name) {
  a <- area_table()
  a$cty[a$area == short_name]
}

# Output folder for one area, for example data/derived/areas/washington.
# Outputs built earlier on the official metro boundaries remain in data/derived/<metro>.
metro_dir <- function(short_name) {
  d <- file.path(derived, "areas", short_name)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

# The states that an area spans, with their two-letter codes (st) and two-digit codes (fips)
metro_states <- function(short_name) {
  a <- area_table()
  a <- a[a$area == short_name, ]
  unique(data.frame(short = short_name, st = a$st, fips = substr(a$cty, 1, 2)))
}

# Download one file. A file that is already present is not downloaded again.
# There is a one-second pause after each download, so that the servers are not sent requests too quickly.
# A failed download is tried three times, waiting 20 and then 60 seconds, before it is recorded as failed.
# The reason for a failure is printed.
get_file <- function(url, dest) {
  if (file.exists(dest) && file.size(dest) > 0) return("already present")
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  waits <- c(20, 60, 0)
  for (attempt in 1:3) {
    message_text <- tryCatch({
      download.file(url, dest, mode = "wb", quiet = TRUE)
      ""
    }, warning = function(w) conditionMessage(w), error = function(e) conditionMessage(e))
    if (message_text == "") { Sys.sleep(1); return("downloaded") }
    if (file.exists(dest)) unlink(dest)
    Sys.sleep(waits[attempt])
  }
  cat("   failed:", message_text, "\n")
  "FAILED"
}

# Download a table of files (columns source, url, dest), write a manifest and print a summary.
download_list <- function(files, manifest_name) {
  files$status <- "not attempted"
  failures_in_a_row <- 0
  for (i in seq_len(nrow(files))) {
    cat(sprintf("[%d/%d] %s\n", i, nrow(files), basename(files$dest[i])))
    files$status[i] <- get_file(files$url[i], files$dest[i])
    failures_in_a_row <- if (files$status[i] == "FAILED") failures_in_a_row + 1 else 0
    if (failures_in_a_row >= 6) {
      cat("\nSix downloads in a row have failed, so the download has been stopped.\n",
          "The server is probably refusing requests. Wait an hour and run the script again.\n")
      break
    }
  }
  files$bytes   <- ifelse(file.exists(files$dest), file.size(files$dest), NA)
  files$checked <- format(Sys.time(), "%Y-%m-%d %H:%M")
  write.csv(files, file.path(raw, manifest_name), row.names = FALSE)
  cat("\nSummary by source and status\n")
  print(table(files$source, files$status))
  failed <- files[files$status == "FAILED", c("source", "url")]
  if (nrow(failed) > 0) {
    cat("\nFiles that failed. Some state and year combinations do not exist in LODES. Rerun to retry the others.\n")
    print(failed, row.names = FALSE)
  }
  invisible(files)
}

# Paths of LODES files for a set of states and one year
wac_files <- function(states, jt, yr) file.path(raw, "lodes", "wac", sprintf("%s_wac_S000_%s_%d.csv.gz", states, jt, yr))
rac_files <- function(states, yr)     file.path(raw, "lodes", "rac", sprintf("%s_rac_S000_JT00_%d.csv.gz", states, yr))
od_files  <- function(states, yr)     c(file.path(raw, "lodes", "od", sprintf("%s_od_main_JT00_%d.csv.gz", states, yr)),
                                        file.path(raw, "lodes", "od", sprintf("%s_od_aux_JT00_%d.csv.gz", states, yr)))

# Jobs by workplace block for one state and year, scaled to the BLS county totals.
# cols are columns of the LODES workplace file, for example "C000" or c("C000", "CNS07").
# Each column is split into private jobs (job type JT02) and government jobs (all jobs less private).
# Private jobs are multiplied by the private factor of their county and year from data/derived/scale_factors.csv,
# which 30_scale_factors.R writes. Government jobs are multiplied by the government factor, which that script
# sets to 1, so they stay as LODES records them. A county that is not in the table keeps its LODES figures.
# The data.table package must be loaded before this function is called.
read_jobs <- function(st, yr, cols) {
  f <- file.path(derived, "scale_factors.csv")
  if (!file.exists(f)) stop("Run 30_scale_factors.R first. It writes ", f)
  factors <- fread(f, colClasses = list(character = "cty"))
  factors <- factors[year == yr]
  all_jobs <- fread(wac_files(st, "JT00", yr), select = c("w_geocode", cols), colClasses = list(character = "w_geocode"))
  private  <- fread(wac_files(st, "JT02", yr), select = c("w_geocode", cols), colClasses = list(character = "w_geocode"))
  in_private <- match(all_jobs$w_geocode, private$w_geocode)
  in_factors <- match(substr(all_jobs$w_geocode, 1, 5), factors$cty)
  private_factor <- factors$private_factor[in_factors];       private_factor[is.na(private_factor)] <- 1
  government_factor <- factors$government_factor[in_factors]; government_factor[is.na(government_factor)] <- 1
  for (col in cols) {
    p <- as.numeric(private[[col]][in_private]); p[is.na(p)] <- 0
    set(all_jobs, j = col, value = private_factor * p + government_factor * (all_jobs[[col]] - p))
  }
  all_jobs
}

# Latest year contained in an output file, or 0 if the file does not exist. A script keeps an
# existing output unless LODES files for a later year have arrived since it was built.
built_through <- function(file) if (file.exists(file)) max(read.csv(file)$year) else 0

# Years for which every listed file exists. A metro area is only reported for years in which
# all of its states have data, so that a missing state does not appear as a fall in jobs.
complete_years <- function(file_fun) years[sapply(years, function(yr) all(file.exists(file_fun(yr))))]
