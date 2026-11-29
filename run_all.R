# run_all.R
# Runs every step in order, from the downloads to the figures. Run from this folder:  source("run_all.R")
# The run stops at the first error. To continue after fixing it, set start_at to the number of that step.
# The first step downloads the public data files and needs the internet. Later steps download a few more
# files on their first run (census block tables, water areas, highways and typefaces).
# Expect several hours and tens of gigabytes of disk space for all areas in config/metros.csv.

start_at <- 1

run_steps <- c("01_download.R",           # LODES workplace files, crosswalks, census tracts, QCEW
               "30_scale_factors.R",      # county factors that align private jobs with the QCEW
               "02_build_panels.R",       # jobs by census tract and the tract boundaries of each area
               "18_run_all_areas.R",      # jobs by block (15), employment centers (17) and a summary (19) for every area
               "48_screen_all_areas.R",   # the check on reported addresses
               "46_centers_chart.R",      # bar chart: established clusters and the rest of each of the largest areas
               "49_center_robustness.R",  # the result under other definitions of a cluster
               "50_scatter_all_areas.R",  # chart: job growth and the change in the clusters' share of jobs, all areas
               "52_sectors_in_out.R",     # two charts: job growth by industry, by group of areas and inside and outside the clusters
               "45_map_dallas.R",         # map of Dallas-Fort Worth
               "53_maps_metros.R",        # two maps to one scale: Dallas-Fort Worth and Chicago
               "59_artifact_chart.R",     # chart: the strongest growth spots of Dallas-Fort Worth before and after the address check
               "55_readme_numbers.R",     # prints every figure quoted in README.md
               "56_surface_check_dallas.R", # Dallas-Fort Worth: jobs added against built surface from satellite images (downloads about 2 GB)
               "58_surface_chart.R",      # chart of that check
               "57_naip_pair.R")          # two aerial photographs of one hexagon, 2014 and 2024
for (run_step in seq_along(run_steps)) {
  if (run_step < start_at) next
  cat("\n\n########## [", run_step, "] ", run_steps[run_step], " ##########\n", sep = "")
  source(run_steps[run_step])
}

# Files that could not be downloaded, from the lists written during the run. Some LODES files do not exist
# (a state without data for a year), so a short list here is expected. Any other file should be fetched again.
manifests <- list.files(file.path("data", "raw"), pattern = "^download_manifest.*\\.csv$", full.names = TRUE)
failed <- unlist(lapply(manifests, function(f) { m <- read.csv(f); m$url[m$status == "FAILED"] }))
if (length(failed) > 0) {
  cat("\nFiles that could not be downloaded (", length(failed), "):\n", sep = "")
  cat(paste0("   ", failed), sep = "\n")
}

# The versions of R and of the packages used, for anyone who repeats the run
writeLines(capture.output(sessionInfo()), file.path("data", "derived", "summary_hex", "session_info.txt"))
cat("\nAll steps finished. The figures are in data/derived/summary_hex/maps_note\n")
cat("The versions of R and of the packages are in data/derived/summary_hex/session_info.txt\n")
