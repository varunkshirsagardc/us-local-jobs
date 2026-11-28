# 18_run_all_areas.R
# Runs the block and hexagon steps for every area, then writes the comparison across areas.
# Run from the project folder:  source("18_run_all_areas.R")
#
# Before this script, 02_build_panels.R must have been run for all areas.
# The script can be stopped and started again. Block files that exist are kept. The centers of
# every area are computed again on each run, because they take the rule from 17_hex_centers.R
# as it stands at that moment.
# A log of the time taken and of any error is written to data/derived/summary_hex/run_log.csv.

source("common.R")
if (exists("metro")) rm(metro)
source("15_blocks.R")

run_areas <- read_areas()
run_log <- data.frame(area = run_areas$short, minutes = NA_real_, result = "", stringsAsFactors = FALSE)
for (run_i in seq_len(nrow(run_areas))) {
  metro <- run_areas$short[run_i]
  cat("\n==========", run_areas$label[run_i], "==========\n")
  run_start <- Sys.time()
  run_log$result[run_i] <- tryCatch({ source("17_hex_centers.R"); "done" }, error = function(e) paste("ERROR:", conditionMessage(e)))
  run_log$minutes[run_i] <- round(as.numeric(difftime(Sys.time(), run_start, units = "mins")), 1)
  cat(metro, ":", run_log$result[run_i], "in", run_log$minutes[run_i], "minutes\n")
}
rm(metro)
dir.create(file.path(derived, "summary_hex"), showWarnings = FALSE)
write.csv(run_log, file.path(derived, "summary_hex", "run_log.csv"), row.names = FALSE)
cat("\nRun log\n")
print(run_log)
source("19_summary.R")
