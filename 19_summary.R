# 19_summary.R
# Puts the results of 17_hex_centers.R for all areas in one place, for comparison and review.
# Run from the project folder:  source("19_summary.R")
# An area without results is left out and named at the end.
#
# Outputs, in data/derived/summary_hex:
#   areas_summary.csv   one row per area: jobs, growth, centers, the split of growth by class, and the start-period CBD
#   areas_checks.csv    one row per area: checks on timing, on very small workplaces and on single-block centers
#   centers_start_all.csv, centers_end_all.csv   the centers of all areas in one table each
#   maps/               the class maps and the growth map of every area, named by area

source("common.R")
need_packages("data.table")
library(data.table)

areas <- read_areas()
out_all <- file.path(derived, "summary_hex")
dir.create(file.path(out_all, "maps"), recursive = TRUE, showWarnings = FALSE)
class_names <- c("Center in the start period", "Added to a center by the end period", "New center in the end period", "Elsewhere")
summary_rows <- list(); check_rows <- list(); start_rows <- list(); end_rows <- list(); missing <- character(0)

for (m in seq_len(nrow(areas))) {
  short <- areas$short[m]
  folder <- file.path(derived, "areas", short, "centers_hex")
  if (!file.exists(file.path(folder, "growth_by_class.csv"))) { missing <- c(missing, short); next }
  by_class <- fread(file.path(folder, "growth_by_class.csv"))
  starts   <- fread(file.path(folder, "centers_start.csv"))
  ends     <- fread(file.path(folder, "centers_end.csv"))
  starts[, end_centers := as.character(end_centers)]
  ends[, start_centers := as.character(start_centers)]
  value <- function(class_name, column) { v <- by_class[class == class_name][[column]]; if (length(v) == 0) 0 else v }
  jobs_start <- sum(by_class$jobs_start)
  jobs_end   <- sum(by_class$jobs_end)

  summary_rows[[short]] <- data.table(
    area = areas$label[m], jobs_start = jobs_start, jobs_end = jobs_end,
    growth_percent = round(100 * (jobs_end / jobs_start - 1), 1),
    centers_start = nrow(starts), centers_end = nrow(ends),
    new_centers = sum(ends$kind == "new"), lapsed_centers = sum(starts$end_centers == "none"),
    largest_center_jobs_start = max(starts$jobs_start),
    largest_center_growth_percent = starts[which.max(jobs_start), growth_percent],
    centers_share_of_jobs_start = value(class_names[1], "share_of_jobs_start"),
    growth_of_start_centers_percent = value(class_names[1], "growth_percent"),
    growth_share_start_centers = value(class_names[1], "share_of_area_growth"),
    growth_share_added = value(class_names[2], "share_of_area_growth"),
    growth_share_new = value(class_names[3], "share_of_area_growth"),
    growth_share_elsewhere = value(class_names[4], "share_of_area_growth"),
    elsewhere_share_of_jobs_start = value(class_names[4], "share_of_jobs_start"))
  # The start-period CBD, with jobs in both periods counted on its land
  cbd_file <- file.path(folder, "cbd.csv")
  cbd <- if (file.exists(cbd_file)) fread(cbd_file)[period == "start"] else data.table()
  if (nrow(cbd) == 1) {
    summary_rows[[short]] <- cbind(summary_rows[[short]], data.table(
      cbd_county = cbd$main_county, cbd_cells = cbd$cells, cbd_jobs_start = cbd$jobs_start,
      cbd_growth_percent = cbd$growth_percent, cbd_share_of_jobs_start = cbd$share_start,
      cbd_share_of_area_growth = cbd$share_of_area_growth, cbd_largest_block_percent = cbd$largest_block_percent))
  }

  # Checks from the yearly block data
  blocks <- merge(fread(file.path(derived, "areas", short, "block_jobs.csv"), colClasses = list(character = "block")),
                  fread(file.path(folder, "block_cells.csv"), colClasses = list(character = "block"))[, .(block, class)], by = "block")
  blocks[, outside := class == class_names[4]]
  average <- function(rows, years) sum(sapply(years, function(y) sum(blocks[[paste0("jobs_", y)]][rows]))) / length(years)
  have <- function(years) all(paste0("jobs_", years) %in% names(blocks))
  change <- function(rows, from, to) if (have(c(from, to))) round(average(rows, to) - average(rows, from)) else NA_real_
  tiny <- function(year) if (have(year)) sum(blocks$outside & blocks[[paste0("jobs_", year)]] >= 1 & blocks[[paste0("jobs_", year)]] <= 4) else NA_integer_
  check_rows[[short]] <- data.table(
    area = areas$label[m],
    change_outside_2011_12_to_2018_19 = change(blocks$outside, c(2011, 2012), c(2018, 2019)),
    change_in_centers_2011_12_to_2018_19 = change(!blocks$outside, c(2011, 2012), c(2018, 2019)),
    change_outside_2018_19_to_2023_24 = change(blocks$outside, c(2018, 2019), c(2023, 2024)),
    change_in_centers_2018_19_to_2023_24 = change(!blocks$outside, c(2018, 2019), c(2023, 2024)),
    blocks_outside_with_1_to_4_jobs_2019 = tiny(2019), blocks_outside_with_1_to_4_jobs_2024 = tiny(2024),
    centers_start_with_one_block_over_half = sum(starts$largest_block_percent > 50),
    centers_end_with_one_block_over_half = sum(ends$largest_block_percent > 50),
    jobs_end_in_those_end_centers = sum(ends[largest_block_percent > 50, jobs_end]))

  start_rows[[short]] <- cbind(area = areas$label[m], starts)
  end_rows[[short]]   <- cbind(area = areas$label[m], ends)
  for (map_name in c("map_classes_metro.png", "map_classes_core.png", "map_growth_core.png", "map_centers_start_core.png"))
    if (file.exists(file.path(folder, map_name))) file.copy(file.path(folder, map_name), file.path(out_all, "maps", paste0(short, "_", map_name)), overwrite = TRUE)
}
if (length(summary_rows) == 0) stop("No area has results yet. Run 17_hex_centers.R or 18_run_all_areas.R first.")

areas_summary <- rbindlist(summary_rows, fill = TRUE)
areas_checks  <- rbindlist(check_rows)
fwrite(areas_summary, file.path(out_all, "areas_summary.csv"))
fwrite(areas_checks, file.path(out_all, "areas_checks.csv"))
fwrite(rbindlist(start_rows, fill = TRUE), file.path(out_all, "centers_start_all.csv"))
fwrite(rbindlist(end_rows, fill = TRUE), file.path(out_all, "centers_end_all.csv"))

options(width = 220)
cat("\nAreas, sorted by the share of growth outside all centers\n")
print(areas_summary[order(-growth_share_elsewhere), .(area, growth_percent, centers_start, centers_end, new_centers, lapsed_centers,
                                                     centers_share_of_jobs_start, growth_of_start_centers_percent,
                                                     growth_share_start_centers, growth_share_added, growth_share_new, growth_share_elsewhere)])
if ("cbd_jobs_start" %in% names(areas_summary)) {
  cat("\nThe start-period CBD of each area\n")
  print(areas_summary[, .(area, cbd_county, cbd_cells, cbd_jobs_start, cbd_growth_percent, growth_percent,
                          cbd_share_of_jobs_start, cbd_share_of_area_growth, cbd_largest_block_percent)])
}
cat("\nChecks\n")
print(areas_checks)
if (length(missing) > 0) cat("\nAreas without results:", paste(missing, collapse = ", "), "\n")
cat("\nTables and maps are in", out_all, "\n")
