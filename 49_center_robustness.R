# 49_center_robustness.R
# Checks whether the main result depends on how an employment center is defined. The result: jobs grew faster in the
# rest of each area than in its established employment centers.
# Run from the project folder:  source("49_center_robustness.R")
#
# The main analysis (17_hex_centers.R) takes the densest cells that hold 50 percent of an area's jobs in 2011-12,
# joins the cells that touch, and calls a group a center when it has at least 10,000 jobs. This script forms the
# centers again with other values of those two numbers and compares job growth inside and outside them each time.
#
# The density of every cell is read from the main analysis, so only the two numbers change. One step of the main
# analysis is left out here: cells on the two sides of a wide river are joined. The row "main analysis" uses the
# centers exactly as the main analysis found them, and the row with the same two numbers shows what that step changes.
# Jobs are as reported, before the address check of 48_screen_all_areas.R.
#
# Inputs, for each area, in data/derived/areas/<area>: block_jobs.csv, centers_hex/cell_centers.csv, centers_hex/block_cells.csv
# Outputs, in data/derived/summary_hex: center_robustness.csv (one row per area and definition) and
# center_robustness_summary.csv (one row per definition)

source("common.R")
need_packages(c("data.table", "h3jsr", "igraph"))
library(data.table)

shares     <- c(40, 50, 60)            # percent of area jobs held by the dense cells. The main analysis uses 50.
minimums   <- c(5000, 10000, 20000)    # jobs needed for a group of cells to count as a center. The main analysis uses 10,000.
cells_min  <- 2                        # cells needed, as in the main analysis
first_year <- 2014
last_year  <- 2024
types_checked <- c("Legacy", "Sun Belt", "West")   # the 19 areas of the note. Set to NULL to check every area.

areas <- read_metros()
if (!is.null(types_checked)) areas <- areas[areas$type %in% types_checked, ]
areas <- unique(areas[, c("area", "area_label")])

rows <- list()
for (i in seq_len(nrow(areas))) {
  folder <- file.path(derived, "areas", areas$area[i])
  files <- file.path(folder, c("block_jobs.csv", file.path("centers_hex", "cell_centers.csv"), file.path("centers_hex", "block_cells.csv")))
  if (!all(file.exists(files))) { cat("Skipped, files missing:", areas$area_label[i], "\n"); next }
  cells <- fread(files[2], select = c("cell", "jobs_start", "density_start", "center_start"))
  block_cells <- fread(files[3], select = c("block", "cell"), colClasses = list(character = "block"))
  jobs <- fread(files[1], select = c("block", paste0("jobs_", c(first_year, last_year))), colClasses = list(character = "block"))
  setnames(jobs, c("block", "first", "last"))
  jobs[, cell := block_cells$cell[match(block, block_cells$block)]]
  by_cell <- jobs[!is.na(cell), .(first = sum(first, na.rm = TRUE), last = sum(last, na.rm = TRUE)), by = cell]
  cells <- merge(cells, by_cell, by = "cell", all.x = TRUE)
  cells[is.na(first), first := 0]
  cells[is.na(last), last := 0]
  n <- nrow(cells)

  # Jobs inside and outside a set of centers
  compare <- function(in_center, definition, share, minimum, centers) {
    data.table(area = areas$area_label[i], definition = definition, share = share, minimum = minimum, centers = centers,
               centers_first = sum(cells$first[in_center]), centers_last = sum(cells$last[in_center]),
               rest_first = sum(cells$first[!in_center]), rest_last = sum(cells$last[!in_center]))
  }
  rows[[length(rows) + 1]] <- compare(cells$center_start > 0, "main analysis", 50, 10000, length(unique(cells$center_start[cells$center_start > 0])))

  # The share of area jobs held by the cells denser than each cell
  sorted <- order(-cells$density_start)
  jobs_before <- numeric(n)
  jobs_before[sorted] <- 100 * (cumsum(cells$jobs_start[sorted]) - cells$jobs_start[sorted]) / sum(cells$jobs_start)
  for (share in shares) {
    dense <- which(jobs_before < share & cells$jobs_start > 0)
    reach <- h3jsr::get_disk(cells$cell[dense], ring_size = 1)
    pairs <- cbind(rep(seq_along(dense), lengths(reach)), match(unlist(reach), cells$cell[dense]))
    pairs <- pairs[!is.na(pairs[, 2]) & pairs[, 1] < pairs[, 2], , drop = FALSE]
    graph <- igraph::make_graph(edges = as.vector(t(pairs)), n = length(dense), directed = FALSE)
    group <- igraph::components(graph)$membership
    group_jobs  <- as.numeric(tapply(cells$jobs_start[dense], group, sum))
    group_cells <- tabulate(group)
    for (minimum in minimums) {
      keep <- which(group_jobs >= minimum & group_cells >= cells_min)
      in_center <- rep(FALSE, n)
      in_center[dense[group %in% keep]] <- TRUE
      rows[[length(rows) + 1]] <- compare(in_center, "this script", share, minimum, length(keep))
    }
  }
  cat("Done:", areas$area_label[i], "\n")
}

result <- rbindlist(rows)
per_year <- function(a, b) round(100 * ((b / a)^(1 / (last_year - first_year)) - 1), 2)
result[, centers_per_year := per_year(centers_first, centers_last)]
result[, rest_per_year := per_year(rest_first, rest_last)]
result[, percent_of_jobs_in_centers := round(100 * centers_first / (centers_first + rest_first), 1)]
result[, rest_ahead := rest_per_year > centers_per_year]
dir.create(file.path(derived, "summary_hex"), showWarnings = FALSE)
fwrite(result, file.path(derived, "summary_hex", "center_robustness.csv"))

summary_table <- result[, .(areas = .N, rest_ahead_in = sum(rest_ahead, na.rm = TRUE),
                            centers_ahead = paste(area[!is.na(rest_ahead) & !rest_ahead], collapse = "; "),
                            percent_of_jobs_in_centers = round(100 * sum(centers_first) / sum(centers_first + rest_first), 1),
                            percent_of_growth_in_centers = round(100 * sum(centers_last - centers_first) / sum(centers_last - centers_first + rest_last - rest_first), 1),
                            centers_per_year = per_year(sum(centers_first), sum(centers_last)),
                            rest_per_year = per_year(sum(rest_first), sum(rest_last))),
                        by = .(definition, share, minimum)]
fwrite(summary_table, file.path(derived, "summary_hex", "center_robustness_summary.csv"))
cat("\nJob growth in percent a year,", first_year, "to", last_year, ", for each definition of a center\n")
print(summary_table[, .(definition, share, minimum, areas, rest_ahead_in, percent_of_jobs_in_centers, percent_of_growth_in_centers, centers_per_year, rest_per_year)])
cat("\nAreas where the centers grew faster than the rest, for each definition\n")
print(summary_table[, .(definition, share, minimum, centers_ahead)])
cat("\nWrote center_robustness.csv and center_robustness_summary.csv in data/derived/summary_hex\n")
