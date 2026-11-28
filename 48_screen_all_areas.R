# 48_screen_all_areas.R
# A check on reported addresses, applied to every area in config/metros.csv.
# Run from the project folder:  source("48_screen_all_areas.R")
#
# Why: LODES places each job at the address the employer reported. When a large employer reports a different address
# for the same site, thousands of jobs seem to leave one block and appear in a nearby block in a single year. If the
# two blocks lie on different sides of the boundary of an employment center, growth is moved between the centers and
# the rest of the area on paper.
#
# Rule: a block that gains at least min_jobs in one year is matched with a block within max_miles that lost a similar
# number (within size_tolerance) in the same year, or up to max_gap_years earlier when the jobs stayed away from the
# first block in between. Matched jobs are then counted at the latest address in all earlier years.
#
# Limit: the data cannot tell a changed address from a real move. A real move of a large employer over a distance
# below max_miles is also held at the new address. Every match is listed so that it can be inspected.
#
# Inputs, for each area, in data/derived/areas/<area>: block_jobs.csv and centers_hex/block_cells.csv
# Outputs, for each area, in data/derived/areas/<area>/centers_hex:
#   centers_by_year_screened.csv   jobs by center and year after the check. Center 0 is the rest of the area.
#   cells_screened.csv             jobs by H3 cell and year after the check, read by 45_map_dallas.R
#   relocations.csv                the matches
#   transfers.csv                  the jobs moved by the check: from which block, to which block, in which year.
#                                  52_sectors_in_out.R reads it to apply the same moves to the jobs of each industry.
# Output for all areas: data/derived/summary_hex/relocation_screen.csv, growth before and after the check

source("common.R")
need_packages("data.table")
library(data.table)

min_jobs       <- 3000    # smallest one-year change in a block that is examined
max_miles      <- 5       # largest distance between the two blocks
max_gap_years  <- 3       # the gain may follow the loss by up to this many years
size_tolerance <- 0.25    # the gain and the loss may differ by this share of the larger one
first_year     <- 2014    # growth before and after the check is reported between these two years
last_year      <- 2024

# The check for one area. jobs has one row per block, with lat, lon and one column of jobs for each year.
# Returns the jobs after the check (a matrix with the same rows and year columns) and the list of matches.
screen_blocks <- function(jobs) {
  years <- as.integer(sub("jobs_", "", grep("^jobs_", names(jobs), value = TRUE)))
  raw_jobs <- as.matrix(jobs[, paste0("jobs_", years), with = FALSE])
  raw_jobs[is.na(raw_jobs)] <- 0
  # One-year changes. Column k of change is the change into year number k + 1.
  change <- raw_jobs[, -1, drop = FALSE] - raw_jobs[, -ncol(raw_jobs), drop = FALSE]
  events <- function(at, sign) data.table(row = at[, 1], y = at[, 2] + 1L, size = sign * change[at])
  gains  <- events(which(change >=  min_jobs, arr.ind = TRUE),  1)
  losses <- events(which(change <= -min_jobs, arr.ind = TRUE), -1)
  gains  <- gains[order(-size)]
  losses[, used := FALSE]
  miles_between <- function(i, j) {
    north <- (jobs$lat[i] - jobs$lat[j]) * 69
    east  <- (jobs$lon[i] - jobs$lon[j]) * 69 * cos(jobs$lat[i] * pi / 180)
    sqrt(north^2 + east^2)
  }
  # A loss in an earlier year counts only when the jobs stayed away. In every year from the loss to the year before the
  # gain, the block must remain below its level before the loss by at least the share (1 - size_tolerance) of the loss.
  stayed_away <- function(k, gain_y) {
    if (gain_y == losses$y[k]) return(TRUE)
    between <- raw_jobs[losses$row[k], losses$y[k]:(gain_y - 1)]
    all(between <= raw_jobs[losses$row[k], losses$y[k] - 1] - (1 - size_tolerance) * losses$size[k])
  }
  # Match each gain, largest first, with the best loss: the shortest gap in years, then the closest size.
  moves <- list()
  for (g in seq_len(nrow(gains))) {
    if (nrow(losses) == 0) break
    gap <- gains$y[g] - losses$y
    rel <- abs(gains$size[g] - losses$size) / pmax(gains$size[g], losses$size)
    d   <- miles_between(gains$row[g], losses$row)
    ok  <- which(!losses$used & losses$row != gains$row[g] & gap >= 0 & gap <= max_gap_years & rel <= size_tolerance & d <= max_miles)
    ok <- ok[vapply(ok, stayed_away, logical(1), gain_y = gains$y[g])]
    if (length(ok) == 0) next
    pick <- ok[order(gap[ok], rel[ok])][1]
    set(losses, pick, "used", TRUE)
    moves[[length(moves) + 1]] <- data.table(from = losses$row[pick], to = gains$row[g], loss_y = losses$y[pick], gain_y = gains$y[g],
                                             size = min(gains$size[g], losses$size[pick]), miles = d[pick])
  }
  screened <- raw_jobs
  if (length(moves) == 0) return(list(screened = screened, listing = NULL))
  moves <- rbindlist(moves)[order(-gain_y, -loss_y)]
  # Hold the jobs at the latest address. The matches are taken from the latest to the earliest, so that an employer
  # reported in several blocks in turn ends at its last block. The jobs are moved for the years in which the earlier
  # block held them: from that block's own earlier gain (or the first year) to the year before its loss.
  final <- seq_len(nrow(raw_jobs))
  moves[, dest := NA_integer_]
  moved <- list()
  for (m in seq_len(nrow(moves))) {
    from <- moves$from[m]
    dest <- final[moves$to[m]]
    final[from] <- dest
    set(moves, m, "dest", dest)
    if (dest == from) next
    earlier <- gains[row == from & y < moves$loss_y[m], y]
    start <- if (length(earlier) > 0) max(earlier) else 1L
    cols <- start:(moves$loss_y[m] - 1L)
    x <- pmin(screened[from, cols], moves$size[m])
    screened[from, cols] <- screened[from, cols] - x
    screened[dest, cols] <- screened[dest, cols] + x
    moved[[length(moved) + 1]] <- data.table(from_block = jobs$block[from], to_block = jobs$block[dest], year = years[cols], jobs = as.numeric(x))
  }
  transfers <- if (length(moved) > 0) rbindlist(moved)[jobs > 0] else NULL
  listing <- moves[, .(year_lost = years[loss_y], year_gained = years[gain_y], jobs = round(size), miles = round(miles, 2),
                       from_block = jobs$block[from], from_lat = jobs$lat[from], from_lon = jobs$lon[from],
                       to_block = jobs$block[to], to_lat = jobs$lat[to], to_lon = jobs$lon[to],
                       held_at_block = jobs$block[dest])][order(-jobs)]
  list(screened = screened, listing = listing, transfers = transfers)
}

screen_areas <- read_areas()
per_year <- function(a, b) round(100 * ((b / a)^(1 / (last_year - first_year)) - 1), 2)
summary_rows <- list()
for (screen_i in seq_len(nrow(screen_areas))) {
  short <- screen_areas$short[screen_i]
  folder <- file.path(derived, "areas", short)
  jobs_file  <- file.path(folder, "block_jobs.csv")
  cells_file <- file.path(folder, "centers_hex", "block_cells.csv")
  if (!file.exists(jobs_file) || !file.exists(cells_file)) { cat("Skipped, files missing:", short, "\n"); next }
  jobs <- fread(jobs_file, colClasses = list(character = c("block", "tract", "cty")))
  block_cells <- fread(cells_file, colClasses = list(character = c("block", "tract")))
  result <- screen_blocks(jobs)
  year_cols <- grep("^jobs_", names(jobs), value = TRUE)
  raw_jobs <- as.matrix(jobs[, year_cols, with = FALSE]); raw_jobs[is.na(raw_jobs)] <- 0
  center <- block_cells$center_start[match(jobs$block, block_cells$block)]
  center[is.na(center)] <- 0
  by_year <- function(m) {
    d <- melt(data.table(center = center, m), id.vars = "center", variable.name = "year", value.name = "jobs")
    d[, year := as.integer(sub("jobs_", "", year))]
    d[, .(jobs = sum(jobs)), by = .(center, year)][order(center, year)]
  }
  before <- by_year(raw_jobs)
  after  <- by_year(result$screened)
  fwrite(after, file.path(folder, "centers_hex", "centers_by_year_screened.csv"))
  cell_of <- block_cells$cell[match(jobs$block, block_cells$block)]
  by_cell <- data.table(cell = cell_of, center_start = center, result$screened)[!is.na(cell), c(list(center_start = max(center_start)), lapply(.SD, sum)), by = cell, .SDcols = year_cols]
  fwrite(by_cell, file.path(folder, "centers_hex", "cells_screened.csv"))
  if (!is.null(result$listing)) fwrite(result$listing, file.path(folder, "centers_hex", "relocations.csv"))
  # The file of transfers is written for every area, empty when the check moved nothing, so that an old file is never read.
  transfers <- if (is.null(result$transfers)) data.table(from_block = character(0), to_block = character(0), year = integer(0), jobs = numeric(0)) else result$transfers
  fwrite(transfers, file.path(folder, "centers_hex", "transfers.csv"))
  part <- function(d, in_center, yr) d[(center > 0) == in_center & year == yr, sum(jobs)]
  row <- data.table(area = screen_areas$label[screen_i], matches = if (is.null(result$listing)) 0L else nrow(result$listing),
                    jobs_moved_first_year = round(sum(abs(result$screened[, paste0("jobs_", first_year)] - raw_jobs[, paste0("jobs_", first_year)])) / 2),
                    centers_before = per_year(part(before, TRUE, first_year), part(before, TRUE, last_year)),
                    rest_before    = per_year(part(before, FALSE, first_year), part(before, FALSE, last_year)),
                    centers_after  = per_year(part(after, TRUE, first_year), part(after, TRUE, last_year)),
                    rest_after     = per_year(part(after, FALSE, first_year), part(after, FALSE, last_year)))
  summary_rows[[length(summary_rows) + 1]] <- row
  cat(sprintf("%-26s matches %3d   centers %5.2f -> %5.2f   rest %5.2f -> %5.2f\n", row$area, row$matches, row$centers_before, row$centers_after, row$rest_before, row$rest_after))
}
screen_summary <- rbindlist(summary_rows)
screen_summary[, rest_ahead_before := rest_before > centers_before]
screen_summary[, rest_ahead_after  := rest_after > centers_after]
dir.create(file.path(derived, "summary_hex"), showWarnings = FALSE)
fwrite(screen_summary, file.path(derived, "summary_hex", "relocation_screen.csv"))
cat("\nGrowth in percent a year,", first_year, "to", last_year, ". Areas:", nrow(screen_summary), "\n")
cat("Rest of the area ahead of the established centers before the check:", sum(screen_summary$rest_ahead_before, na.rm = TRUE), "\n")
cat("Rest of the area ahead of the established centers after the check: ", sum(screen_summary$rest_ahead_after, na.rm = TRUE), "\n")
cat("Areas whose answer changes:", paste(screen_summary[rest_ahead_before != rest_ahead_after, area], collapse = ", "), "\n")
cat("Wrote data/derived/summary_hex/relocation_screen.csv\n")
