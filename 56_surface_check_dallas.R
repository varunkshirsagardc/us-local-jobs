# 56_surface_check_dallas.R
# A check of the recorded job growth in Dallas-Fort Worth against a second source that uses no employer addresses:
# the built surface seen by satellite. For each hexagon of the Dallas map, the script compares the jobs added with the
# change in impervious surface (roofs, roads and pavement), from the Annual National Land Cover Database of the USGS.
# Run from the project folder, after 48_screen_all_areas.R:  source("56_surface_check_dallas.R")
#
# What the check can show. New surface where the records show new jobs supports the records. No new surface does not
# refute a gain, because jobs can fill existing buildings and a tower adds jobs without adding surface.
# The measure cannot tell a high building from a low one.
#
# The script needs the internet on its first run. The pieces it cuts from the national files are kept in data/raw/nlcd_annual.
# Outputs, in data/derived/summary_hex: surface_check_dallas.csv, one row per hexagon

source("common.R")
need_packages(c("data.table", "sf", "terra", "h3jsr"))
library(data.table)
library(sf)

cells_file <- file.path(derived, "areas", "dallas", "centers_hex", "cells_screened.csv")
first_year <- 2014          # jobs are compared between these two years
last_year  <- 2024
surface_first <- 2014       # impervious surface is compared between these two years
surface_last  <- 2024
hex_res <- 7                # H3 resolution of the hexagons, as in 45_map_dallas.R
box <- c(xmin = -97.62, xmax = -96.38, ymin = 32.48, ymax = 33.34)   # the area of the Dallas map
big_gain <- 5000            # a hexagon with at least this many jobs added is listed
new_surface_min <- 2        # a rise of at least this many percentage points counts as new surface
rows_printed <- 15
store <- file.path(raw, "nlcd_annual")   # the downloaded pieces are kept here

if (!file.exists(cells_file)) stop("Run 48_screen_all_areas.R first.")
frame <- st_as_sf(st_as_sfc(st_bbox(box, crs = 4269)))

# Impervious surface for one year, in percent of each 30-meter square, cut to the area of the map.
# The national file of the USGS is tried first on its cloud store, where only the part needed is read. If it is not
# found there, the national file is downloaded from mrlc.gov (about 1 GB a year) and kept. The file name ends in
# the collection and version, which the USGS raises when it reissues the data, so the versions are tried in turn.
# Values above 100 mark squares without data.
versions <- c(2, 1, 0)
surface <- function(yr) {
  kept <- file.path(store, paste0("dallas_FctImp_", yr, ".tif"))
  if (file.exists(kept)) return(terra::rast(kept))
  names_tried <- sprintf("Annual_NLCD_FctImp_%d_CU_C1V%d", yr, versions)
  whole <- NULL
  for (n in names_tried) {
    whole <- tryCatch(terra::rast(paste0("/vsicurl/https://s3-us-west-2.amazonaws.com/mrlc/", n, ".tif")), error = function(e) NULL, warning = function(w) NULL)
    if (!is.null(whole)) { cat("  ", yr, ": reading", n, "from the cloud store\n"); break }
  }
  if (is.null(whole)) for (n in names_tried) {
    zip <- file.path(store, paste0(n, ".zip"))
    if (!file.exists(zip)) {
      cat("  ", yr, ": trying to download", basename(zip), "(about 1 GB)\n")
      ok <- tryCatch({ download.file(paste0("https://www.mrlc.gov/downloads/sciweb1/shared/mrlc/data-bundles/", n, ".zip"), zip, mode = "wb", quiet = TRUE); TRUE },
                     error = function(e) FALSE, warning = function(w) FALSE)
      if (!ok) { if (file.exists(zip)) unlink(zip); next }
    }
    whole <- tryCatch(terra::rast(paste0("/vsizip/", zip, "/", n, ".tif")), error = function(e) NULL)
    if (!is.null(whole)) break
  }
  if (is.null(whole)) stop("The impervious surface file for ", yr, " was not found under any of these names: ", paste(names_tried, collapse = ", "))
  area <- terra::project(terra::vect(frame), terra::crs(whole))
  part <- terra::crop(whole, area)
  part <- terra::ifel(part > 100, NA, part)
  terra::writeRaster(part, kept, overwrite = TRUE)
  terra::rast(kept)
}
dir.create(store, recursive = TRUE, showWarnings = FALSE)
cat("Downloading impervious surface for", surface_first, "and", surface_last, "\n")
map_start <- surface(surface_first)
map_end   <- surface(surface_last)

# Jobs by hexagon
cells <- fread(cells_file)
cells[, hexagon := h3jsr::get_parent(cell, res = hex_res)]
hexes <- cells[, .(jobs_start = sum(get(paste0("jobs_", first_year))), jobs_end = sum(get(paste0("jobs_", last_year))),
                   in_cluster = max(center_start) > 0), by = hexagon]
hexes[, jobs_added := jobs_end - jobs_start]
shapes <- h3jsr::cell_to_polygon(hexes$hexagon, simple = FALSE)
centers <- st_coordinates(st_centroid(st_geometry(shapes)))
inside <- centers[, 1] >= box["xmin"] & centers[, 1] <= box["xmax"] & centers[, 2] >= box["ymin"] & centers[, 2] <= box["ymax"]
shapes <- shapes[inside, ]
hexes <- hexes[match(shapes$h3_address, hexagon)]
hexes[, `:=`(lat = round(centers[inside, 2], 3), lon = round(centers[inside, 1], 3))]

# Average impervious surface of each hexagon in the two years
outlines <- terra::project(terra::vect(shapes), terra::crs(map_start))
hexes[, surface_start := terra::extract(map_start, outlines, fun = mean, na.rm = TRUE)[, 2]]
hexes[, surface_end   := terra::extract(map_end,   outlines, fun = mean, na.rm = TRUE)[, 2]]
hexes[, surface_change := surface_end - surface_start]
hexes[, acres_added := round(surface_change / 100 * as.numeric(st_area(shapes)) / 4046.86)]
hexes <- hexes[!is.na(surface_change)]
fwrite(hexes[order(-jobs_added), .(hexagon, lat, lon, in_cluster, jobs_start = round(jobs_start), jobs_added = round(jobs_added),
                                   surface_start = round(surface_start, 1), surface_end = round(surface_end, 1),
                                   surface_change = round(surface_change, 1), acres_added)],
       file.path(derived, "summary_hex", "surface_check_dallas.csv"))

cat("\nHexagons:", nrow(hexes), ". Jobs", first_year, "to", last_year, ". Impervious surface", surface_first, "to", surface_last, ", percent of the hexagon.\n")
cat("\nThe", rows_printed, "hexagons with the most jobs added\n")
print(hexes[order(-jobs_added)][1:rows_printed, .(lat, lon, in_cluster, jobs_added = round(jobs_added), surface_start = round(surface_start, 1),
                                                  surface_end = round(surface_end, 1), surface_change = round(surface_change, 1), acres_added)])
big <- hexes[jobs_added >= big_gain]
typical <- median(hexes$surface_change)
cat("\nMedian change in surface, all hexagons:", round(typical, 1), "percentage points\n")
cat("Hexagons with at least", big_gain, "jobs added:", nrow(big), ". With a rise in surface of at least", new_surface_min, "points:",
    sum(big$surface_change >= new_surface_min), "\n")
for (place in c(FALSE, TRUE)) {
  b <- big[in_cluster == place]
  cat(if (place) "   In established clusters:" else "   Outside established clusters:", nrow(b), ", with new surface:", sum(b$surface_change >= new_surface_min),
      ", median change:", if (nrow(b) > 0) round(median(b$surface_change), 1) else NA, "\n")
}
cat("Correlation across hexagons of jobs added with the change in surface:", round(cor(hexes$jobs_added, hexes$surface_change), 2),
    "; rank correlation:", round(cor(hexes$jobs_added, hexes$surface_change, method = "spearman"), 2), "\n")
cat("\nWrote data/derived/summary_hex/surface_check_dallas.csv\n")
