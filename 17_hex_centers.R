# 17_hex_centers.R
# Employment centers for ONE area on the H3 hexagonal grid, in a start period and an end period.
# Run 15_blocks.R first. Then set the area and run this script:
#      metro <- "washington"
#      source("17_hex_centers.R")
#
# Each census block is placed in the H3 cell that contains its interior point, and jobs and land
# are added up by cell. Jobs in each period are the average over the years listed below.
# The same rule finds the centers in each period. The values of the rule are set below.
#   1. The density of a cell is measured over the cell and the cells within ring_cells steps of it:
#      the jobs of that neighborhood divided by its land.
#   2. Cells are sorted from the highest density downward. Their own jobs are added up in that order
#      until the total reaches jobs_share percent of the jobs in the area. These are the dense cells.
#   3. Dense cells belong to one group when a chain of touching dense cells links them. A link is
#      not made when the straight line between the jobs of two touching cells runs over water for
#      at least water_min_feet.
#   4. A group is a center when it holds at least center_min jobs in at least cells_min cells.
# Centers are numbered by jobs, separately in each period. Center 1 is the largest center.
#
# The central business district (CBD) is found with the same steps at a stricter value. The densest
# cells holding cbd_share percent of the jobs are grouped where they touch, groups of fewer than
# cbd_cells_min cells are set aside, and the group with the most jobs is the CBD. The CBD is part of
# a center. It is found in each period, and growth is reported on the land of the start-period CBD.
#
# Every cell, and every block in it, then falls in one of four classes:
#   Center in the start period            in a center found in the start period
#   Added to a center by the end period   in an end-period center that shares cells with a start-period center
#   New center in the end period          in an end-period center that shares no cell with a start-period center
#   Elsewhere                             all other cells
#
# Outputs, in data/derived/areas/<area>/centers_hex:
#   centers_start.csv, centers_end.csv   one row per center
#   cbd.csv                              the CBD found in each period
#   centers_by_year.csv                  jobs in each start-period center in every year
#   growth_by_class.csv                  jobs and growth in the four classes
#   growth_by_county.csv                 jobs and growth in each county, split by class
#   elsewhere_by_density.csv             cells outside all centers in four groups by density, sorted three ways
#   cell_centers.csv                     every cell with its jobs, density, centers and class
#   block_cells.csv                      every block with its cell and class
#   map_centers_start, map_classes, map_growth, each for the area and close up

source("common.R")
need_packages(c("data.table", "sf", "ggplot2", "h3jsr", "igraph"))
library(data.table)
library(sf)
library(ggplot2)
sf_use_s2(FALSE)

start_years    <- c(2011, 2012)
end_years      <- c(2023, 2024)
hex_res        <- 9        # H3 resolution. A resolution 9 cell is about 0.04 square miles.
ring_cells     <- 2        # the neighborhood for density reaches this many cells from the cell
jobs_share     <- 50       # percent of area jobs held by the dense cells
link_cells     <- 1        # dense cells are linked when they touch (1 step on the grid)
water_min_feet <- 500      # water under the straight line between two cells that stops a direct link
center_min     <- 10000    # jobs in a center
cells_min      <- 2        # cells in a center
cbd_share      <- 20       # percent of area jobs held by the cells from which the CBD is formed
cbd_cells_min  <- 10       # cells in the CBD

if (!exists("metro")) stop("Set the area first, for example:  metro <- \"washington\"")
dir_metro <- metro_dir(metro)
out <- file.path(dir_metro, "centers_hex")
dir.create(out, showWarnings = FALSE)
if (!file.exists(file.path(dir_metro, "block_jobs.csv"))) stop("Run 15_blocks.R first.")
start_label <- paste(range(start_years), collapse = "-")
end_label   <- paste(range(end_years), collapse = "-")

# Blocks, their cells, and average jobs in each period
blocks <- fread(file.path(dir_metro, "block_jobs.csv"), colClasses = list(character = c("block", "tract", "cty")))
year_columns <- grep("^jobs_[0-9]{4}$", names(blocks), value = TRUE)
if (!all(paste0("jobs_", c(start_years, end_years)) %in% year_columns)) stop("Some of the start or end years are missing for this area.")
blocks[, jobs_start := rowMeans(.SD), .SDcols = paste0("jobs_", start_years)]
blocks[, jobs_end   := rowMeans(.SD), .SDcols = paste0("jobs_", end_years)]
area_start <- sum(blocks$jobs_start)
area_end   <- sum(blocks$jobs_end)
cat("Placing", format(nrow(blocks), big.mark = ","), "blocks in H3 cells of resolution", hex_res, "\n")
blocks[, cell := h3jsr::point_to_cell(st_as_sf(blocks[, .(lon, lat)], coords = c("lon", "lat"), crs = 4326), res = hex_res)]

# One row per cell
cells <- blocks[, c(list(blocks = .N, land_sq_miles = sum(land_sq_miles), jobs_start = sum(jobs_start), jobs_end = sum(jobs_end)),
                    lapply(.SD, sum)), by = cell, .SDcols = year_columns]
n <- nrow(cells)
cell_points <- h3jsr::cell_to_point(cells$cell)
lonlat <- st_coordinates(cell_points)
cells[, lon := lonlat[, 1]]
cells[, lat := lonlat[, 2]]
# The water rule measures between the places where the jobs of two cells are, which are on land.
# The middle of a hexagon on a shore can lie in the water, and a line from there would miss part of the crossing.
job_place <- blocks[, .(lon = if (sum(jobs_start + jobs_end) > 0) weighted.mean(lon, jobs_start + jobs_end) else mean(lon),
                        lat = if (sum(jobs_start + jobs_end) > 0) weighted.mean(lat, jobs_start + jobs_end) else mean(lat)), by = cell]
job_place <- job_place[match(cells$cell, cell)]
xy <- st_coordinates(st_transform(st_as_sf(job_place[, .(lon, lat)], coords = c("lon", "lat"), crs = 4326), 5070))   # a flat map in meters
sample_cells <- h3jsr::cell_to_polygon(cells$cell[seq_len(min(200, n))])
cell_sq_miles <- mean(as.numeric(st_area(st_transform(sample_cells, 5070)))) / 2589988

# Neighborhood totals. The land of a neighborhood is kept between a tenth of its full area and its
# full area: a block's land is counted at its interior point, so the sum can be too small beside
# water and too large where one very large block falls in the neighborhood.
cat("Finding the neighborhood of every cell\n")
disk <- h3jsr::get_disk(cells$cell, ring_size = ring_cells)
near <- data.table(from = rep(seq_len(n), lengths(disk)), to = match(unlist(disk), cells$cell))[!is.na(to)]
sum_near <- function(v) near[, .(total = sum(v[to])), by = from][order(from), total]
ring_sq_miles <- (3 * ring_cells * (ring_cells + 1) + 1) * cell_sq_miles
land_near <- pmin(pmax(sum_near(cells$land_sq_miles), 0.1 * ring_sq_miles), ring_sq_miles)
cells[, density_start := sum_near(jobs_start) / land_near]
cells[, density_end   := sum_near(jobs_end) / land_near]
rm(disk, near)

# Water in the counties of the area
water_dir <- file.path(raw, "tiger", "areawater")
for (fp in sort(unique(blocks$cty))) {
  f <- sprintf("tl_2020_%s_areawater.zip", fp)
  get_file(paste0("https://www2.census.gov/geo/tiger/TIGER2020/AREAWATER/", f), file.path(water_dir, f))
}
# A county whose water file cannot be opened is treated as having no water, with a message. The Census Bureau's
# server refuses the file of a few counties (Lee County, Texas, 48287, is one), and what it sends is not a zip file.
water <- do.call(rbind, Filter(Negate(is.null), lapply(sort(unique(blocks$cty)), function(fp) {
  zip <- file.path(water_dir, sprintf("tl_2020_%s_areawater.zip", fp))
  shp <- file.path(water_dir, "unzipped", sprintf("tl_2020_%s_areawater.shp", fp))
  if (!file.exists(zip)) stop("Water file missing for county ", fp, ". Run the script again to retry the download.")
  if (!file.exists(shp)) suppressWarnings(try(unzip(zip, exdir = file.path(water_dir, "unzipped")), silent = TRUE))
  if (!file.exists(shp)) { cat("The water file of county", fp, "could not be opened. The county is treated as having no water.\n"); return(NULL) }
  st_read(shp, quiet = TRUE)[, "AWATER"]
})))
water_flat <- st_make_valid(st_transform(water, 5070))
water_map  <- water[water$AWATER >= 200000, ]

# Dense cells and their groups, from the jobs and the density of every cell in one period.
# The dense cells are the densest cells that hold share percent of the jobs. Dense cells that touch form a group.
dense_groups <- function(jobs, density, share) {
  sorted <- order(-density)
  jobs_before <- numeric(n)
  jobs_before[sorted] <- 100 * (cumsum(jobs[sorted]) - jobs[sorted]) / sum(jobs)
  dense <- jobs_before < share & jobs > 0
  rows <- which(dense)
  reach <- h3jsr::get_disk(cells$cell[rows], ring_size = link_cells)
  pairs <- cbind(rep(seq_along(rows), lengths(reach)), match(unlist(reach), cells$cell[rows]))
  pairs <- pairs[!is.na(pairs[, 2]) & pairs[, 1] < pairs[, 2], , drop = FALSE]
  stopped <- 0
  if (nrow(pairs) > 0) {
    lines <- st_sfc(lapply(seq_len(nrow(pairs)), function(p) st_linestring(xy[rows[pairs[p, ]], ])), crs = 5070)
    touches_water <- which(lengths(st_intersects(lines, water_flat)) > 0)
    if (length(touches_water) > 0) {
      over_water <- suppressWarnings(st_intersection(st_sf(pair = touches_water, geometry = lines[touches_water]), water_flat))
      feet <- tapply(as.numeric(st_length(over_water)) * 3.28084, over_water$pair, sum)
      blocked <- as.integer(names(feet)[feet >= water_min_feet])
      stopped <- length(blocked)
      if (stopped > 0) pairs <- pairs[-blocked, , drop = FALSE]
    }
  }
  graph <- igraph::make_graph(edges = as.vector(t(pairs)), n = length(rows), directed = FALSE)
  group <- igraph::components(graph)$membership
  list(dense = dense, rows = rows, group = group, stopped = stopped,
       group_jobs = tapply(jobs[rows], group, sum), group_cells = tapply(rows, group, length))
}
# The centers: the center of every cell (0 = none)
find_centers <- function(jobs, density) {
  g <- dense_groups(jobs, density, jobs_share)
  kept <- names(g$group_jobs)[g$group_jobs >= center_min & g$group_cells >= cells_min]
  kept <- kept[order(-g$group_jobs[kept])]
  center <- integer(n)
  center[g$rows] <- match(as.character(g$group), kept, nomatch = 0L)
  list(center = center, dense = g$dense, density_cut = min(density[g$dense]), stopped = g$stopped)
}
# The CBD: 1 for the cells of the CBD and 0 for all other cells
find_cbd <- function(jobs, density) {
  g <- dense_groups(jobs, density, cbd_share)
  large <- names(g$group_jobs)[g$group_cells >= cbd_cells_min]
  cbd <- integer(n)
  if (length(large) > 0) cbd[g$rows] <- as.integer(as.character(g$group) == large[which.max(g$group_jobs[large])])
  cbd
}
cat("Finding the centers of", start_label, "\n")
found_start <- find_centers(cells$jobs_start, cells$density_start)
cat("Finding the centers of", end_label, "\n")
found_end   <- find_centers(cells$jobs_end, cells$density_end)
cells[, center_start := found_start$center]
cells[, center_end   := found_end$center]
cells[, dense_start  := found_start$dense]
cells[, dense_end    := found_end$dense]
if (max(cells$center_start) == 0) stop("No center reaches center_min jobs in the start period.")
cells[, cbd_start := find_cbd(jobs_start, density_start)]
cells[, cbd_end   := find_cbd(jobs_end, density_end)]

# The four classes
class_names <- c("Center in the start period", "Added to a center by the end period",
                 "New center in the end period", "Elsewhere")
continuing <- unique(cells[center_end > 0 & center_start > 0, center_end])
cells[, class := class_names[4]]
cells[center_end > 0 & !(center_end %in% continuing), class := class_names[3]]
cells[center_end > 0 & center_end %in% continuing, class := class_names[2]]
cells[center_start > 0, class := class_names[1]]
blocks <- merge(blocks, cells[, .(cell, center_start, center_end, cbd_start, cbd_end, class)], by = "cell")

# One row per center. Counties come from the blocks. The county named is the one with the most jobs in the center.
describe <- function(column) {
  x <- blocks[get(column) > 0]
  x[, center := get(column)]
  table <- x[, .(cells = uniqueN(cell), blocks = .N, tracts = uniqueN(tract), land_sq_miles = round(sum(land_sq_miles), 2),
                 lat = weighted.mean(lat, jobs_start + jobs_end), lon = weighted.mean(lon, jobs_start + jobs_end),
                 jobs_start = round(sum(jobs_start)), jobs_end = round(sum(jobs_end))), by = center]
  county <- x[, .(jobs = sum(jobs_start + jobs_end)), by = .(center, ctyname)][order(center, -jobs)][, .(main_county = ctyname[1]), by = center]
  table <- merge(table, county, by = "center")
  table[, growth_percent := round(100 * (jobs_end / jobs_start - 1), 1)]
  table[, share_start := round(100 * jobs_start / area_start, 2)]
  table[, share_end   := round(100 * jobs_end / area_end, 2)]
  # The share of a center's jobs in its largest block shows a center that is mostly one employer or one address
  largest <- x[, .(largest_block_percent = round(100 * max(jobs_start + jobs_end) / sum(jobs_start + jobs_end))), by = center]
  table <- merge(table, largest, by = "center")
  setorder(table, center)
  table
}
numbers_of <- function(x) if (any(x > 0)) paste(sort(unique(x[x > 0])), collapse = " ") else "none"
start_table <- describe("center_start")
start_table <- merge(start_table, cells[center_start > 0, .(end_centers = numbers_of(center_end)), by = .(center = center_start)], by = "center")
end_table <- describe("center_end")
end_table <- merge(end_table, cells[center_end > 0, .(start_centers = numbers_of(center_start)), by = .(center = center_end)], by = "center")
end_table[, kind := ifelse(start_centers == "none", "new", "continuing")]
fwrite(start_table, file.path(out, "centers_start.csv"))
fwrite(end_table, file.path(out, "centers_end.csv"))

# The CBD found in each period, one row each. Jobs in both periods are counted on the land of that CBD.
cbd_row <- function(column, period, center_column) {
  if (!any(cells[[column]] > 0)) return(NULL)
  row <- describe(column)
  row[, center := NULL]
  cbind(data.table(period = period, in_center = numbers_of(cells[[center_column]][cells[[column]] > 0])), row)
}
cbd_table <- rbindlist(list(cbd_row("cbd_start", "start", "center_start"), cbd_row("cbd_end", "end", "center_end")))
if (nrow(cbd_table) > 0) {
  cbd_table[, share_of_area_growth := round(100 * (jobs_end - jobs_start) / (area_end - area_start), 1)]
  cbd_table$cells_in_both_periods <- sum(cells[["cbd_start"]] > 0 & cells[["cbd_end"]] > 0)
  fwrite(cbd_table, file.path(out, "cbd.csv"))
} else if (file.exists(file.path(out, "cbd.csv"))) file.remove(file.path(out, "cbd.csv"))

# Jobs in each start-period center in every year (center 0 is all other cells)
by_year <- cells[, lapply(.SD, sum), by = .(center = center_start), .SDcols = year_columns]
by_year <- melt(by_year, id.vars = "center", variable.name = "year", value.name = "jobs")
by_year[, year := as.integer(sub("jobs_", "", year))]
setorder(by_year, center, year)
fwrite(by_year, file.path(out, "centers_by_year.csv"))

# Jobs and growth in the four classes, for the area and for each county
class_table <- function(x) {
  result <- x[, .(blocks = .N, land_sq_miles = round(sum(land_sq_miles), 1),
                  jobs_start = round(sum(jobs_start)), jobs_end = round(sum(jobs_end))), by = class]
  result <- result[match(class_names, class)][!is.na(class)]
  result[, change := jobs_end - jobs_start]
  result[, growth_percent := round(100 * change / jobs_start, 1)]
  result
}
by_class <- class_table(blocks)
by_class[, share_of_area_growth := round(100 * change / sum(change), 1)]
by_class[, share_of_jobs_start := round(100 * jobs_start / sum(jobs_start), 1)]
by_class[, share_of_jobs_end := round(100 * jobs_end / sum(jobs_end), 1)]
fwrite(by_class, file.path(out, "growth_by_class.csv"))
by_county <- blocks[, class_table(.SD), by = ctyname]
by_county[, share_of_area_growth := round(100 * change / (area_end - area_start), 1)]
setorder(by_county, -change)
fwrite(by_county, file.path(out, "growth_by_county.csv"))

# Cells outside all centers, in four groups that each hold a quarter of the jobs used for sorting.
# Group 1 is the densest. The sorting is done three ways because the answer depends on it.
elsewhere <- cells[class == class_names[4]]
elsewhere_growth <- sum(elsewhere$jobs_end - elsewhere$jobs_start)
four_groups <- function(density, weight, label) {
  x <- copy(elsewhere)
  x[, sort_density := density]
  x[, sort_jobs := weight]
  setorder(x, -sort_density)
  x[, group := pmin(floor(4 * (cumsum(sort_jobs) - sort_jobs) / sum(sort_jobs)) + 1, 4)]
  x[, .(sorted_by = label, cells = .N, lowest_jobs_per_sq_mile = round(min(sort_density)),
        jobs_start = round(sum(jobs_start)), jobs_end = round(sum(jobs_end)),
        growth_percent = round(100 * (sum(jobs_end) / sum(jobs_start) - 1), 1),
        share_of_growth_elsewhere = round(100 * sum(jobs_end - jobs_start) / elsewhere_growth, 1)), by = group]
}
by_density <- rbind(four_groups(elsewhere$density_start, elsewhere$jobs_start, paste("density in", start_label)),
                    four_groups(elsewhere$density_end, elsewhere$jobs_end, paste("density in", end_label)),
                    four_groups((elsewhere$density_start + elsewhere$density_end) / 2, (elsewhere$jobs_start + elsewhere$jobs_end) / 2,
                                "average density of both periods"))
fwrite(by_density, file.path(out, "elsewhere_by_density.csv"))
fwrite(cells[, .(cell, lat, lon, blocks, land_sq_miles, jobs_start, jobs_end, density_start, density_end,
                 dense_start, dense_end, center_start, center_end, cbd_start, cbd_end, class)], file.path(out, "cell_centers.csv"))
fwrite(blocks[, .(block, tract, ctyname, cell, jobs_start, jobs_end, center_start, center_end, cbd_start, cbd_end, class)], file.path(out, "block_cells.csv"))

# Maps. Tracts and counties form the background, and the cells of the centers are drawn as hexagons.
shapes <- st_read(file.path(dir_metro, "tracts.gpkg"), quiet = TRUE)
county_of_tract <- unique(blocks[, .(tract, ctyname)])
shapes$ctyname <- county_of_tract$ctyname[match(as.character(shapes$tract), county_of_tract$tract)]
county_lines <- do.call(rbind, lapply(split(shapes, shapes$ctyname), function(x) st_sf(ctyname = x$ctyname[1], geometry = st_union(st_geometry(x)))))
growth_names <- c("Fell more than 10 percent", "Fell up to 10 percent", "Grew up to 10 percent", "Grew 10 to 25 percent", "Grew more than 25 percent")
shown <- cells[center_start > 0 | center_end > 0]
shown <- merge(shown, start_table[, .(center_start = center, growth_percent)], by = "center_start", all.x = TRUE)
shown[, center_label := factor(center_start, levels = start_table$center)]
shown[, class := factor(class, levels = class_names[1:3])]
shown[, growth_label := cut(growth_percent, c(-Inf, -10, 0, 10, 25, Inf), labels = growth_names)]
hexagons <- st_transform(st_sf(as.data.frame(shown), geometry = h3jsr::cell_to_polygon(shown$cell)), st_crs(shapes))
center_colors <- hcl.colors(max(nrow(start_table), 2), "Dark 3")[seq_len(nrow(start_table))]
names(center_colors) <- levels(shown$center_label)
class_colors <- c("#4575b4", "#91bfdb", "#d73027")
names(class_colors) <- class_names[1:3]
growth_colors <- c("#b2182b", "#ef8a62", "#a6dba0", "#5aae61", "#1b7837")
names(growth_colors) <- growth_names
start_numbers <- start_table[, .(lon, lat, label = as.character(center))]
class_numbers <- rbind(start_numbers, end_table[kind == "new", .(lon, lat, label = rep("new", .N))])
core <- cells[center_start == 1]
# The start-period CBD is drawn as a black outline on every map
cbd_outline <- if (any(cells$cbd_start > 0)) st_sf(geometry = st_transform(st_union(h3jsr::cell_to_polygon(cells[cbd_start > 0, cell])), st_crs(shapes))) else NULL
close_x <- range(core$lon) + c(-0.18, 0.18)
close_y <- range(core$lat) + c(-0.14, 0.14)

draw <- function(data, column, colors, title, file, close = FALSE, numbers = NULL) {
  g <- ggplot() +
    geom_sf(data = shapes, fill = "#f4f4f4", color = NA) +
    geom_sf(data = water_map, fill = "#9ecae1", color = NA) +
    geom_sf(data = county_lines, fill = NA, color = "grey35", linewidth = 0.3) +
    geom_sf(data = data, aes(fill = .data[[column]]), color = NA) +
    scale_fill_manual(values = colors, drop = FALSE, name = NULL) +
    labs(title = title) +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold"), legend.position = "right")
  if (!is.null(cbd_outline)) g <- g + geom_sf(data = cbd_outline, fill = NA, color = "black", linewidth = 0.6)
  if (!is.null(numbers)) g <- g + geom_text(data = numbers, aes(x = lon, y = lat, label = label), size = 4, fontface = "bold")
  if (close) g <- g + coord_sf(xlim = close_x, ylim = close_y) else g <- g + coord_sf()
  ggsave(file.path(out, file), g, width = 10, height = 8.5, dpi = 200, bg = "white")
}
label <- read_areas()[read_areas()$short == metro, "label"]
titles <- c(centers = paste0(label, ": employment centers in ", start_label, ", H3 resolution ", hex_res),
            classes = paste0(label, ": centers in ", start_label, " and ", end_label, ", H3 resolution ", hex_res),
            growth  = paste0(label, ": change in jobs in each center, ", start_label, " to ", end_label))
in_start <- hexagons[hexagons$center_start > 0, ]
draw(in_start, "center_label", center_colors, titles["centers"], "map_centers_start_metro.png", numbers = start_numbers)
draw(in_start, "center_label", center_colors, titles["centers"], "map_centers_start_core.png", close = TRUE, numbers = start_numbers)
draw(hexagons, "class", class_colors, titles["classes"], "map_classes_metro.png", numbers = class_numbers)
draw(hexagons, "class", class_colors, titles["classes"], "map_classes_core.png", close = TRUE, numbers = class_numbers)
draw(in_start, "growth_label", growth_colors, titles["growth"], "map_growth_metro.png", numbers = start_numbers)
draw(in_start, "growth_label", growth_colors, titles["growth"], "map_growth_core.png", close = TRUE, numbers = start_numbers)

# Report
options(width = 200)
cat("\nArea:", label, "\n")
cat("Rule: H3 resolution", hex_res, ", density over", ring_cells, "rings, the densest cells holding", jobs_share,
    "percent of jobs, linked where they touch, at least", format(center_min, big.mark = ","), "jobs and", cells_min, "cells per center\n")
cat("CBD: the largest group of at least", cbd_cells_min, "touching cells among the densest cells holding", cbd_share, "percent of jobs\n")
cat("Cell size:", round(cell_sq_miles, 3), "square miles. Neighborhood:", round(ring_sq_miles, 2), "square miles\n")
cat("Cells with blocks:", format(n, big.mark = ","), " Dense cells:", sum(cells$dense_start), "in", start_label, "and", sum(cells$dense_end), "in", end_label, "\n")
cat("Lowest density among dense cells:", format(round(found_start$density_cut), big.mark = ","), "jobs per square mile in", start_label,
    "and", format(round(found_end$density_cut), big.mark = ","), "in", end_label, "\n")
cat("Direct links stopped by water:", found_start$stopped, "in", start_label, "and", found_end$stopped, "in", end_label, "\n")
cat("\nStart-period centers on their fixed land\n")
print(start_table[, !c("lat", "lon")])
cat("\nThe CBD found in each period\n")
if (nrow(cbd_table) > 0) print(cbd_table[, !c("lat", "lon")]) else cat("No group reaches", cbd_cells_min, "cells.\n")
cat("\nEnd-period centers on their land\n")
print(end_table[, !c("lat", "lon")])
cat("\nJobs and growth in the four classes\n")
print(by_class)
cat("\nCounties with the largest change in jobs, by class\n")
print(by_county[1:min(20, .N)])
cat("\nCells outside all centers, in four groups by density (group 1 is the densest)\n")
print(by_density)
cat("\nMaps and tables are in", out, "\n")
