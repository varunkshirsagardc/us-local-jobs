# 53_maps_metros.R
# One figure with two maps side by side: net jobs added between two years in Dallas-Fort Worth and in Chicago,
# in hexagons, drawn to the same scale and with one legend.
# Run from the project folder:  source("53_maps_metros.R")
#
# Jobs are read from data/derived/areas/<area>/centers_hex/cells_screened.csv, written by 48_screen_all_areas.R
# (run that first): jobs in every year for every H3 cell of resolution 9, after large employers whose reported
# address moved are held at one address. The cells are added up into larger hexagons.
# County boundaries are formed from the census tracts already in data/raw/tiger. Highways are the TIGER/Line 2020
# primary roads of the Census Bureau, downloaded on the first run (public domain). The typefaces are fetched from
# Google Fonts on the first run. Both need the internet once.
#
# To draw other areas, or a third one, change the list named panels below: the short name of the area as in
# config/metros.csv, the title, the center of the map and the places to name.
#
# The script prints the hexagons with the largest gains in each area, with their position, so that they can be
# checked against known sites before the figure is published.
#
# Outputs, in data/derived/summary_hex/maps_note: metros_jobs_map.png and .svg

source("common.R")
need_packages(c("data.table", "sf", "ggplot2", "h3jsr", "showtext", "patchwork"))
library(data.table)
library(sf)
library(ggplot2)
library(showtext)
library(patchwork)

first_year <- 2014
last_year  <- 2024
hex_res    <- 7          # H3 resolution of the hexagons drawn: about 2 square miles each
half_miles <- 25         # each map reaches this many miles from its center in every direction
breaks     <- c(1000, 2000, 5000, 10000)     # lower limits of the four classes of jobs added
loss_min   <- 1000                           # a hexagon is shown as a net loss when it lost at least this many jobs
class_labels <- c("Loss of 1,000 or more", "Small change", "1,000 to 2,000", "2,000 to 5,000", "5,000 to 10,000", "Over 10,000")
class_colors <- c("#969d9b", "#e6e8e6", "#e2f0e5", "#a8d5b5", "#4fa56b", "#1b6437")   # mid gray, light gray, four greens
ink <- "#101816"; ink_soft <- "#2e3131"
water_color <- "#bcd9ea"
water_min_sq_miles <- 0.05   # smaller ponds are left out
firm_name <- "Geospatial Diagnostics LLC"   # written in the lower right corner of the last map
figure_width  <- 10      # inches
figure_height <- 6.3
figure_title    <- "Dallas grew outward while Chicago grew at its center"
figure_subtitle <- "Jobs added, 2014-24. Each hexagon covers about 2 square miles and each map is 50 miles across."
figure_source   <- "Source: Geospatial Diagnostics. Data: Census Bureau (LODES, TIGER/Line); Bureau of Labor Statistics (QCEW)."
place_size  <- 2.5       # size of the place names
# The version for phone screens. The sheet is as wide as a phone shows it (4.65 inches is 335 pixels), so the text
# keeps its size on the screen. The title is left out, since the web page states it above the figure, and the note
# below the chart is shortened. The files end in _phone.
# The two maps are drawn one above the other, with larger place names.
phone_width  <- 4.65
phone_height <- 10.7
phone_place_size <- 3.3
phone_subtitle <- "Jobs added, 2014-24. Each hexagon covers about\n2 square miles and each map is 50 miles across."
place_below <- 0.022     # each name is written this far below its place, in degrees of latitude
largest_printed <- 8     # number of hexagons with the largest gains that are printed for each area

# The maps. lat and lon give the center of each map. Each place name is written below its place. dx and dy
# move a name (in degrees), and hjust 0 starts the name at that position where 0.5 centers it. Frisco is written
# above its place, clear of the dark hexagons south of it. Downtown Dallas is written further south than the others,
# clear of Uptown. Plano and The Loop are written to the right of their places.
panels <- list(
  list(short = "dallas", title = "Dallas-Fort Worth", lat = 32.90, lon = -97.00,
       places = data.table(name = c("Downtown Dallas", "Fort Worth", "Plano", "Frisco", "Irving", "Arlington"),
                           lon  = c(-96.797, -97.331, -96.699, -96.824, -96.949, -97.108),
                           lat  = c( 32.779,  32.755,  33.020,  33.150,  32.814,  32.736),
                           dx   = c( 0,       0,       0.045,   0,       0,       0),
                           dy   = c(-0.035,   0,       0.012,   0.052,   0,       0),
                           hjust = c(0.5,     0.5,     0,       0.5,     0.5,     0.5))),
  list(short = "chicago", title = "Chicago", lat = 41.88, lon = -87.93,
       places = data.table(name = c("The Loop", "O'Hare", "Schaumburg", "Naperville", "Oak Brook", "Evanston"),
                           lon  = c(-87.630, -87.905, -88.083, -88.147, -87.929, -87.688),
                           lat  = c( 41.880,  41.978,  42.033,  41.786,  41.833,  42.045),
                           dx   = c( 0.035,   0,       0,       0,       0,       0),
                           dy   = c( 0.034,   0,       0,       0,       0,       0),
                           hjust = c(0,       0.5,     0.5,     0.5,     0.5,     0.5))))

font_add_google("EB Garamond", "garamond")
font_add_google("Inter", "inter")
showtext_auto()
sf_use_s2(FALSE)
tiger_url <- "https://www2.census.gov/geo/tiger/TIGER2020"
read_zip <- function(zip) {
  folder <- file.path(tempdir(), tools::file_path_sans_ext(basename(zip)))
  unzip(zip, exdir = folder)
  st_read(list.files(folder, pattern = "\\.shp$", full.names = TRUE)[1], quiet = TRUE)
}

draw_panel <- function(p, with_firm_name, name_size = place_size) {
  box <- c(xmin = p$lon - half_miles / (69.17 * cos(p$lat * pi / 180)), xmax = p$lon + half_miles / (69.17 * cos(p$lat * pi / 180)),
           ymin = p$lat - half_miles / 69, ymax = p$lat + half_miles / 69)
  frame <- st_as_sfc(st_bbox(box, crs = 4269))
  inside <- function(x) suppressWarnings(st_intersection(st_transform(x, 4269), frame))
  state_fips <- unique(metro_states(p$short)$fips)

  # County boundaries, formed from tracts. Each boundary is drawn once.
  tracts <- do.call(rbind, lapply(state_fips, function(s) st_transform(read_zip(file.path(raw, "tiger", sprintf("tl_2020_%s_tract.zip", s)))[, c("STATEFP", "COUNTYFP")], 4269)))
  tracts <- tracts[lengths(st_intersects(tracts, frame)) > 0, ]
  tracts$county <- paste0(tracts$STATEFP, tracts$COUNTYFP)
  county_shapes <- do.call(c, lapply(split(tracts, tracts$county), function(x) st_union(st_geometry(x))))
  county_lines <- st_line_merge(st_union(st_boundary(county_shapes)))

  # Lakes and rivers of the counties drawn
  water_files <- file.path(raw, "tiger", "areawater", sprintf("tl_2020_%s_areawater.zip", unique(tracts$county)))
  water_files <- water_files[file.exists(water_files)]
  water <- NULL
  if (length(water_files) > 0) {
    water <- do.call(rbind, lapply(water_files, function(f) read_zip(f)[, c("FULLNAME", "AWATER")]))
    water <- water[water$AWATER / 2589988 >= water_min_sq_miles | (!is.na(water$FULLNAME) & grepl("Riv", water$FULLNAME)), ]
    water <- inside(water)
    water <- water[st_geometry_type(water) %in% c("POLYGON", "MULTIPOLYGON"), ]
  }

  # Highways: interstates and other limited-access highways
  roads <- do.call(rbind, lapply(state_fips, function(s) {
    zip <- file.path(raw, "tiger", sprintf("tl_2020_%s_prisecroads.zip", s))
    get_file(sprintf("%s/PRISECROADS/tl_2020_%s_prisecroads.zip", tiger_url, s), zip)
    if (!file.exists(zip)) stop("The highway file was not downloaded. Check the internet connection and run again.")
    st_transform(read_zip(zip)[, "MTFCC"], 4269)
  }))
  roads <- inside(roads[roads$MTFCC %in% "S1100", ])
  roads <- roads[st_geometry_type(roads) %in% c("LINESTRING", "MULTILINESTRING"), ]

  # Jobs by hexagon
  cells_file <- file.path(derived, "areas", p$short, "centers_hex", "cells_screened.csv")
  if (!file.exists(cells_file)) stop("Run 48_screen_all_areas.R first.")
  cells <- fread(cells_file)
  cells[, hexagon := h3jsr::get_parent(cell, res = hex_res)]
  hexes <- cells[, .(start = sum(get(paste0("jobs_", first_year))), end = sum(get(paste0("jobs_", last_year)))), by = hexagon]
  hexes[, change := end - start]
  hexes[, class := fcase(change <= -loss_min, 1L, change >= breaks[4], 6L, change >= breaks[3], 5L, change >= breaks[2], 4L, change >= breaks[1], 3L, default = 2L)]
  shapes <- st_transform(h3jsr::cell_to_polygon(hexes$hexagon, simple = FALSE), 4269)
  shapes$class <- hexes$class[match(shapes$h3_address, hexes$hexagon)]
  shapes$start <- hexes$start[match(shapes$h3_address, hexes$hexagon)]
  shapes <- shapes[lengths(st_intersects(shapes, frame)) > 0, ]
  shaded <- shapes[!(shapes$class == 2 & shapes$start <= 0), ]     # a hexagon with a small change and no jobs in the first year is left white
  shaded$class <- factor(class_labels[shaded$class], levels = class_labels)

  # The hexagons with the largest gains, for checking
  largest <- hexes[order(-change)][seq_len(min(largest_printed, .N))]
  position <- st_coordinates(h3jsr::cell_to_point(largest$hexagon))
  cat("\n", p$title, ": hexagons with the largest gains,", first_year, "to", last_year, "\n")
  print(data.table(jobs_start = round(largest$start), jobs_end = round(largest$end), jobs_added = round(largest$change),
                   lat = round(position[, 2], 3), lon = round(position[, 1], 3)))

  names_drawn <- p$places[lon > box["xmin"] & lon < box["xmax"] & lat > box["ymin"] & lat < box["ymax"]]
  map <- ggplot() +
    geom_sf(data = shaded, aes(fill = class), color = "white", linewidth = 0.1, show.legend = TRUE)
  if (!is.null(water) && nrow(water) > 0) map <- map + geom_sf(data = water, fill = water_color, color = NA)
  map <- map +
    geom_sf(data = roads, color = ink, linewidth = 0.22, alpha = 0.35) +
    geom_sf(data = county_lines, color = ink_soft, linewidth = 0.25, linetype = "longdash") +
    geom_label(data = names_drawn, aes(lon + dx, lat + dy - place_below, label = name, hjust = hjust), vjust = 1, size = name_size, color = ink, fill = "white", alpha = 0.75,
               family = "inter", fontface = "bold", label.size = 0, label.padding = unit(0.06, "lines")) +
    annotate("label", x = box["xmin"] + 0.015, y = box["ymax"] - 0.012, label = p$title, hjust = 0, vjust = 1, family = "inter", fontface = "bold",
             size = 4.2, color = ink, fill = "white", label.size = 0, label.padding = unit(0.3, "lines"))
  if (with_firm_name) map <- map + annotate("label", x = box["xmax"] - 0.02, y = box["ymin"] + 0.02, label = firm_name, hjust = 1, vjust = 0, family = "inter",
                                             size = 3.2, color = ink, fill = "white", label.size = 0, label.padding = unit(0.25, "lines"))
  map +
    scale_fill_manual(values = setNames(class_colors, class_labels), drop = FALSE, name = NULL) +
    guides(fill = guide_legend(nrow = 1)) +
    coord_sf(xlim = box[c("xmin", "xmax")], ylim = box[c("ymin", "ymax")], expand = FALSE, crs = 4269) +
    theme_void(base_size = 11, base_family = "inter") +
    theme(plot.margin = margin(0, 4, 0, 4),
          panel.border = element_rect(color = "#c9cdcb", fill = NA, linewidth = 0.3),
          legend.key.size = unit(0.35, "cm"), legend.text = element_text(size = 8.5, color = ink))
}

maps <- lapply(seq_along(panels), function(i) draw_panel(panels[[i]], with_firm_name = i == length(panels)))
figure <- wrap_plots(maps, nrow = 1, guides = "collect") +
  plot_annotation(title = figure_title, subtitle = figure_subtitle,
                  caption = paste0("Small change is a gain or loss of fewer than ", format(loss_min, big.mark = ","), " jobs. White areas had no jobs in ", first_year,
                                   " and gained fewer than ", format(breaks[1], big.mark = ","), ".\n",
                                   "Dashed lines are county boundaries. Solid lines are highways. Blue areas are lakes and rivers.\n", figure_source),
                  theme = theme(plot.title = element_text(family = "garamond", face = "bold", size = 20, color = ink, margin = margin(0, 0, 4, 0)),
                                plot.subtitle = element_text(family = "inter", size = 10, color = ink_soft, margin = margin(0, 0, 4, 0)),
                                plot.caption = element_text(family = "inter", hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2, margin = margin(6, 0, 0, 0)),
                                plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 10, 8, 10))) &
  theme(legend.position = "top", legend.justification = "left")

out <- file.path(derived, "summary_hex", "maps_note")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
showtext_opts(dpi = 300)
ggsave(file.path(out, "metros_jobs_map.png"), figure, width = figure_width, height = figure_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(file.path(out, "metros_jobs_map.svg"), figure, width = figure_width, height = figure_height, device = grDevices::svg, bg = "white")
cat("\nThe figure is in", out, "as metros_jobs_map.png and metros_jobs_map.svg\n")

maps_phone <- lapply(seq_along(panels), function(i) draw_panel(panels[[i]], with_firm_name = i == length(panels), name_size = phone_place_size))
figure_phone <- wrap_plots(maps_phone, ncol = 1, guides = "collect") +
  plot_annotation(subtitle = phone_subtitle,
                  caption = paste0("Small change is a gain or loss of fewer than ", format(loss_min, big.mark = ","), " jobs.\n",
                                   "Dashed lines are county boundaries. Solid lines are highways.\n",
                                   "Source: Geospatial Diagnostics. Data: Census Bureau; BLS."),
                  theme = theme(plot.subtitle = element_text(family = "inter", size = 10.5, color = ink_soft, lineheight = 1.1, margin = margin(0, 0, 4, 0)),
                                plot.caption = element_text(family = "inter", hjust = 0, size = 8.5, color = ink_soft, lineheight = 1.15, margin = margin(6, 0, 0, 0)),
                                plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 8, 8, 8))) &
  theme(legend.position = "top", legend.justification = "left") & guides(fill = guide_legend(nrow = 2, byrow = TRUE))
phone_file <- file.path(out, "metros_jobs_map")
showtext_opts(dpi = 300)
ggsave(paste0(phone_file, "_phone.png"), figure_phone, width = phone_width, height = phone_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(phone_file, "_phone.svg"), figure_phone, width = phone_width, height = phone_height, device = grDevices::svg, bg = "white")
cat("The phone version is in the same folder as metros_jobs_map_phone.png and .svg\n")
