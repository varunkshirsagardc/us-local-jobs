# 45_map_dallas.R
# The map for the public note: net jobs added in Dallas-Fort Worth between two years, in hexagons, with county
# boundaries, highways and place names.
# Run from the project folder:  source("45_map_dallas.R")
#
# Jobs are read from data/derived/areas/dallas/centers_hex/cells_screened.csv, written by 48_screen_all_areas.R
# (run that first). It holds jobs in every year for every H3 cell of resolution 9, after large employers whose
# reported address moved are held at one address. The cells are added up into larger hexagons.
# County boundaries are formed from the census tracts already in data/raw/tiger. Highways are the TIGER/Line 2020
# primary and secondary roads of the Census Bureau, downloaded on the first run (public domain). The typefaces
# are fetched from Google Fonts on the first run. Both need the internet once.
#
# Outputs, in data/derived/summary_hex/maps_note: dallas_jobs_map.png and .svg, and a version for phone screens

source("common.R")
need_packages(c("data.table", "sf", "ggplot2", "h3jsr", "showtext"))
library(data.table)
library(sf)
library(ggplot2)
library(showtext)

state_fips <- "48"
state_code <- "tx"
cells_file <- file.path("data", "derived", "areas", "dallas", "centers_hex", "cells_screened.csv")
road_weight <- 0.8       # thickness and darkness of the highways. 1 is the heaviest drawing used so far
first_year <- 2014
last_year  <- 2024
hex_res    <- 7          # H3 resolution of the hexagons drawn. Around Dallas a resolution 7 hexagon covers 2.2 square miles
                         # (2.19 to 2.26) and is 1.6 miles across. Change map_subtitle below if this is changed.
box        <- c(xmin = -97.62, xmax = -96.38, ymin = 32.48, ymax = 33.34)   # the part of the area that is drawn
breaks     <- c(1000, 2000, 5000, 10000)     # lower limits of the four classes of jobs added
loss_min   <- 1000                           # a hexagon is shown as a net loss when it lost at least this many jobs
# The classes, in the order of the legend: net loss, small change (between the two limits above), then the four gains.
class_labels <- c("Loss of 1,000 or more", "Small change", "1,000 to 2,000", "2,000 to 5,000", "5,000 to 10,000", "Over 10,000")
class_colors <- c("#969d9b", "#e6e8e6", "#e2f0e5", "#a8d5b5", "#4fa56b", "#1b6437")   # mid gray, light gray, four greens
ink <- "#101816"; ink_soft <- "#2e3131"
water_color <- "#bcd9ea"
firm_name  <- "Geospatial Diagnostics LLC"   # written inside the map, in the lower right corner
firm_size  <- 3.8
firm_color <- "#101816"
map_title    <- "Can a metro boom while\nits downtown lags?"
map_subtitle <- "Jobs added in Dallas-Fort Worth, 2014-24. Each hexagon covers 2.2 square miles."
map_source   <- "Source: Geospatial Diagnostics. Data: Census Bureau (LODES, TIGER/Line); Bureau of Labor Statistics (QCEW)."
# Place names. lon and lat give the place. Each name is written below its place, moved by dx and dy (in degrees),
# so that it covers as little of the place as possible. Uptown is written to the right, since Downtown is just below it.
# Downtown is written further south than the others, below the hexagon south of the downtown that lost jobs.
# CityLine is written to the right of its hexagon, and Plano above its own point, north of CityLine.
# Legacy West is written to the left of its hexagon. Frisco is written above its own point, north of the dark
# hexagons, which lie on the line between Plano and Frisco.
places <- data.table(
  name = c("Downtown", "Uptown", "Fort Worth", "Plano", "Frisco", "Irving", "Arlington", "McKinney", "Denton", "Richardson", "DFW Airport", "Legacy West", "CityLine"),
  lon  = c(-96.797, -96.803, -97.331, -96.699, -96.824, -96.949, -97.108, -96.640, -97.133, -96.730, -97.040, -96.832, -96.702),
  lat  = c( 32.779,  32.803,  32.755,  33.020,  33.150,  32.814,  32.736,  33.198,  33.215,  32.948,  32.899,  33.081,  33.001),
  dx   = c( 0,       0.035,   0,       0,       0,       0,       0,       0,       0,       0,       0,      -0.035,   0.035),
  dy   = c(-0.058,   0.004,  -0.032,   0.030,   0.028,  -0.032,  -0.032,  -0.032,  -0.032,  -0.032,  -0.032,   0.006,   0.006),
  hjust = c(0.5,     0,       0.5,     0.5,     0.5,     0.5,     0.5,     0.5,     0.5,     0.5,     0.5,     1,       0))
place_size <- 2.3      # size of the place names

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
roads_zip <- file.path(raw, "tiger", sprintf("tl_2020_%s_prisecroads.zip", state_fips))
get_file(sprintf("%s/PRISECROADS/tl_2020_%s_prisecroads.zip", tiger_url, state_fips), roads_zip)
if (!file.exists(roads_zip)) stop("The highway file was not downloaded. Check the internet connection and run again.")

frame <- st_as_sfc(st_bbox(box, crs = 4269))
inside <- function(x) suppressWarnings(st_intersection(st_transform(x, 4269), frame))

# Counties, formed from tracts
tracts <- read_zip(file.path(raw, "tiger", sprintf("tl_2020_%s_tract.zip", state_fips)))
tracts <- tracts[lengths(st_intersects(tracts, frame)) > 0, ]
counties <- do.call(rbind, lapply(split(tracts, tracts$COUNTYFP), function(x) st_sf(COUNTYFP = x$COUNTYFP[1], geometry = st_union(st_geometry(x)))))
names_of <- unique(fread(file.path(raw, "lodes", "xwalk", paste0(state_code, "_xwalk.csv.gz")), select = c("cty", "ctyname"), colClasses = "character"))
# Each boundary is drawn once. Two neighboring counties share a boundary, and two dashed lines on top of each other look solid.
county_lines <- st_line_merge(st_union(st_boundary(st_geometry(st_transform(counties, 4269)))))
counties$name <- sub(" County.*$", "", names_of$ctyname[match(paste0(state_fips, counties$COUNTYFP), names_of$cty)])

# Lakes and rivers: the TIGER/Line area water files already in data/raw/tiger/areawater, for the counties drawn.
# Small ponds are left out.
water_min_sq_miles <- 0.05
water_files <- file.path(raw, "tiger", "areawater", sprintf("tl_2020_%s%s_areawater.zip", state_fips, counties$COUNTYFP))
water_files <- water_files[file.exists(water_files)]
water <- do.call(rbind, lapply(water_files, function(f) read_zip(f)[, c("FULLNAME", "AWATER")]))
water <- water[water$AWATER / 2589988 >= water_min_sq_miles | (!is.na(water$FULLNAME) & grepl("Riv|Fork|Trinity", water$FULLNAME)), ]
water <- inside(water)
cat("Counties with a water file:", length(water_files), "of", nrow(counties), "\n")

# Highways. Primary roads are interstates and other limited-access highways. They are drawn without labels.
roads <- inside(read_zip(roads_zip))
roads <- roads[st_geometry_type(roads) %in% c("LINESTRING", "MULTILINESTRING"), ]

# Jobs by hexagon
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
# A hexagon with a small change and no jobs in the first year is left white.
shaded <- shapes[!(shapes$class == 2 & shapes$start <= 0), ]
shaded$class <- factor(class_labels[shaded$class], levels = class_labels)
cat("Hexagons drawn:", nrow(shaded), " Net jobs added in the frame:", format(round(sum(hexes$change)), big.mark = ","), "\n")

map <- ggplot() +
  geom_sf(data = shaded, aes(fill = class), color = "white", linewidth = 0.15) +
  geom_sf(data = water, fill = water_color, color = NA) +
  geom_sf(data = roads[roads$MTFCC %in% "S1200", ], color = ink_soft, linewidth = 0.18 * road_weight, alpha = 0.35 * road_weight) +
  geom_sf(data = roads[roads$MTFCC %in% "S1100", ], color = ink, linewidth = 0.45 * road_weight, alpha = 0.6 * road_weight) +
  geom_sf(data = county_lines, color = ink_soft, linewidth = 0.3, linetype = "longdash") +
  geom_label(data = places, aes(lon + dx, lat + dy, label = name, hjust = hjust), vjust = 1, size = place_size, color = ink, fill = "white", alpha = 0.75, family = "inter", fontface = "bold", label.size = 0, label.padding = unit(0.08, "lines")) +
  annotate("label", x = box["xmax"] - 0.025, y = box["ymin"] + 0.03, label = firm_name, hjust = 1, vjust = 0, family = "inter", size = firm_size, color = firm_color, fill = "white", label.size = 0, label.padding = unit(0.3, "lines")) +
  scale_fill_manual(values = setNames(class_colors, class_labels), drop = FALSE, name = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  coord_sf(xlim = box[c("xmin", "xmax")], ylim = box[c("ymin", "ymax")], expand = FALSE, crs = 4269) +
  labs(title = map_title, subtitle = map_subtitle, caption = paste0("Small change is a gain or loss of fewer than ", format(loss_min, big.mark = ","), " jobs. White areas had no jobs in ", first_year, " and gained fewer than ", format(breaks[1], big.mark = ","), ".\n", "Dashed lines are county boundaries. Solid lines are highways. Blue areas are lakes and rivers.\n", map_source)) +
  theme_void(base_size = 11, base_family = "inter") +
  theme(legend.position = "top", legend.justification = "left", legend.key.size = unit(0.35, "cm"), legend.text = element_text(size = 8.5, color = ink),
        legend.margin = margin(2, 0, 6, 0),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, color = ink, lineheight = 0.95, margin = margin(0, 0, 4, 0)),
        plot.subtitle = element_text(size = 10, color = ink_soft, margin = margin(0, 0, 4, 0)),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2, margin = margin(6, 0, 0, 0)),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 10, 8, 10))

out <- file.path(derived, "summary_hex", "maps_note")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
showtext_opts(dpi = 300)
ggsave(file.path(out, "dallas_jobs_map.png"), map, width = 7.4, height = 7.9, dpi = 300)
showtext_opts(dpi = 72)
ggsave(file.path(out, "dallas_jobs_map.svg"), map, width = 7.4, height = 7.9, device = grDevices::svg)
cat("The map is in", out, "as dallas_jobs_map.png and dallas_jobs_map.svg\n")
# A second version for phone screens. The same map is saved on a smaller sheet, which makes every piece of text
# larger in proportion (phone_scale). The legend takes two rows and the subtitle and caption get more line breaks,
# so that they still fit. The files end in _phone.
phone_scale <- 1.4
phone_caption <- paste0("Small change is a gain or loss of fewer than ", format(loss_min, big.mark = ","), " jobs.\n",
                        "White areas had no jobs in ", first_year, " and gained fewer than ", format(breaks[1], big.mark = ","), ".\n",
                        "Dashed lines are county boundaries. Solid lines are highways.\nBlue areas are lakes and rivers.\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau (LODES, TIGER/Line);\nBureau of Labor Statistics (QCEW).")
map_phone <- map + guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(subtitle = sub("\\. ", ".\n", map_subtitle), caption = phone_caption)
phone_width  <- 7.4 / phone_scale
phone_height <- 7.9 / phone_scale + 0.95
showtext_opts(dpi = 300)
ggsave(file.path(out, "dallas_jobs_map_phone.png"), map_phone, width = phone_width, height = phone_height, dpi = 300)
showtext_opts(dpi = 72)
ggsave(file.path(out, "dallas_jobs_map_phone.svg"), map_phone, width = phone_width, height = phone_height, device = grDevices::svg)
cat("The phone version is in the same folder as dallas_jobs_map_phone.png and dallas_jobs_map_phone.svg\n")

