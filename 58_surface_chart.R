# 58_surface_chart.R
# Chart of the check of recorded job growth against built surface seen by satellite, for Dallas-Fort Worth.
# Each circle is a hexagon of the Dallas map that added many jobs. The chart sets the share of the hexagon that was
# built at the start against the built surface it gained.
# Run from the project folder, after 56_surface_check_dallas.R:  source("58_surface_chart.R")
#
# Input: data/derived/summary_hex/surface_check_dallas.csv
# Outputs, in data/derived/summary_hex/maps_note: surface_check_dallas.png and .svg

source("common.R")
need_packages(c("data.table", "ggplot2", "showtext", "ggrepel"))
library(data.table)
library(ggplot2)
library(showtext)

big_gain        <- 5000   # a hexagon with at least this many jobs added is drawn
room_limit      <- 60     # a hexagon less built than this at the start, in percent, is counted as having room to build
new_surface_min <- 2      # a rise of at least this many percentage points counts as new built surface
# Each hotspot is compared with hexagons that added fewer than big_gain jobs, were built to a similar degree at the
# start (within match_surface percentage points) and lie at a similar distance from downtown Dallas (within match_miles).
downtown      <- c(lat = 32.78, lon = -96.80)
match_surface <- 5
match_miles   <- 5
circle_max      <- 11     # size of the circle of the hexagon with the most jobs added
label_size      <- 2.7
chart_title <- "Landsat satellite data show new development\nat job hotspots with room to build"
x_title <- "Share of the hexagon that was built in 2014, %"
y_title <- "Change in built surface, 2014-24, percentage points"
firm_name <- "Geospatial Diagnostics LLC"
# Names for the hexagons that are labeled, by the center of the hexagon as written in the input file
named <- data.table(lat = c(33.081, 33.104, 32.992, 32.989, 32.836),
                    lon = c(-96.834, -96.830, -96.704, -97.188, -96.851),
                    name = c("Legacy West", "Frisco (The Star)", "CityLine, Richardson", "Westlake", "Love Field"))
out_folder <- file.path(derived, "summary_hex", "maps_note")
# The version for phone screens. The sheet is as wide as a phone shows it (4.65 inches is 335 pixels), so the text
# keeps its size on the screen. The title is left out, since the web page states it above the figure, and the note
# below the chart is shortened. The files end in _phone.
# The places are named in larger letters.
phone_width  <- 4.65
phone_height <- 5.8
phone_label_size <- 3.2
phone_names <- c("Legacy West", "Frisco (The Star)", "CityLine, Richardson", "Westlake", "Love Field")
phone_x_title <- "Share of the hexagon built in 2014, %"
phone_y_title <- "Change in built surface, 2014-24, points"
# Typefaces and ink of geospatialdiagnostics.com. The typefaces are fetched from Google Fonts on the first run.
green <- "#2e7d4f"; gray <- "#a9b0ae"; ink <- "#101816"; ink_soft <- "#2e3131"
font_add_google("EB Garamond", "garamond")
font_add_google("Inter", "inter")
showtext_auto()

input <- file.path(derived, "summary_hex", "surface_check_dallas.csv")
if (!file.exists(input)) stop("Run 56_surface_check_dallas.R first.")
hexes <- fread(input)
hexes[, miles := sqrt(((lat - downtown["lat"]) * 69)^2 + ((lon - downtown["lon"]) * 69 * cos(downtown["lat"] * pi / 180))^2)]
others <- hexes[jobs_added < big_gain]
spots <- hexes[jobs_added >= big_gain]
spots[, comparable := sapply(seq_len(.N), function(i) median(others[abs(surface_start - spots$surface_start[i]) <= match_surface &
                                                                      abs(miles - spots$miles[i]) <= match_miles]$surface_change))]
key <- function(lat, lon) sprintf("%.3f %.3f", lat, lon)
spots[, name := named$name[match(key(lat, lon), key(named$lat, named$lon))]]
spots[is.na(name), name := ""]
spots[, room := surface_start < room_limit]
spots[, circle := circle_max * sqrt(jobs_added / max(jobs_added))]
with_room <- spots[room == TRUE]
built_out <- spots[room == FALSE]
line_room  <- median(with_room$comparable)
line_built <- median(built_out$comparable)
chart_subtitle <- paste0("Built surface rose by a median of ", sprintf("%.1f", median(with_room$surface_change)), " points at the ", nrow(with_room),
                         " hotspots with room to build,\nagainst ", sprintf("%.1f", line_room), " points in comparable places without a job boom")
cat(gsub("\n", " ", chart_subtitle), "\n")
cat("Hotspots under", room_limit, "% built:", nrow(with_room), ". Above their comparable hexagons:", sum(with_room$surface_change > with_room$comparable),
    ". With a rise of at least", new_surface_min, "points:", sum(with_room$surface_change >= new_surface_min), "\n")
cat("Hotspots", room_limit, "% built or more:", nrow(built_out), ". Above their comparable hexagons:", sum(built_out$surface_change > built_out$comparable),
    ". Median change:", round(median(built_out$surface_change), 1), "against", round(line_built, 1), "\n")

top <- max(spots$surface_change)
chart <- ggplot(spots, aes(surface_start, surface_change)) +
  geom_hline(yintercept = 0, color = ink, linewidth = 0.4) +
  annotate("segment", x = min(spots$surface_start) - 1, xend = room_limit, y = line_room, yend = line_room, color = ink, linewidth = 0.35, linetype = "dashed") +
  annotate("segment", x = room_limit, xend = max(spots$surface_start) + 1, y = line_built, yend = line_built, color = ink, linewidth = 0.35, linetype = "dashed") +
  geom_vline(xintercept = room_limit, color = gray, linewidth = 0.35, linetype = "dotted") +
  geom_point(aes(size = circle, color = room), alpha = 0.8) +
  scale_size_identity() +
  scale_color_manual(values = c("TRUE" = green, "FALSE" = gray), guide = "none") +
  ggrepel::geom_text_repel(aes(label = name, point.size = circle), size = label_size, family = "inter", color = ink, seed = 1, max.overlaps = Inf,
                           box.padding = 0.3, point.padding = 0.15, min.segment.length = 0.25, segment.color = gray, segment.size = 0.25) +
  annotate("text", x = min(spots$surface_start) - 1, y = line_room + 0.35, label = paste0("Comparable places without a job boom: +", sprintf("%.1f", line_room)),
           hjust = 0, vjust = 0, size = 2.9, color = ink_soft, family = "inter") +
  annotate("text", x = room_limit - 0.8, y = top, label = "Room to build", hjust = 1, vjust = 1, size = 2.9, color = ink_soft, family = "inter", fontface = "italic") +
  annotate("text", x = room_limit + 0.8, y = top, label = "Mostly built in 2014", hjust = 0, vjust = 1, size = 2.9, color = ink_soft, family = "inter", fontface = "italic") +
  annotate("text", x = max(spots$surface_start), y = top - 1.2, label = firm_name, hjust = 1, vjust = 1, size = 3.1, color = ink_soft, family = "inter", fontface = "bold") +
  scale_x_continuous(name = x_title, expand = expansion(mult = c(0.04, 0.08))) +
  scale_y_continuous(name = y_title) +
  labs(title = chart_title, subtitle = chart_subtitle,
       caption = paste0("Dallas-Fort Worth. Each circle is a hexagon of 2.2 square miles that added at least ", format(big_gain, big.mark = ","),
                        " jobs, 2014-24. The size of a circle shows the jobs added.\n",
                        "Built surface is the share of land covered by roofs, roads and pavement, from Landsat satellite images\n",
                        "(Annual National Land Cover Database of the U.S. Geological Survey, fractional impervious surface).\n",
                        "It includes roads, parking and housing. A high building adds jobs without adding surface.\n",
                        "Dashed lines: the median change in hexagons that added fewer than ", format(big_gain, big.mark = ","), " jobs, were built to a similar degree in 2014\n",
                        "(within ", match_surface, " points) and lie at a similar distance from downtown Dallas (within ", match_miles, " miles).\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau (LODES); Bureau of Labor Statistics (QCEW); U.S. Geological Survey (Annual NLCD).")) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "#e3e5e3", linewidth = 0.3),
        axis.text = element_text(color = ink_soft, size = 9), axis.title.x = element_text(color = ink_soft, size = 9.5, margin = margin(6, 0, 0, 0)),
        axis.title.y = element_text(color = ink_soft, size = 9.5, margin = margin(0, 6, 0, 0)),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, color = ink, lineheight = 0.95, margin = margin(0, 0, 4, 0)),
        plot.subtitle = element_text(size = 10, color = ink_soft, lineheight = 1.1, margin = margin(0, 0, 8, 0)),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2, margin = margin(8, 0, 0, 0)),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 12, 8, 10))

dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
showtext_opts(dpi = 300)
ggsave(file.path(out_folder, "surface_check_dallas.png"), chart, width = 7.4, height = 7.2, dpi = 300)
showtext_opts(dpi = 72)
ggsave(file.path(out_folder, "surface_check_dallas.svg"), chart, width = 7.4, height = 7.2, device = grDevices::svg)
cat("The chart is in", out_folder, "as surface_check_dallas.png and surface_check_dallas.svg\n")

spots[, name_phone := ifelse(name %in% phone_names, name, "")]
chart_phone <- ggplot(spots, aes(surface_start, surface_change)) +
  geom_hline(yintercept = 0, color = ink, linewidth = 0.4) +
  annotate("segment", x = min(spots$surface_start) - 1, xend = room_limit, y = line_room, yend = line_room, color = ink, linewidth = 0.35, linetype = "dashed") +
  annotate("segment", x = room_limit, xend = max(spots$surface_start) + 1, y = line_built, yend = line_built, color = ink, linewidth = 0.35, linetype = "dashed") +
  geom_vline(xintercept = room_limit, color = gray, linewidth = 0.35, linetype = "dotted") +
  geom_point(aes(size = 0.8 * circle, color = room), alpha = 0.8) +
  scale_size_identity() +
  scale_color_manual(values = c("TRUE" = green, "FALSE" = gray), guide = "none") +
  ggrepel::geom_text_repel(aes(label = name_phone, point.size = 0.8 * circle), size = phone_label_size, family = "inter", color = ink, seed = 1, max.overlaps = Inf,
                           box.padding = 0.35, point.padding = 0.15, min.segment.length = 0.25, segment.color = gray, segment.size = 0.25) +
  annotate("text", x = min(spots$surface_start) - 1, y = line_room + 0.35, label = paste0("Comparable places: +", sprintf("%.1f", line_room)),
           hjust = 0, vjust = 0, size = 3.1, color = ink_soft, family = "inter") +
  annotate("text", x = room_limit - 0.8, y = top + 1.6, label = "Room to build", hjust = 1, vjust = 0, size = 3.1, color = ink_soft, family = "inter", fontface = "italic") +
  annotate("text", x = room_limit + 0.8, y = top + 1.6, label = "Mostly built", hjust = 0, vjust = 0, size = 3.1, color = ink_soft, family = "inter", fontface = "italic") +
  scale_x_continuous(name = phone_x_title, expand = expansion(mult = c(0.04, 0.08))) +
  scale_y_continuous(name = phone_y_title) +
  labs(subtitle = paste(strwrap(gsub("\n", " ", chart_subtitle), 54), collapse = "\n"),
       caption = paste0("Dallas-Fort Worth. Each circle is a hexagon of 2.2 square miles\nthat added at least ", format(big_gain, big.mark = ","), " jobs, 2014-24.\n",
                        "Built surface is from Landsat satellite images\n(Annual NLCD, U.S. Geological Survey).\n",
                        "Dashed lines: similar places without a job boom.\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau; BLS; USGS.")) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "#e3e5e3", linewidth = 0.3),
        axis.text = element_text(color = ink_soft, size = 9.5), axis.title.x = element_text(color = ink_soft, size = 10, margin = margin(6, 0, 0, 0)),
        axis.title.y = element_text(color = ink_soft, size = 10, margin = margin(0, 6, 0, 0)),
        plot.subtitle = element_text(size = 10.5, color = ink_soft, lineheight = 1.1, margin = margin(0, 0, 8, 0)),
        plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(hjust = 0, size = 8.5, color = ink_soft, lineheight = 1.15, margin = margin(8, 0, 0, 0)),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 12, 8, 10))
phone_file <- file.path(out_folder, "surface_check_dallas")
showtext_opts(dpi = 300)
ggsave(paste0(phone_file, "_phone.png"), chart_phone, width = phone_width, height = phone_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(phone_file, "_phone.svg"), chart_phone, width = phone_width, height = phone_height, device = grDevices::svg, bg = "white")
cat("The phone version is in the same folder as surface_check_dallas_phone.png and .svg\n")
