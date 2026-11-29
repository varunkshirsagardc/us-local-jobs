# 59_artifact_chart.R
# What the check on reported addresses changes: the hexagons of one metro area with the largest job gains in the
# records as published, with their gains before and after the check.
# Run from the project folder:  source("59_artifact_chart.R")
#
# The records place a job at the address an employer reports. When a large employer's reported address moves between
# nearby blocks, the records show a large gain in one place and a large loss in another, although nobody moved.
# 48_screen_all_areas.R finds such cases and counts the jobs at the later address in every year (run it first).
#
# Jobs as published are read from data/derived/areas/<area>/block_jobs.csv, and jobs after the check from
# centers_hex/cells_screened.csv. Both are added up by hexagon of about 2 square miles (H3 resolution 7, as on the maps).
#
# Outputs, in data/derived/summary_hex/maps_note:
#   artifact_spots.csv              the hexagons with the largest gains as published, before and after the check
#   artifact_spots.png and .svg     the chart, and a version for phone screens whose names end in _phone

source("common.R")
need_packages(c("data.table", "sf", "h3jsr", "ggplot2", "showtext"))
library(data.table)
library(ggplot2)
library(showtext)

area_short <- "dallas"
area_label <- "Dallas-Fort Worth"
first_year <- 2014
last_year  <- 2024
hex_res    <- 7             # H3 resolution of the hexagons, as on the maps
top_spots  <- 10            # number of hexagons shown: those with the largest gains as published
big_change <- 5000          # the note below the chart counts the hexagons that gained or lost at least this many jobs
artifact_share <- 0.5       # a gain that falls by more than this share after the check is counted as an artifact
# Names for hexagons, by the center of the hexagon. A hexagon without a name here is labeled with its county.
named <- data.table(lat = c(33.081, 32.909, 32.777, 33.104, 32.992),
                    lon = c(-96.834, -97.032, -97.441, -96.830, -96.704),
                    name = c("Legacy West", "DFW Airport", "West Fort Worth", "Frisco (The Star)", "CityLine, Richardson"))
series_labels <- c("As published", "After the address check")
out_folder <- file.path(derived, "summary_hex", "maps_note")
# The version for phone screens. The sheet is as wide as a phone shows it (4.65 inches is 335 pixels), so the text
# keeps its size on the screen. The title is left out, since the web page states it above the figure.
phone_width <- 4.65

green <- "#2e7d4f"; gray <- "#a9b0ae"; ink <- "#101816"; ink_soft <- "#2e3131"
font_add_google("EB Garamond", "garamond")
font_add_google("Inter", "inter")
showtext_auto()

folder <- file.path(derived, "areas", area_short)
blocks_file <- file.path(folder, "block_jobs.csv")
cells_file  <- file.path(folder, "centers_hex", "block_cells.csv")
after_file  <- file.path(folder, "centers_hex", "cells_screened.csv")
if (!all(file.exists(blocks_file, cells_file, after_file))) stop("Run 18_run_all_areas.R and 48_screen_all_areas.R first.")
year_columns <- paste0("jobs_", c(first_year, last_year))

# Jobs by hexagon as published
blocks <- fread(blocks_file, select = c("block", "ctyname", year_columns), colClasses = list(character = "block"))
setnames(blocks, year_columns, c("start", "end"))
blocks <- merge(blocks, fread(cells_file, select = c("block", "cell"), colClasses = list(character = c("block", "cell"))), by = "block")
parents <- unique(blocks[, .(cell)])
parents[, hexagon := h3jsr::get_parent(cell, res = hex_res)]
blocks <- merge(blocks, parents, by = "cell")
published <- blocks[, .(added_published = sum(end) - sum(start)), by = hexagon]
county <- blocks[, .(jobs = sum(start + end)), by = .(hexagon, ctyname)][order(hexagon, -jobs)][, .(county = sub(",.*", "", ctyname[1])), by = hexagon]

# Jobs by hexagon after the check
cells <- fread(after_file, select = c("cell", year_columns), colClasses = list(character = "cell"))
setnames(cells, year_columns, c("start", "end"))
parents <- unique(cells[, .(cell)])
parents[, hexagon := h3jsr::get_parent(cell, res = hex_res)]
cells <- merge(cells, parents, by = "cell")
checked <- cells[, .(added_checked = sum(end) - sum(start)), by = hexagon]

both <- merge(published, checked, by = "hexagon", all = TRUE)
both[is.na(added_published), added_published := 0]
both[is.na(added_checked), added_checked := 0]
both <- merge(both, county, by = "hexagon", all.x = TRUE)
where <- sf::st_coordinates(h3jsr::cell_to_point(both$hexagon))
both[, `:=`(lat = round(where[, 2], 3), lon = round(where[, 1], 3))]
key <- function(lat, lon) sprintf("%.3f %.3f", lat, lon)
both[, name := named$name[match(key(lat, lon), key(named$lat, named$lon))]]
both[is.na(name), name := county]

spots <- both[order(-added_published)][seq_len(top_spots)]
spots[, rank := seq_len(.N)]
spots[, artifact := added_checked < (1 - artifact_share) * added_published]
spots[, label := paste0(rank, ". ", name)]
artifacts <- sum(spots$artifact)
dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
fwrite(spots[, .(rank, name, county, lat, lon, added_published = round(added_published), added_checked = round(added_checked), artifact)],
       file.path(out_folder, "artifact_spots.csv"))

gains_before <- sum(both$added_published >= big_change); gains_after <- sum(both$added_checked >= big_change)
losses_before <- sum(both$added_published <= -big_change); losses_after <- sum(both$added_checked <= -big_change)
cat(area_label, ": the", top_spots, "hexagons with the largest gains as published\n")
print(spots[, .(rank, name, lat, lon, added_published = round(added_published), added_checked = round(added_checked), artifact)])
cat("Of these", top_spots, ", gains that fall by more than", 100 * artifact_share, "percent after the check:", artifacts, "\n")
cat("Hexagons that gained at least", big_change, "jobs: as published", gains_before, ", after the check", gains_after, "\n")
cat("Hexagons that lost at least", big_change, "jobs: as published", losses_before, ", after the check", losses_after, "\n")

# The chart: one pair of bars for each hexagon, the largest gain as published on top
words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")
chart_title <- paste0("Artifacts of record-keeping account for ", words[artifacts], " of the\n", words[top_spots], " strongest growth spots in ", area_label)
chart_subtitle <- sprintf("Jobs added, %d-%s, in the %d hexagons with the largest gains in the records as published", first_year, substr(last_year, 3, 4), top_spots)
note <- paste0("Each hexagon covers 2.2 square miles. The records place a job at the address an employer reports.\n",
               "Where a large employer's reported address moved between nearby blocks, the records show a gain in one\n",
               "place and a loss in another. The check counts those jobs at the later address in every year.\n",
               "Hexagons that lost at least ", format(big_change, big.mark = ","), " jobs: ", losses_before, " as published, ", losses_after, " after the check.\n",
               "Source: Geospatial Diagnostics. Data: Census Bureau (LODES); Bureau of Labor Statistics (QCEW).")
bars <- melt(spots, id.vars = "label", measure.vars = c("added_published", "added_checked"), variable.name = "series", value.name = "jobs")
bars[, series := factor(series, levels = c("added_published", "added_checked"), labels = series_labels)]
bars[, label := factor(label, levels = rev(spots$label))]
chart <- ggplot(bars, aes(jobs, label, fill = series)) +
  geom_col(position = position_dodge2(reverse = TRUE, padding = 0), width = 0.74) +
  geom_vline(xintercept = 0, color = ink, linewidth = 0.4) +
  scale_fill_manual(values = setNames(c(gray, green), series_labels), name = NULL) +
  scale_x_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE), expand = expansion(mult = c(0.01, 0.05))) +
  labs(title = chart_title, subtitle = chart_subtitle, x = NULL, y = NULL, caption = note) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(color = "#d9d9d9", linewidth = 0.3),
        legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 8, 0), legend.key.size = unit(0.35, "cm"),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, lineheight = 1.0, color = ink), plot.subtitle = element_text(color = ink_soft, size = 9.5), plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2), plot.caption.position = "plot",
        axis.text.y = element_text(color = ink, size = 10), axis.text.x = element_text(color = ink_soft),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(12, 12, 8, 12))
chart_file <- file.path(out_folder, "artifact_spots")
chart_height <- 2.9 + 0.36 * top_spots
showtext_opts(dpi = 300)
ggsave(paste0(chart_file, ".png"), chart, width = 6.4, height = chart_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(chart_file, ".svg"), chart, width = 6.4, height = chart_height, device = grDevices::svg, bg = "white")

phone_note <- paste0("Each hexagon covers 2.2 square miles.\nWhere a large employer's reported address moved\nbetween nearby blocks, the records show a gain in one\nplace and a loss in another.\n",
                     "Source: Geospatial Diagnostics. Data: Census Bureau; BLS.")
chart_phone <- chart + guides(fill = guide_legend(nrow = 2)) +
  labs(title = NULL, subtitle = sprintf("Jobs added, %d-%s, in the %d hexagons with the\nlargest gains in the records as published", first_year, substr(last_year, 3, 4), top_spots), caption = phone_note) +
  theme(plot.caption = element_text(hjust = 0, size = 8.5, color = ink_soft, lineheight = 1.15, margin = margin(8, 0, 0, 0)), plot.subtitle = element_text(color = ink_soft, size = 10.5))
phone_height <- 2.6 + 0.33 * top_spots
showtext_opts(dpi = 300)
ggsave(paste0(chart_file, "_phone.png"), chart_phone, width = phone_width, height = phone_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(chart_file, "_phone.svg"), chart_phone, width = phone_width, height = phone_height, device = grDevices::svg, bg = "white")
cat("The chart is", paste0(chart_file, ".png"), "and .svg, with a phone version beside it\n")
