# 46_centers_chart.R
# The chart for the public note: job growth in established employment centers and in the rest of each metro area,
# with total job growth printed at the end of each row.
# Run from the project folder:
#      source("46_centers_chart.R")
#
# Established employment centers are the centers of the start period (2011-12) found by 17_hex_centers.R.
# The rest of the area is everything outside them. Jobs come from the file named in centers_file in each area's
# folder, where center 0 is the rest of the area.
#
# Outputs, in data/derived/summary_hex/maps_note: centers_vs_rest.csv and centers_vs_rest_<first year>_<last year>.png and .svg

source("common.R")
need_packages(c("data.table", "ggplot2", "showtext"))
library(data.table)
library(ggplot2)
library(showtext)

# The areas drawn, by the column type of config/metros.csv. The first three types are the 19 areas of the note.
# Set to NULL to draw every area.
types_drawn  <- c("Legacy", "Sun Belt", "West")
# Jobs by center and year are read from data/derived/areas/<area>/centers_hex. The screened file is written by
# 48_screen_all_areas.R (run that first): large employers whose reported address moved are held at one address.
# Use "centers_by_year.csv" for the figures before that check.
centers_file <- "centers_by_year_screened.csv"
out_folder   <- file.path(derived, "summary_hex", "maps_note")
first_year <- 2014
last_year  <- 2024
per_year   <- TRUE      # TRUE: compound growth in percent a year. FALSE: percent over the whole period.
chart_title <- "Job booms are happening outside\nthe established employment clusters"
# The version for phone screens. The sheet is as wide as a phone shows it (4.65 inches is 335 pixels), so the text
# keeps its size on the screen. The title is left out, since the web page states it above the figure, and the note
# below the chart is shortened. The files end in _phone.
phone_width   <- 4.65
phone_caption <- paste0("Clusters are dense areas with at least 10,000 jobs.\nEstablished clusters are those of 2011-12.\n",
                        "New York and Atlanta reflect a one-year change\nin where the records place a large number of jobs.\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau; BLS.")
# Typefaces and ink of geospatialdiagnostics.com: EB Garamond for titles and Inter for everything else.
# Growth is drawn in green, the comparison series in gray. The typefaces are fetched from Google Fonts on the first run.
green <- "#2e7d4f"; gray <- "#a9b0ae"; ink <- "#101816"; ink_soft <- "#2e3131"
font_add_google("EB Garamond", "garamond")
font_add_google("Inter", "inter")
showtext_auto()
showtext_opts(dpi = 300)

areas <- read_metros()
if (!is.null(types_drawn)) areas <- areas[areas$type %in% types_drawn, ]
areas <- unique(areas[, c("area", "area_label")])
growth <- function(a, b) { g <- b / a; if (per_year) g <- g^(1 / (last_year - first_year)); 100 * (g - 1) }
table <- rbindlist(lapply(seq_len(nrow(areas)), function(i) {
  f <- file.path(derived, "areas", areas$area[i], "centers_hex", centers_file)
  if (!file.exists(f)) { cat("No centers file for", areas$area_label[i], "\n"); return(NULL) }
  x <- fread(f)[year %in% c(first_year, last_year)]
  x <- x[, .(jobs = sum(jobs)), by = .(part = ifelse(center == 0, "rest", "centers"), year)]
  w <- dcast(x, part ~ year, value.var = "jobs"); setnames(w, c("part", "start", "end"))
  data.table(area = sub("-Riverside", "", areas$area_label[i]),
             total = growth(sum(w$start), sum(w$end)),
             centers = growth(w[part == "centers"]$start, w[part == "centers"]$end),
             rest = growth(w[part == "rest"]$start, w[part == "rest"]$end),
             jobs_start = round(sum(w$start)), percent_of_jobs_in_centers = round(100 * w[part == "centers"]$start / sum(w$start), 1))
}))
setorder(table, total)
out <- out_folder
dir.create(out, recursive = TRUE, showWarnings = FALSE)
fwrite(cbind(first_year = first_year, last_year = last_year, per_year = per_year, table[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)]),
       file.path(out, "centers_vs_rest.csv"))
print(table[order(-total)], digits = 3)

table[, area := factor(area, levels = area)]
bars <- melt(table, id.vars = "area", measure.vars = c("centers", "rest"), variable.name = "part", value.name = "value")
bars[, part := factor(part, levels = c("rest", "centers"), labels = c("Rest of the metro area", "Established employment clusters"))]
top <- max(bars$value); bottom <- min(0, min(bars$value))
step <- if (top - bottom > 20) 5 else 1
number_at <- top + 0.28 * (top - bottom)
unit <- if (per_year) "% a year" else "%"
chart <- ggplot(bars, aes(value, area, fill = part)) +
  geom_col(position = position_dodge2(reverse = TRUE, padding = 0), width = 0.74) +
  geom_vline(xintercept = 0, color = ink, linewidth = 0.4) +
  geom_text(data = table, aes(x = number_at, y = area, label = sprintf("%+.1f", total)), inherit.aes = FALSE, hjust = 1, fontface = "bold", size = 3.6, color = ink, family = "inter") +
  annotate("text", x = number_at, y = nrow(table) + 0.75, label = paste0("Total job growth\n(", unit, ")"), hjust = 1, vjust = 0, size = 3, color = ink_soft, lineheight = 0.95, family = "inter") +
  scale_fill_manual(values = c("Rest of the metro area" = green, "Established employment clusters" = gray), name = NULL) +
  scale_x_continuous(breaks = seq(floor(bottom / step) * step, floor(top / step) * step, by = step), limits = c(bottom - 0.02 * (top - bottom), number_at)) +
  coord_cartesian(clip = "off") +
  labs(title = chart_title, subtitle = sprintf("Change in jobs, %d-%s, %s", first_year, substr(last_year, 3, 4), unit), x = NULL, y = NULL,
       caption = "Employment clusters are dense areas with at least 10,000 jobs, found from the data.\nEstablished clusters are those that existed in 2011-12.\nIn New York and Atlanta the gap shown reflects a one-year change in where the records place a large number of jobs.\nWith that set aside, the clusters lead in New York and the two are close in Atlanta.\nSource: Geospatial Diagnostics. Data: Census Bureau (LODES); Bureau of Labor Statistics (QCEW).") +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(color = "#d9d9d9", linewidth = 0.3),
        legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 14, 0), legend.key.size = unit(0.35, "cm"),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, lineheight = 1.0, color = ink), plot.subtitle = element_text(color = ink_soft), plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft), plot.caption.position = "plot",
        axis.text.y = element_text(color = ink, size = 10), axis.text.x = element_text(color = ink_soft),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(12, 12, 8, 12))
chart_file <- file.path(out, sprintf("centers_vs_rest_%d_%d", first_year, last_year))
ggsave(paste0(chart_file, ".png"), chart, width = 6.4, height = 2.2 + 0.31 * nrow(table), dpi = 300)
showtext_opts(dpi = 72)
ggsave(paste0(chart_file, ".svg"), chart, width = 6.4, height = 2.2 + 0.31 * nrow(table), device = grDevices::svg)
cat("\nThe chart is", paste0(chart_file, ".png"), "and .svg\n")

chart_phone <- chart + labs(title = NULL, caption = phone_caption) + guides(fill = guide_legend(nrow = 2)) +
  theme(legend.margin = margin(0, 0, 8, 0), plot.caption = element_text(hjust = 0, size = 8.5, color = ink_soft, lineheight = 1.15, margin = margin(8, 0, 0, 0)))
phone_height <- 2.3 + 0.27 * nrow(table)
showtext_opts(dpi = 300)
ggsave(paste0(chart_file, "_phone.png"), chart_phone, width = phone_width, height = phone_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(chart_file, "_phone.svg"), chart_phone, width = phone_width, height = phone_height, device = grDevices::svg, bg = "white")
cat("The phone version is", paste0(chart_file, "_phone.png"), "and .svg\n")
