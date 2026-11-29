# 50_scatter_all_areas.R
# One point for every area in config/metros.csv: total job growth against the change in the share of the area's
# jobs that are in its established employment centers.
# Run from the project folder:  source("50_scatter_all_areas.R")
#
# Established employment centers are the centers of the start period (2011-12) found by 17_hex_centers.R.
# Jobs come from centers_by_year_screened.csv in each area's folder, written by 48_screen_all_areas.R
# (run that first). Center 0 is the rest of the area.
#
# Outputs, in data/derived/summary_hex/maps_note: scatter_all_areas.csv and scatter_all_areas.png and .svg

source("common.R")
need_packages(c("data.table", "ggplot2", "showtext", "ggrepel"))
library(data.table)
library(ggplot2)
library(showtext)

centers_file <- "centers_by_year_screened.csv"
out_folder   <- file.path(derived, "summary_hex", "maps_note")
first_year <- 2014
last_year  <- 2024
chart_title    <- "Dynamic metros are generating jobs faster\noutside their established employment clusters"
# Areas where the records moved a large number of jobs out of the established clusters in a single year, on paper.
# They are drawn as recorded, named in the note below the chart and not counted in the subtitle as losing share.
reporting_change <- c("New York", "Atlanta")
fast_growth <- 2                   # the subtitle counts the areas whose jobs grew by at least this much, % a year
firm_name <- "Geospatial Diagnostics LLC"   # written in the top right corner of the chart. Use "" to leave it out.
x_title <- "Annualized metro job growth, 2014-24, %"
circle_max <- 9                    # size of the circle of the largest area
y_title <- "Change in the established clusters' share of jobs, percentage points"
size_years <- c(2011, 2012)        # the circles are sized by the area's jobs, averaged over these years
areas_not_drawn <- c("Las Vegas")  # left out of the chart because they stretch the scale. They are named in the note below it.
label_size <- 2.5
# The version for phone screens. The sheet is as wide as a phone shows it (4.65 inches is 335 pixels), so the text
# keeps its size on the screen. The title is left out, since the web page states it above the figure, and the note
# below the chart is shortened. The files end in _phone.
# Only the largest areas are named, in larger letters.
phone_width  <- 4.65
phone_height <- 5.6
phone_labels <- 12          # number of areas named, the largest by jobs
phone_label_size <- 3.3
phone_x_title <- "Metro job growth, 2014-24, % a year"
phone_y_title <- "Change in clusters' share of jobs, points"
# Labels placed by hand, where the automatic placement is poor. dx and dy move the label away from the center of
# its circle, in the units of the two axes. hjust 0.5 centers the label on that position and hjust 0 starts it there.
placed_by_hand <- data.frame(area  = c("Los Angeles", "Miami"),
                             dx    = c(0, 0.07),
                             dy    = c(-0.27, -0.06),
                             hjust = c(0.5, 0))
# Typefaces and ink of geospatialdiagnostics.com. The typefaces are fetched from Google Fonts on the first run.
green <- "#2e7d4f"; gray <- "#a9b0ae"; ink <- "#101816"; ink_soft <- "#2e3131"
font_add_google("EB Garamond", "garamond")
font_add_google("Inter", "inter")
showtext_auto()

areas <- unique(read_metros()[, c("area", "area_label")])
growth <- function(a, b) 100 * ((b / a)^(1 / (last_year - first_year)) - 1)
table <- rbindlist(lapply(seq_len(nrow(areas)), function(i) {
  f <- file.path(derived, "areas", areas$area[i], "centers_hex", centers_file)
  if (!file.exists(f)) { cat("No screened centers file for", areas$area_label[i], "\n"); return(NULL) }
  all_years <- fread(f)
  size_jobs <- all_years[year %in% size_years, sum(jobs)] / length(size_years)
  x <- all_years[year %in% c(first_year, last_year)]
  x <- x[, .(jobs = sum(jobs)), by = .(part = ifelse(center == 0, "rest", "centers"), year)]
  w <- dcast(x, part ~ year, value.var = "jobs"); setnames(w, c("part", "start", "end"))
  if (!all(c("centers", "rest") %in% w$part)) { cat("No established center in", areas$area_label[i], "\n"); return(NULL) }
  data.table(area = sub("-Riverside", "", areas$area_label[i]),
             total = growth(sum(w$start), sum(w$end)),
             centers = growth(w[part == "centers"]$start, w[part == "centers"]$end),
             rest = growth(w[part == "rest"]$start, w[part == "rest"]$end),
             share_start = 100 * w[part == "centers"]$start / sum(w$start),
             share_end = 100 * w[part == "centers"]$end / sum(w$end),
             jobs_for_size = round(size_jobs))
}))
table[, share_change := share_end - share_start]
dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
fwrite(table[order(-total), lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)], file.path(out_folder, "scatter_all_areas.csv"))
cat("Areas drawn:", nrow(table), " Centers lost share in", sum(table$share_change < 0), " Correlation of total growth with the change in share:",
    round(cor(table$total, table$share_change), 2), "\n")

left_out <- table[area %in% areas_not_drawn]
drawn <- table[!area %in% areas_not_drawn]
left_out_note <- if (nrow(left_out) == 0) "" else paste0(" Not shown: ", paste0(left_out$area, " (job growth ", sprintf("%.1f", left_out$total),
                 "% a year, change in share ", sprintf("%+.1f", left_out$share_change), " points)", collapse = "; "), ".")
# The size of each circle, so that its area is in proportion to the jobs of the metro area. The labels are told
# the size of their circle, so that a label is placed outside it.
drawn[, circle := circle_max * sqrt(jobs_for_size / max(jobs_for_size))]
by_hand <- merge(drawn, placed_by_hand, by = "area")
drawn[, label_auto := ifelse(area %in% placed_by_hand$area, "", area)]
x_right <- max(drawn$total)
# The subtitle counts every area, including any left out of the chart and named in the note below it
fast <- table[total >= fast_growth]
chart_subtitle <- paste0("Established clusters lost share in at least ", sum(fast$share_change < 0 & !fast$area %in% reporting_change), " of the ", nrow(fast), " metros that grew by ", fast_growth, "% a year or more")
chart <- ggplot(drawn, aes(total, share_change)) +
  geom_hline(yintercept = 0, color = ink, linewidth = 0.4) +
  geom_point(aes(size = circle), color = green, alpha = 0.75) +
  scale_size_identity() +
  ggrepel::geom_text_repel(aes(label = label_auto, point.size = circle), size = label_size, family = "inter", color = ink, seed = 1, max.overlaps = Inf,
                           box.padding = 0.3, point.padding = 0.15, min.segment.length = 0.25, segment.color = gray, segment.size = 0.25) +
  geom_text(data = by_hand, aes(total + dx, share_change + dy, label = area, hjust = hjust), size = label_size, family = "inter", color = ink) +
  annotate("text", x = x_right, y = max(drawn$share_change), label = firm_name, hjust = 1, vjust = 0.5, size = 3.1, color = ink_soft, family = "inter", fontface = "bold") +
  annotate("text", x = x_right, y = 0.25, label = "Clusters gained share", hjust = 1, vjust = 0, size = 2.9, color = ink_soft, family = "inter", fontface = "italic") +
  annotate("text", x = x_right, y = -0.25, label = "Clusters lost share", hjust = 1, vjust = 1, size = 2.9, color = ink_soft, family = "inter", fontface = "italic") +
  scale_x_continuous(name = x_title) +
  scale_y_continuous(name = y_title) +
  labs(title = chart_title, subtitle = chart_subtitle,
       caption = paste0("Employment clusters are dense areas with at least 10,000 jobs, found from the data. Established clusters are those that existed in 2011-12.\n",
                        nrow(drawn), " metro areas. The size of a circle shows the area's jobs in ", min(size_years), "-", substr(max(size_years), 3, 4), ".\n",
                        if (nchar(left_out_note) > 0) paste0(trimws(left_out_note), "\n") else "",
                        "In ", paste(reporting_change, collapse = " and "), " the loss of share shown reflects a one-year change in where the records place a large number of jobs.\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau (LODES); Bureau of Labor Statistics (QCEW).")) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "#e3e5e3", linewidth = 0.3),
        axis.text = element_text(color = ink_soft, size = 9), axis.title.x = element_text(color = ink_soft, size = 9.5, margin = margin(6, 0, 0, 0)),
        axis.title.y = element_text(color = ink_soft, size = 9.5, margin = margin(0, 6, 0, 0)),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, color = ink, lineheight = 0.95, margin = margin(0, 0, 4, 0)),
        plot.subtitle = element_text(size = 10, color = ink_soft, lineheight = 1.1, margin = margin(0, 0, 8, 0)),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2, margin = margin(8, 0, 0, 0)),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 12, 8, 10))

showtext_opts(dpi = 300)
ggsave(file.path(out_folder, "scatter_all_areas.png"), chart, width = 7.4, height = 7.6, dpi = 300)
showtext_opts(dpi = 72)
ggsave(file.path(out_folder, "scatter_all_areas.svg"), chart, width = 7.4, height = 7.6, device = grDevices::svg)
cat("The chart is in", out_folder, "as scatter_all_areas.png and scatter_all_areas.svg\n")

drawn[, label_phone := ifelse(frank(-jobs_for_size) <= phone_labels, sub("-San Jose", "", area), "")]
chart_phone <- ggplot(drawn, aes(total, share_change)) +
  geom_hline(yintercept = 0, color = ink, linewidth = 0.4) +
  geom_point(aes(size = 0.8 * circle), color = green, alpha = 0.75) +
  scale_size_identity() +
  ggrepel::geom_text_repel(aes(label = label_phone, point.size = 0.8 * circle), size = phone_label_size, family = "inter", color = ink, seed = 1, max.overlaps = Inf,
                           box.padding = 0.35, point.padding = 0.15, min.segment.length = 0.25, segment.color = gray, segment.size = 0.25) +
  annotate("text", x = x_right, y = 0.25, label = "Clusters gained share", hjust = 1, vjust = 0, size = 3.2, color = ink_soft, family = "inter", fontface = "italic") +
  annotate("text", x = x_right, y = -0.25, label = "Clusters lost share", hjust = 1, vjust = 1, size = 3.2, color = ink_soft, family = "inter", fontface = "italic") +
  scale_x_continuous(name = phone_x_title) +
  scale_y_continuous(name = phone_y_title) +
  labs(subtitle = paste(strwrap(chart_subtitle, 52), collapse = "\n"),
       caption = paste0("The ", phone_labels, " largest of the ", nrow(drawn), " metro areas are named.\nThe size of a circle shows the area's jobs.\n",
                        paste(reporting_change, collapse = " and "), " reflect a one-year change\nin where the records place a large number of jobs.\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau; BLS.")) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "#e3e5e3", linewidth = 0.3),
        axis.text = element_text(color = ink_soft, size = 9.5), axis.title.x = element_text(color = ink_soft, size = 10, margin = margin(6, 0, 0, 0)),
        axis.title.y = element_text(color = ink_soft, size = 10, margin = margin(0, 6, 0, 0)),
        plot.subtitle = element_text(size = 10.5, color = ink_soft, lineheight = 1.1, margin = margin(0, 0, 8, 0)),
        plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(hjust = 0, size = 8.5, color = ink_soft, lineheight = 1.15, margin = margin(8, 0, 0, 0)),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(10, 12, 8, 10))
phone_file <- file.path(out_folder, "scatter_all_areas")
showtext_opts(dpi = 300)
ggsave(paste0(phone_file, "_phone.png"), chart_phone, width = phone_width, height = phone_height, dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(phone_file, "_phone.svg"), chart_phone, width = phone_width, height = phone_height, device = grDevices::svg, bg = "white")
cat("The phone version is in the same folder as scatter_all_areas_phone.png and .svg\n")
