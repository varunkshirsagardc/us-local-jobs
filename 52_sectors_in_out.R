# 52_sectors_in_out.R
# Job growth by industry in the faster-growing and the slower-growing metro areas: in the whole area, inside and
# outside the established employment clusters, and on the land that became a cluster during the period.
# Run from the project folder:  source("52_sectors_in_out.R")
#
# Established employment clusters are the centers of the start period (2011-12) found by 17_hex_centers.R.
# The block of every job is known, so the jobs of each sector are added up inside and outside the clusters of
# each area. The areas are put in two groups, above and below the median job growth of all the areas, as measured
# for the scatter chart (scatter_all_areas.csv, written by 50_scatter_all_areas.R: run that first). Jobs are added
# over the areas of a group before growth is worked out.
#
# New clusters are land outside the established clusters that was part of a cluster by the end period
# (2023-24). They are chosen for their density at the end, so their fast growth is expected. The table shows
# whether that growth came from many industries or from a few.
#
# The correction for employers whose reported address moved is applied. 48_screen_all_areas.R writes, for each
# area, the jobs it moved between blocks in each year (transfers.csv: run that script first). The same number of
# jobs is moved here, divided among the industries in proportion to the jobs of the block they leave. The records
# do not name employers, so the industry of the jobs that moved is not known exactly.
#
# Outputs, in data/derived/summary_hex/maps_note:
#   sectors_in_out_areas.csv   jobs by area, sector, place and year
#   sectors_in_out.csv         job growth by group, sector and place
#   sectors_in_out.png, .svg   inside and outside the established clusters, one panel for each group
#   sectors_fast_slow.png, .svg  each industry in the faster-growing and the slower-growing areas
#   sectors_new_clusters.csv   the new clusters of the faster-growing areas, by industry

source("common.R")
need_packages(c("data.table", "ggplot2", "showtext", "R.utils"))
library(data.table)
library(ggplot2)
library(showtext)

out_folder <- file.path(derived, "summary_hex", "maps_note")
first_year <- 2014
last_year  <- 2024
major_share <- 2                   # a sector is drawn when it has at least this percent of the jobs of all the areas
chart_title <- "Faster-growing metros added jobs in every major\nindustry, mostly outside established clusters"
chart_title_groups <- "Faster-growing metros led in every major industry"
chart_subtitle_groups <- "Job growth by industry, 2014-24, % a year"
chart_subtitle <- "Job growth by industry inside and outside established employment clusters, 2014-24, % a year"
place_labels <- c("Rest of the metro area", "Established employment clusters")
# The version for phone screens. The sheet is as wide as a phone shows it (4.65 inches is 335 pixels), so the text
# keeps its size on the screen. The title is left out, since the web page states it above the figure, and the note
# below the chart is shortened. The files end in _phone.
# In the first chart the two groups of areas are drawn one above the other.
phone_width <- 4.65
sector_names <- c(CNS01 = "Agriculture", CNS02 = "Mining", CNS03 = "Utilities", CNS04 = "Construction", CNS05 = "Manufacturing",
                  CNS06 = "Wholesale trade", CNS07 = "Retail trade", CNS08 = "Transportation and warehousing", CNS09 = "Information",
                  CNS10 = "Finance and insurance", CNS11 = "Real estate", CNS12 = "Professional services",
                  CNS13 = "Management of companies", CNS14 = "Administrative services", CNS15 = "Education",
                  CNS16 = "Health care", CNS17 = "Arts and entertainment", CNS18 = "Accommodation and food",
                  CNS19 = "Other services", CNS20 = "Public administration")
# Typefaces and ink of geospatialdiagnostics.com. The typefaces are fetched from Google Fonts on the first run.
green <- "#2e7d4f"; gray <- "#a9b0ae"; ink <- "#101816"; ink_soft <- "#2e3131"
font_add_google("EB Garamond", "garamond")
font_add_google("Inter", "inter")
showtext_auto()

# Jobs by sector inside and outside the established clusters of each area, in the two years
sectors <- names(sector_names)
new_classes <- c("Added to a center by the end period", "New center in the end period")   # classes written by 17_hex_centers.R
areas <- read_areas()
jobs <- rbindlist(lapply(seq_len(nrow(areas)), function(m) {
  short <- areas$short[m]
  f <- file.path(derived, "areas", short, "centers_hex", "block_cells.csv")
  if (!file.exists(f)) { cat("No clusters for", areas$label[m], "\n"); return(NULL) }
  blocks <- fread(f, colClasses = list(character = "block"))
  blocks <- blocks[, .(block, place = ifelse(center_start > 0, "established", ifelse(class %in% new_classes, "new", "elsewhere")))]
  transfers_file <- file.path(derived, "areas", short, "centers_hex", "transfers.csv")
  if (!file.exists(transfers_file)) stop("Run 48_screen_all_areas.R first: it writes ", transfers_file)
  transfers <- fread(transfers_file, colClasses = list(character = c("from_block", "to_block")))
  states <- unique(metro_states(short)$st)
  one_area <- rbindlist(lapply(c(first_year, last_year), function(yr) {
    d <- rbindlist(lapply(states, function(st) read_jobs(st, yr, sectors)))
    d[, (sectors) := lapply(.SD, as.numeric), .SDcols = sectors]
    # The address correction: move the jobs of each transfer of this year from one block to the other
    moves <- transfers[year == yr]
    for (k in seq_len(nrow(moves))) {
      from <- match(moves$from_block[k], d$w_geocode)
      if (is.na(from)) next
      counts <- unlist(d[from, sectors, with = FALSE])
      if (sum(counts) <= 0) next
      part <- counts * min(1, moves$jobs[k] / sum(counts))
      to <- match(moves$to_block[k], d$w_geocode)
      if (is.na(to)) {
        new_row <- d[from]
        new_row[, w_geocode := moves$to_block[k]]
        new_row[, (sectors) := 0]
        d <- rbind(d, new_row)
        to <- nrow(d)
      }
      set(d, from, sectors, as.list(counts - part))
      set(d, to, sectors, as.list(unlist(d[to, sectors, with = FALSE]) + part))
    }
    d <- merge(d, blocks, by.x = "w_geocode", by.y = "block")
    cbind(year = yr, d[, lapply(.SD, sum), by = place, .SDcols = sectors])
  }))
  cat(areas$label[m], "done\n")
  cbind(area = sub("-Riverside", "", areas$label[m]), one_area)
}))
jobs <- melt(jobs, id.vars = c("area", "year", "place"), variable.name = "sector", value.name = "jobs")
dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
fwrite(jobs, file.path(out_folder, "sectors_in_out_areas.csv"))

# The two groups of areas
scatter_file <- file.path(out_folder, "scatter_all_areas.csv")
if (!file.exists(scatter_file)) stop("Run 50_scatter_all_areas.R first: it writes ", scatter_file)
growth_of_areas <- fread(scatter_file)[, .(area, total)]
median_growth <- median(growth_of_areas$total)
jobs <- merge(jobs, growth_of_areas[, .(area, fast = total > median_growth)], by = "area")
count <- jobs[, .(areas = uniqueN(area)), by = fast]
group_labels <- c(paste0("Faster-growing metros (", count[fast == TRUE]$areas, ")"),
                  paste0("Slower-growing metros (", count[fast == FALSE]$areas, ")"))
cat("Median job growth of the areas:", round(median_growth, 2), "% a year\n")
jobs[, group := factor(ifelse(fast, group_labels[1], group_labels[2]), levels = group_labels)]

# Growth of each sector inside and outside the clusters, with the jobs of the areas of a group added together
per_year <- function(start, end) 100 * ((end / start)^(1 / (last_year - first_year)) - 1)
jobs[, in_cluster := place == "established"]
table <- dcast(jobs[, .(jobs = sum(jobs)), by = .(group, sector, in_cluster, year)], group + sector + in_cluster ~ year, value.var = "jobs")
setnames(table, c("group", "sector", "in_cluster", "start", "end"))
table[, growth := 100 * ((end / start)^(1 / (last_year - first_year)) - 1)]
table[, percent_of_jobs := 100 * sum(start) / sum(table$start), by = sector]
table[, sector_name := sector_names[as.character(sector)]]
fwrite(table[order(group, -percent_of_jobs, -in_cluster), .(group, sector, sector_name, in_cluster, jobs_start = round(start), jobs_end = round(end),
             growth = round(growth, 2), percent_of_jobs = round(percent_of_jobs, 1))], file.path(out_folder, "sectors_in_out.csv"))

drawn <- table[percent_of_jobs >= major_share]
wide <- dcast(drawn, group + sector_name ~ in_cluster, value.var = "growth"); setnames(wide, c("group", "sector_name", "outside", "inside"))
print(wide[, .(sectors = .N, faster_outside = sum(outside > inside)), by = group])
print(wide, digits = 2)

# The share of the jobs added in each group that were outside the established clusters, for the note below the chart
outside_share <- table[, .(percent = 100 * sum((end - start)[!in_cluster]) / sum(end - start)), by = group][order(group)]
print(outside_share)

# One pair of bars for each sector, the largest sector on top, in one panel for each group
sector_order <- unique(drawn[order(percent_of_jobs)]$sector_name)
drawn[, sector_name := factor(sector_name, levels = sector_order)]
drawn[, place := factor(ifelse(in_cluster, place_labels[2], place_labels[1]), levels = place_labels)]
chart <- ggplot(drawn, aes(growth, sector_name, fill = place)) +
  geom_col(position = position_dodge2(reverse = TRUE, padding = 0), width = 0.74) +
  geom_vline(xintercept = 0, color = ink, linewidth = 0.4) +
  facet_wrap(~ group, nrow = 1) +
  scale_fill_manual(values = setNames(c(green, gray), place_labels), name = NULL) +
  scale_x_continuous(breaks = seq(-10, 10, by = 2)) +
  labs(title = chart_title, subtitle = chart_subtitle, x = NULL, y = NULL,
       caption = paste0("Employment clusters are dense areas with at least 10,000 jobs, found from the data. Established clusters are those that existed in 2011-12.\n",
                        "Faster-growing metros are those above the median job growth of the ", sum(count$areas), " metro areas (", sprintf("%.1f", median_growth), "% a year).\n",
                        "Industries with at least ", major_share, "% of all jobs, the largest on top. The jobs of the metros in each group are added together.\n",
                        "Jobs of employers whose reported address moved between nearby blocks are counted at the latest address.\n",
                        "Share of the jobs added that were outside established clusters: ", paste0(sub(" \\(.*", "", tolower(outside_share$group)), " ", round(outside_share$percent), "%", collapse = "; "), ".\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau (LODES); Bureau of Labor Statistics (QCEW).")) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(color = "#d9d9d9", linewidth = 0.3),
        panel.spacing.x = unit(1.2, "lines"), strip.text = element_text(hjust = 0, face = "bold", size = 9.5, color = ink),
        legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 6, 0), legend.key.size = unit(0.35, "cm"),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, lineheight = 1.0, color = ink), plot.subtitle = element_text(color = ink_soft), plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2), plot.caption.position = "plot",
        axis.text.y = element_text(color = ink, size = 9.5), axis.text.x = element_text(color = ink_soft),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(12, 12, 8, 12))

chart_height <- 2.6 + 0.3 * length(sector_order)
showtext_opts(dpi = 300)
ggsave(file.path(out_folder, "sectors_in_out.png"), chart, width = 7.4, height = chart_height, dpi = 300)
showtext_opts(dpi = 72)
ggsave(file.path(out_folder, "sectors_in_out.svg"), chart, width = 7.4, height = chart_height, device = grDevices::svg)

# The second chart: each industry in the whole of the faster-growing and of the slower-growing areas, with a line
# at the job growth of all industries together in the faster-growing areas
whole <- dcast(jobs[, .(jobs = sum(jobs)), by = .(group, sector, year)], group + sector ~ year, value.var = "jobs")
setnames(whole, c("group", "sector", "start", "end"))
whole[, growth := per_year(start, end)]
whole[, sector_name := sector_names[as.character(sector)]]
average_fast <- whole[group == group_labels[1], per_year(sum(start), sum(end))]
average_slow <- whole[group == group_labels[2], per_year(sum(start), sum(end))]
whole_drawn <- whole[sector_name %in% sector_order]
compare <- dcast(whole_drawn, sector_name ~ group, value.var = "growth"); setnames(compare, c("sector_name", "faster", "slower"))
cat("\nJob growth of all industries: faster-growing areas", round(average_fast, 2), " slower-growing areas", round(average_slow, 2), "\n")
cat("Major industries with job growth in the faster-growing areas:", sum(compare$faster > 0), "of", nrow(compare),
    "; in the slower-growing areas:", sum(compare$slower > 0), "\n")
cat("Industries that grew faster in the faster-growing areas than in the slower-growing areas:", sum(compare$faster > compare$slower), "\n")
cat("Industries above the job growth of all industries in the faster-growing areas:", paste(compare[faster > average_fast]$sector_name, collapse = ", "), "\n")
whole_drawn[, sector_name := factor(sector_name, levels = sector_order)]
whole_drawn[, group := factor(group, levels = group_labels)]
average_label <- paste0("All industries,\nfaster-growing metros: ", sprintf("%.1f", average_fast))
chart_groups <- ggplot(whole_drawn, aes(growth, sector_name, fill = group)) +
  geom_col(position = position_dodge2(reverse = TRUE, padding = 0), width = 0.74) +
  geom_vline(xintercept = 0, color = ink, linewidth = 0.4) +
  geom_vline(xintercept = average_fast, color = ink, linewidth = 0.4, linetype = "dashed") +
  annotate("text", x = average_fast + 0.08, y = 1.6, label = average_label, hjust = 0, vjust = 0.5, size = 2.9, lineheight = 1, color = ink_soft, family = "inter") +
  scale_fill_manual(values = setNames(c(green, gray), group_labels), name = NULL) +
  scale_x_continuous(breaks = -10:10) +
  labs(title = chart_title_groups, subtitle = chart_subtitle_groups, x = NULL, y = NULL,
       caption = paste0("Faster-growing metros are those above the median job growth of the ", sum(count$areas), " metro areas (", sprintf("%.1f", median_growth), "% a year).\n",
                        "Industries with at least ", major_share, "% of all jobs, the largest on top. The jobs of the metros in each group are added together.\n",
                        "Source: Geospatial Diagnostics. Data: Census Bureau (LODES); Bureau of Labor Statistics (QCEW).")) +
  theme_minimal(base_size = 11, base_family = "inter") +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(color = "#d9d9d9", linewidth = 0.3),
        legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 6, 0), legend.key.size = unit(0.35, "cm"),
        plot.title = element_text(family = "garamond", face = "bold", size = 20, lineheight = 1.0, color = ink), plot.subtitle = element_text(color = ink_soft), plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 7.5, color = ink_soft, lineheight = 1.2), plot.caption.position = "plot",
        axis.text.y = element_text(color = ink, size = 9.5), axis.text.x = element_text(color = ink_soft),
        plot.background = element_rect(fill = "white", color = NA), plot.margin = margin(12, 12, 8, 12))
showtext_opts(dpi = 300)
ggsave(file.path(out_folder, "sectors_fast_slow.png"), chart_groups, width = 6.4, height = chart_height, dpi = 300)
showtext_opts(dpi = 72)
ggsave(file.path(out_folder, "sectors_fast_slow.svg"), chart_groups, width = 6.4, height = chart_height, device = grDevices::svg)

# The new clusters of the faster-growing areas, by industry
new_clusters <- dcast(jobs[fast == TRUE & place == "new", .(jobs = sum(jobs)), by = .(sector, year)], sector ~ year, value.var = "jobs")
setnames(new_clusters, c("sector", "start", "end"))
all_places <- jobs[fast == TRUE, .(jobs = sum(jobs)), by = year][order(year)]$jobs
new_clusters[, `:=`(sector_name = sector_names[as.character(sector)], growth = round(per_year(start, end), 1),
                    percent_of_jobs_added_in_new_clusters = round(100 * (end - start) / sum(end - start), 1))]
cat("\nNew clusters of the faster-growing areas: jobs", round(sum(new_clusters$start)), "in", first_year, "and", round(sum(new_clusters$end)), "in", last_year,
    "; percent of the jobs added in those areas:", round(100 * sum(new_clusters$end - new_clusters$start) / (all_places[2] - all_places[1]), 1), "\n")
new_clusters <- new_clusters[order(-percent_of_jobs_added_in_new_clusters), .(sector_name, jobs_start = round(start), jobs_end = round(end), growth, percent_of_jobs_added_in_new_clusters)]
print(new_clusters)
fwrite(new_clusters, file.path(out_folder, "sectors_new_clusters.csv"))

cat("The charts are in", out_folder, "as sectors_in_out and sectors_fast_slow, .png and .svg\n")

phone_note <- paste0("Faster-growing metros are those above the median job growth\nof the ", sum(count$areas), " metro areas (", sprintf("%.1f", median_growth), "% a year).\n",
                     "Industries with at least ", major_share, "% of all jobs, the largest on top.\n",
                     "Source: Geospatial Diagnostics. Data: Census Bureau; BLS.")
phone_theme <- theme(plot.caption = element_text(hjust = 0, size = 8.5, color = ink_soft, lineheight = 1.15, margin = margin(8, 0, 0, 0)), legend.margin = margin(0, 0, 4, 0))
chart_phone <- chart + facet_wrap(~ group, ncol = 1) + guides(fill = guide_legend(nrow = 2)) +
  labs(title = NULL, subtitle = "Job growth by industry inside and outside\nestablished clusters, 2014-24, % a year",
       caption = paste0("Established clusters are dense areas with at least\n10,000 jobs that existed in 2011-12.\n", phone_note)) + phone_theme
phone_file <- file.path(out_folder, "sectors_in_out")
showtext_opts(dpi = 300)
ggsave(paste0(phone_file, "_phone.png"), chart_phone, width = phone_width, height = 2.6 + 0.5 * length(sector_order), dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(phone_file, "_phone.svg"), chart_phone, width = phone_width, height = 2.6 + 0.5 * length(sector_order), device = grDevices::svg, bg = "white")
chart_groups_phone <- chart_groups + coord_cartesian(clip = "off") + guides(fill = guide_legend(nrow = 2)) +
  labs(title = NULL, caption = phone_note) + phone_theme + theme(plot.margin = margin(12, 40, 8, 12))
phone_file <- file.path(out_folder, "sectors_fast_slow")
showtext_opts(dpi = 300)
ggsave(paste0(phone_file, "_phone.png"), chart_groups_phone, width = phone_width, height = 2.4 + 0.27 * length(sector_order), dpi = 300, bg = "white")
showtext_opts(dpi = 72)
ggsave(paste0(phone_file, "_phone.svg"), chart_groups_phone, width = phone_width, height = 2.4 + 0.27 * length(sector_order), device = grDevices::svg, bg = "white")
cat("The phone versions are in the same folder, with names that end in _phone\n")
