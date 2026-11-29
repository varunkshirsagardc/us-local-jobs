# 55_readme_numbers.R
# Prints every figure quoted in README.md and writes the same lines to a text file, so that each claim can be traced
# to code. It draws nothing and changes no other file.
# Run from the project folder, after the other steps:  source("55_readme_numbers.R")
#
# Basis of the figures. Jobs are compared between first_year and last_year. Established clusters are those of 2011-12.
# "As published" means the records before the check on reported addresses (centers_by_year.csv). "After the address
# check" means the records after it (centers_by_year_screened.csv, written by 48_screen_all_areas.R).
#
# Inputs:
#   data/derived/areas/<area>/centers_hex/centers_by_year.csv and centers_by_year_screened.csv
#   data/derived/summary_hex/center_robustness_summary.csv      written by 49_center_robustness.R
#   data/derived/summary_hex/maps_note/scatter_all_areas.csv    written by 50_scatter_all_areas.R
#   data/derived/summary_hex/maps_note/sectors_in_out.csv and sectors_in_out_areas.csv, written by 52_sectors_in_out.R
#   data/derived/areas/<area>/centers_hex/cells_screened.csv and cbd.csv, for the distance from downtown
#   data/raw/qcew/<year>_annual_by_area.zip, for the jobs of the whole country
#   data/derived/summary_hex/maps_note/artifact_spots.csv, written by 59_artifact_chart.R
# Output: data/derived/summary_hex/readme_numbers.txt

source("common.R")
need_packages(c("data.table", "sf", "h3jsr"))
library(data.table)

first_year  <- 2014
last_year   <- 2024
large_types <- c("Legacy", "Sun Belt", "West")   # the types in config/metros.csv that make up the large areas
fast_growth <- 2                                 # areas with job growth of at least this much, % a year, are reported as a group
major_share <- 2                                 # a major industry has at least this percent of all jobs
# Areas where the records moved a large number of jobs out of the established clusters in a single year. Each is
# also measured from the year of that change. They are not counted in the "at least" figures.
# moved_out is the number of jobs that left the clusters for the rest of the area on paper, where the blocks are known.
# In Atlanta a block at the airport lost about 35,000 jobs in 2018, and 22,471 of them appeared in a block outside the clusters.
reporting_change <- data.frame(area = c("New York", "Atlanta"), from = c(2015, 2018), moved_out = c(NA, 22471))

# Distance from downtown: the areas reported and the limits of the bands, in miles from the center of the area.
# The center is the jobs-weighted midpoint of the central business district found by 17_hex_centers.R (cbd.csv, start period).
band_areas <- c(dallas = "Dallas-Fort Worth", chicago = "Chicago")
band_miles <- c(0, 3, 10, 25)
# Figures quoted on the website for one area and one of its hexagons, named by a point inside it
site_area <- c(dallas = "Dallas-Fort Worth")
site_hexagon <- c(name = "Legacy West", lon = "-96.834", lat = "33.081")
site_hex_res <- 7

lines_out <- character(0)
say <- function(...) { text <- paste0(...); cat(text, "\n", sep = ""); lines_out <<- c(lines_out, text) }
rate <- function(start, end, n_years) 100 * ((end / start)^(1 / n_years) - 1)

# Jobs and job growth in the established clusters and in the rest of one area, between year_from and last_year
area_row <- function(short, label, file, year_from = first_year) {
  f <- file.path(derived, "areas", short, "centers_hex", file)
  if (!file.exists(f)) return(NULL)
  x <- fread(f)
  jobs_in <- function(in_cluster, yr) sum(x$jobs[(x$center > 0) == in_cluster & x$year == yr])
  c0 <- jobs_in(TRUE, year_from);  c1 <- jobs_in(TRUE, last_year)
  r0 <- jobs_in(FALSE, year_from); r1 <- jobs_in(FALSE, last_year)
  if (c0 == 0 || r0 == 0) return(NULL)
  n <- last_year - year_from
  data.table(area = label, centers = rate(c0, c1, n), rest = rate(r0, r1, n), total = rate(c0 + r0, c1 + r1, n),
             centers_start = c0, rest_start = r0, centers_end = c1, rest_end = r1)
}
areas <- unique(read_metros()[, c("area", "area_label", "type")])
areas$area_label <- sub("-Riverside", "", areas$area_label)
all_rows <- function(file) rbindlist(lapply(seq_len(nrow(areas)), function(i) area_row(areas$area[i], areas$area_label[i], file)))
published <- all_rows("centers_by_year.csv")
checked   <- all_rows("centers_by_year_screened.csv")
if (nrow(checked) == 0) stop("No results found. Run 48_screen_all_areas.R first.")
checked[, share_change := 100 * (centers_end / (centers_end + rest_end) - centers_start / (centers_start + rest_start))]
names_of <- function(x) if (length(x) == 0) "none" else paste(x, collapse = ", ")

say("Figures quoted in README.md. Job growth is in percent a year, ", first_year, " to ", last_year, ".")
say("Written ", format(Sys.time(), "%Y-%m-%d %H:%M"))

# 1. The large areas: job growth in the established clusters and in the rest of each area
large <- areas$area_label[areas$type %in% large_types]
lp <- published[area %in% large]
lc <- checked[area %in% large]
doubtful <- lc[area %in% reporting_change$area & rest > centers]$area
say("")
say("1. LARGE AREAS (", nrow(lc), ")")
say("Rest of the area ahead of the established clusters, as published: ", sum(lp$rest > lp$centers), " of ", nrow(lp),
    ". Clusters ahead in: ", names_of(lp[centers >= rest]$area))
say("Rest of the area ahead of the established clusters, after the address check: ", sum(lc$rest > lc$centers), " of ", nrow(lc),
    ". Clusters ahead in: ", names_of(lc[centers >= rest]$area))
say("Areas with a one-year reporting change that are counted above as rest ahead: ", names_of(doubtful))
say("At least: ", sum(lc$rest > lc$centers) - length(doubtful), " of ", nrow(lc), " (the count after the address check, less those areas)")
say("Established clusters, all large areas added together, after the address check: ",
    sprintf("%.1f", 100 * sum(lc$centers_start) / sum(lc$centers_start + lc$rest_start)), "% of the jobs of ", first_year, " and ",
    sprintf("%.1f", 100 * sum(lc$centers_end - lc$centers_start) / sum(lc$centers_end + lc$rest_end - lc$centers_start - lc$rest_start)), "% of the jobs added")
say("Each large area after the address check: clusters, rest, total")
for (i in order(-lc$total)) say(sprintf("   %-26s %5.2f  %5.2f  %5.2f", lc$area[i], lc$centers[i], lc$rest[i], lc$total[i]))

# 2. The areas with a reporting change, measured from the year of the change
say("")
say("2. AREAS WITH A ONE-YEAR REPORTING CHANGE, after the address check")
for (i in seq_len(nrow(reporting_change))) {
  a <- reporting_change$area[i]
  whole  <- lc[area == a]
  later  <- area_row(areas$area[areas$area_label == a][1], a, "centers_by_year_screened.csv", reporting_change$from[i])
  if (nrow(whole) == 0 || is.null(later)) { say(a, ": not found"); next }
  say(sprintf("%s: from %d, clusters %.2f and rest %.2f. From %d, clusters %.2f and rest %.2f.", a, first_year, whole$centers, whole$rest,
              reporting_change$from[i], later$centers, later$rest))
  moved <- reporting_change$moved_out[i]
  if (!is.na(moved)) say(sprintf("%s: from %d, with the %s jobs that left the clusters on paper counted in them again in %d, clusters %.2f and rest %.2f.", a, first_year,
                                 format(moved, big.mark = ","), last_year, rate(whole$centers_start, whole$centers_end + moved, last_year - first_year),
                                 rate(whole$rest_start, whole$rest_end - moved, last_year - first_year)))
}

# 3. Other definitions of a cluster
say("")
say("3. OTHER DEFINITIONS OF A CLUSTER (records as published)")
robust_file <- file.path(derived, "summary_hex", "center_robustness_summary.csv")
if (file.exists(robust_file)) {
  robust <- fread(robust_file)
  alternatives <- robust[definition != "main analysis" & !(share == robust[definition == "main analysis"]$share[1] & minimum == robust[definition == "main analysis"]$minimum[1])]
  say("Alternative definitions: ", nrow(alternatives), ". Areas where the rest is ahead, across the main definition and the alternatives: ",
      min(robust$rest_ahead_in), " to ", max(robust$rest_ahead_in), " of ", max(robust$areas))
} else say("Not available. Run 49_center_robustness.R.")

# 4. All areas: the clusters' share of jobs
fast <- checked[total >= fast_growth]
set_aside <- reporting_change$area
fit <- lm(centers ~ rest, data = checked)
say("")
say("4. ALL AREAS (", nrow(checked), "), after the address check")
say("Established clusters lost a share of their area's jobs in ", sum(checked$share_change < 0), " of ", nrow(checked),
    ". Gained share in: ", names_of(checked[share_change >= 0]$area))
say("With ", names_of(set_aside), " set aside as not having lost share: ", sum(checked$share_change < 0 & !checked$area %in% set_aside))
say("Areas with job growth of ", fast_growth, "% a year or more: ", nrow(fast), ". Clusters lost share in ", sum(fast$share_change < 0),
    ". Gained share in: ", names_of(fast[share_change >= 0]$area))
say("With ", names_of(set_aside), " set aside: ", sum(fast$share_change < 0 & !fast$area %in% set_aside), " of ", nrow(fast))
say("Median job growth of the areas: ", sprintf("%.2f", median(checked$total)))
say("Job growth in the clusters against job growth in the rest of the area: slope ", sprintf("%.2f", coef(fit)[2]),
    ", correlation ", sprintf("%.2f", cor(checked$centers, checked$rest)))

# 5. Industries, in the faster-growing and slower-growing halves of the areas
say("")
say("5. INDUSTRIES, after the address check")
sector_file <- file.path(derived, "summary_hex", "maps_note", "sectors_in_out.csv")
if (file.exists(sector_file)) {
  s <- fread(sector_file)
  # The share of each industry in all jobs is worked out again here, since the file holds it rounded to one decimal
  s[, percent_of_jobs := 100 * sum(jobs_start) / sum(s$jobs_start), by = sector_name]
  for (g in unique(s$group)) {
    d <- s[group == g]
    major <- d[percent_of_jobs >= major_share]
    w <- dcast(major, sector_name ~ in_cluster, value.var = "growth"); setnames(w, c("sector_name", "outside", "inside"))
    whole <- d[, .(start = sum(jobs_start), end = sum(jobs_end)), by = sector_name]
    whole_major <- whole[sector_name %in% major$sector_name]
    outside <- d[in_cluster == FALSE]
    say(g)
    say("   Job growth of all industries: ", sprintf("%.2f", rate(sum(d$jobs_start), sum(d$jobs_end), last_year - first_year)))
    say("   Major industries: ", nrow(w), ". With job growth: ", sum(whole_major$end > whole_major$start), ". Faster outside the established clusters: ", sum(w$outside > w$inside))
    say("   Outside the established clusters: ", sprintf("%.0f", 100 * sum(outside$jobs_start) / sum(d$jobs_start)), "% of the jobs of ", first_year, " and ",
        sprintf("%.0f", 100 * sum(outside$jobs_end - outside$jobs_start) / sum(d$jobs_end - d$jobs_start)), "% of the jobs added")
  }
  groups <- unique(s$group)
  by_group <- s[percent_of_jobs >= major_share, .(growth = rate(sum(jobs_start), sum(jobs_end), last_year - first_year)), by = .(group, sector_name)]
  both <- dcast(by_group, sector_name ~ group, value.var = "growth")
  say("Major industries that grew faster in \"", groups[1], "\" than in \"", groups[2], "\": ", sum(both[[groups[1]]] > both[[groups[2]]]), " of ", nrow(both))
} else say("Not available. Run 52_sectors_in_out.R.")

# The three kinds of place: established clusters, new clusters and everywhere else
places_file  <- file.path(derived, "summary_hex", "maps_note", "sectors_in_out_areas.csv")
scatter_file <- file.path(derived, "summary_hex", "maps_note", "scatter_all_areas.csv")
if (file.exists(places_file) && file.exists(scatter_file)) {
  growth_of_areas <- fread(scatter_file)[, .(area, total)]
  p <- merge(fread(places_file), growth_of_areas[, .(area, fast = total > median(total))], by = "area")
  p <- dcast(p[, .(jobs = sum(jobs)), by = .(fast, place, year)], fast + place ~ year, value.var = "jobs"); setnames(p, c("fast", "place", "start", "end"))
  p[, `:=`(of_jobs = 100 * start / sum(start), of_added = 100 * (end - start) / sum(end - start)), by = fast]
  say("Percent of the jobs of ", first_year, " and of the jobs added, by kind of place")
  for (i in seq_len(nrow(p))) say(sprintf("   %-14s %-12s %5.1f  %5.1f", ifelse(p$fast[i], "Faster-growing", "Slower-growing"), p$place[i], p$of_jobs[i], p$of_added[i]))
}

# 6. The share of the nation's jobs held by the areas
us_jobs <- function(yr) {
  zip <- file.path(raw, "qcew", sprintf("%d_annual_by_area.zip", yr))
  if (!file.exists(zip)) return(NA)
  inside <- unzip(zip, list = TRUE)$Name
  pick <- inside[grepl("US000", inside)][1]
  unzip(zip, files = pick, exdir = tempdir())
  d <- fread(file.path(tempdir(), pick), select = c("own_code", "agglvl_code", "annual_avg_emplvl"))
  as.numeric(d[agglvl_code == 10 & own_code == 0]$annual_avg_emplvl[1])
}
say("")
say("6. THE AREAS IN THE COUNTRY, after the address check")
say("Official metro areas in config/metros.csv: ", length(unique(read_metros()$cbsa)), ". Areas: ", nrow(checked))
for (yr in c(first_year, last_year)) {
  jobs_areas <- if (yr == first_year) sum(checked$centers_start + checked$rest_start) else sum(checked$centers_end + checked$rest_end)
  say(yr, ": jobs in the areas ", format(round(jobs_areas), big.mark = ","), "; jobs in the country (QCEW) ", format(us_jobs(yr), big.mark = ","),
      "; share ", sprintf("%.1f", 100 * jobs_areas / us_jobs(yr)), "%")
}

# 7. Job growth by distance from downtown
miles_between <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  3958.8 * 2 * asin(sqrt(sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2))
}
say("")
say("7. DISTANCE FROM DOWNTOWN, after the address check. Change in jobs, ", first_year, " to ", last_year, ", in percent")
for (short in names(band_areas)) {
  cells_file <- file.path(derived, "areas", short, "centers_hex", "cells_screened.csv")
  cbd_file   <- file.path(derived, "areas", short, "centers_hex", "cbd.csv")
  if (!file.exists(cells_file) || !file.exists(cbd_file)) { say(band_areas[short], ": not found"); next }
  cells <- fread(cells_file)
  cbd <- fread(cbd_file)[period == "start"]
  where <- sf::st_coordinates(h3jsr::cell_to_point(cells$cell))
  band <- cut(miles_between(cbd$lat[1], cbd$lon[1], where[, 2], where[, 1]), band_miles, right = FALSE)
  start <- tapply(cells[[paste0("jobs_", first_year)]], band, sum)
  end   <- tapply(cells[[paste0("jobs_", last_year)]], band, sum)
  labels <- paste0(head(band_miles, -1), " to ", band_miles[-1], " miles")
  say(band_areas[short], ": ", paste0(labels, " ", sprintf("%+.1f", 100 * (end / start - 1)), collapse = "; "),
      ". Center at ", sprintf("%.3f", cbd$lat[1]), ", ", sprintf("%.3f", cbd$lon[1]))
}

# 8. Figures quoted on the website for one area
say("")
say("8. ", site_area, " ON THE WEBSITE, after the address check")
d <- checked[area == site_area]
if (nrow(d) == 1) {
  jobs_start <- d$centers_start + d$rest_start
  jobs_end   <- d$centers_end + d$rest_end
  say("Jobs: ", format(round(jobs_start), big.mark = ","), " in ", first_year, " and ", format(round(jobs_end), big.mark = ","), " in ", last_year,
      ". Added: ", format(round(jobs_end - jobs_start), big.mark = ","), ", an increase of ", sprintf("%.1f", 100 * (jobs_end / jobs_start - 1)), " percent")
} else say("Not found.")
site_cells <- file.path(derived, "areas", names(site_area), "centers_hex", "cells_screened.csv")
if (file.exists(site_cells)) {
  cells <- fread(site_cells)
  point <- sf::st_sfc(sf::st_point(as.numeric(site_hexagon[c("lon", "lat")])), crs = 4326)
  inside <- h3jsr::get_parent(cells$cell, res = site_hex_res) == h3jsr::point_to_cell(point, res = site_hex_res)
  start <- sum(cells[[paste0("jobs_", first_year)]][inside]); end <- sum(cells[[paste0("jobs_", last_year)]][inside])
  say("The hexagon at ", site_hexagon["name"], ": ", format(round(start), big.mark = ","), " jobs in ", first_year, ", ", format(round(end - start), big.mark = ","), " added by ", last_year)
}
spots_file <- file.path(derived, "summary_hex", "maps_note", "artifact_spots.csv")
if (file.exists(spots_file)) {
  spots <- fread(spots_file)
  say("Of the ", nrow(spots), " hexagons with the largest gains as published, those whose gain falls by more than half after the address check: ",
      sum(spots$artifact), " (", names_of(spots[artifact == TRUE]$name), ")")
} else say("The growth spots before and after the address check: not available. Run 59_artifact_chart.R.")

out_file <- file.path(derived, "summary_hex", "readme_numbers.txt")
writeLines(lines_out, out_file)
cat("\nWrote", out_file, "\n")
