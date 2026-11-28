# 57_naip_pair.R
# Two aerial photographs of one hexagon of the Dallas map, one near the start and one near the end of the period,
# side by side. The photographs are from the National Agriculture Imagery Program (NAIP) of the USDA, read from the
# Microsoft Planetary Computer. The script needs the internet.
# Run from the project folder:  source("57_naip_pair.R")
#
# Outputs, in data/derived/summary_hex/maps_note:
#   naip_pair_<place>.png   the two photographs with a title and a credit line
#   naip_pair_<place>.svg   the two photographs with the outline and the two years only, for a web page.
#                           The photographs inside it are stored as JPEG, which keeps the file small.
#   naip_<place>_<year>.png and .jpg, one for each of the two years

source("common.R")
need_packages(c("sf", "terra", "h3jsr", "rstac", "base64enc"))
library(sf)

place      <- "legacy_west"         # used in the names of the output files
place_name <- "Legacy West, Plano"  # written above the photographs
center     <- c(lon = -96.834, lat = 33.081)   # a point inside the hexagon
hex_res    <- 7                     # H3 resolution of the hexagon, as in 45_map_dallas.R
year_start <- 2014                  # the photograph of this year is used, or of the nearest later year that exists
year_end   <- 2024                  # the photograph of this year is used, or of the nearest earlier year that exists
margin     <- 0.15                  # land shown around the hexagon, as a share of its width
max_pixels <- 2400                  # width of each photograph in pixels. The photographs are thinned to this size.
outline_color <- "#ffd400"
credit_lines <- c("Source: Geospatial Diagnostics. Data: National Agriculture Imagery Program (NAIP), U.S. Department of Agriculture.",
                  "The outline is the hexagon of the jobs map, 2.2 square miles.")
firm_name <- "Geospatial Diagnostics LLC"   # written inside the later photograph, in the lower right corner
jpeg_quality <- 82                  # quality of the photographs inside the .svg file, from 1 to 100
svg_width <- 1200                   # width of each photograph inside the .svg file, in pixels. A photograph with more pixels is thinned to about this.
out_folder <- file.path(derived, "summary_hex", "maps_note")
catalog <- "https://planetarycomputer.microsoft.com/api/stac/v1"
store <- file.path(raw, "naip")       # the pictures cut from the photographs are kept here

# The hexagon and the area shown
hexagon <- h3jsr::point_to_cell(st_sfc(st_point(center), crs = 4326), res = hex_res)
outline <- st_geometry(h3jsr::cell_to_polygon(hexagon, simple = FALSE))
box <- st_bbox(outline)
pad <- margin * (box["xmax"] - box["xmin"])
view <- c(box["xmin"] - pad, box["ymin"] - pad, box["xmax"] + pad, box["ymax"] + pad)
names(view) <- c("xmin", "ymin", "xmax", "ymax")
view_shape <- st_as_sfc(st_bbox(view, crs = 4326))

# The photographs that cover the area, in every year on offer
found <- rstac::stac(catalog) |>
  rstac::stac_search(collections = "naip", bbox = as.numeric(view), limit = 200) |>
  rstac::post_request() |>
  rstac::items_sign(sign_fn = rstac::sign_planetary_computer())
if (length(found$features) == 0) stop("No photograph covers this place.")
photo_year <- as.integer(sapply(found$features, function(f) substr(f$properties$datetime, 1, 4)))
photo_url  <- sapply(found$features, function(f) f$assets$image$href)
years_on_offer <- sort(unique(photo_year))
cat("Years with photographs of this place:", paste(years_on_offer, collapse = ", "), "\n")
first <- min(years_on_offer[years_on_offer >= year_start])
last  <- max(years_on_offer[years_on_offer <= year_end])
if (!is.finite(first) || !is.finite(last) || first >= last) stop("No two years fit year_start and year_end.")
cat("Photographs used:", first, "and", last, "\n")

# One picture of the area for one year, joined from the sheets that cover it. Bands 1 to 3 are red, green and blue.
# The picture is kept in data/raw/naip, so a later run does not read the photographs from the service again.
picture <- function(yr) {
  kept <- file.path(store, paste0(place, "_", yr, ".tif"))
  if (file.exists(kept)) return(terra::rast(kept))
  parts <- list()
  for (u in photo_url[photo_year == yr]) {
    sheet <- terra::rast(paste0("/vsicurl/", u))
    area <- terra::project(terra::vect(view_shape), terra::crs(sheet))
    part <- tryCatch(terra::crop(sheet[[1:3]], area), error = function(e) NULL)
    if (is.null(part)) next
    if (length(parts) > 0 && terra::crs(part) != terra::crs(parts[[1]])) part <- terra::project(part, terra::crs(parts[[1]]))
    parts[[length(parts) + 1]] <- part
  }
  if (length(parts) == 0) stop("The photographs of ", yr, " could not be read.")
  whole <- if (length(parts) == 1) parts[[1]] else do.call(terra::merge, unname(parts))
  thin <- ceiling(ncol(whole) / max_pixels)
  if (thin > 1) whole <- terra::aggregate(whole, thin)
  terra::writeRaster(whole, kept, datatype = "INT1U", overwrite = TRUE)
  terra::rast(kept)
}
draw <- function(p, yr, with_name = FALSE) {
  terra::plotRGB(p, r = 1, g = 2, b = 3, mar = c(0.5, 0.5, 6, 0.5), main = as.character(yr), cex.main = 5.5)
  terra::lines(terra::project(terra::vect(outline), terra::crs(p)), col = outline_color, lwd = 4)
  if (with_name) {
    e <- as.vector(terra::ext(p)); wide <- e[2] - e[1]; high <- e[4] - e[3]
    rect(e[2] - 0.56 * wide, e[3] + 0.02 * high, e[2] - 0.02 * wide, e[3] + 0.10 * high, col = adjustcolor("white", 0.88), border = NA)
    text(e[2] - 0.04 * wide, e[3] + 0.06 * high, firm_name, adj = c(1, 0.5), font = 2, cex = 3.6, col = "#101816")
  }
}
dir.create(out_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(store, recursive = TRUE, showWarnings = FALSE)
cat("Reading the photographs. This can take a few minutes.\n")
pictures <- list(picture(first), picture(last))
for (i in 1:2) {
  yr <- c(first, last)[i]
  png(file.path(out_folder, paste0("naip_", place, "_", yr, ".png")), width = 1600, height = 1750, res = 150)
  draw(pictures[[i]], yr, with_name = TRUE)
  dev.off()
}
png(file.path(out_folder, paste0("naip_pair_", place, ".png")), width = 3200, height = 2250, res = 150)
par(mfrow = c(1, 2), oma = c(9, 0, 6, 0))
draw(pictures[[1]], first)
draw(pictures[[2]], last, with_name = TRUE)
mtext(place_name, side = 3, outer = TRUE, cex = 4.6, font = 2, line = 1.2, adj = 0.01)
mtext(credit_lines[1], side = 1, outer = TRUE, cex = 2.6, line = 3, adj = 0.01)
mtext(credit_lines[2], side = 1, outer = TRUE, cex = 2.6, line = 6.4, adj = 0.01)
dev.off()

# The .svg file. Each photograph is written as a JPEG and placed inside the file. The outline is drawn as a line and
# the years and the credit line as text, so they stay sharp at any size. The title belongs on the web page itself.
label_band <- 110
gap <- 30
panel <- function(p, yr, x_offset) {
  thin <- ceiling(ncol(p) / svg_width)
  small <- if (thin > 1) terra::aggregate(p, thin) else p
  jpg <- file.path(out_folder, paste0("naip_", place, "_", yr, ".jpg"))
  terra::writeRaster(small, jpg, filetype = "JPEG", gdal = paste0("QUALITY=", jpeg_quality), datatype = "INT1U", overwrite = TRUE)
  # The two years are photographed at different resolutions, so each is drawn at the same width on the page
  w <- svg_width; h <- round(svg_width * nrow(small) / ncol(small))
  e <- terra::ext(small)
  xy <- terra::crds(terra::project(terra::vect(outline), terra::crs(small)))
  px <- x_offset + (xy[, 1] - e[1]) / (e[2] - e[1]) * w
  py <- label_band + (e[4] - xy[, 2]) / (e[4] - e[3]) * h
  list(w = w, h = h, text = c(
    sprintf('<text x="%.0f" y="%.0f" font-family="Inter, Arial, sans-serif" font-size="72" font-weight="700" fill="#101816">%d</text>', x_offset, label_band - 30, yr),
    sprintf('<image x="%.0f" y="%d" width="%d" height="%d" href="data:image/jpeg;base64,%s"/>', x_offset, label_band, w, h, base64enc::base64encode(jpg)),
    sprintf('<polygon points="%s" fill="none" stroke="%s" stroke-width="4"/>', paste(sprintf("%.1f,%.1f", px, py), collapse = " "), outline_color)))
}
left  <- panel(pictures[[1]], first, 0)
right <- panel(pictures[[2]], last, left$w + gap)
svg_file <- file.path(out_folder, paste0("naip_pair_", place, ".svg"))
credit_band <- 130
photo_bottom <- label_band + max(left$h, right$h)
total_width <- left$w + gap + right$w
credit_text <- c(sprintf('<text x="0" y="%d" font-family="Inter, Arial, sans-serif" font-size="36" fill="#2e3131">%s</text>', photo_bottom + c(52, 102), credit_lines),
                 sprintf('<rect x="%d" y="%d" width="600" height="76" fill="#ffffff" fill-opacity="0.88"/>', total_width - 624, photo_bottom - 100),
                 sprintf('<text x="%d" y="%d" text-anchor="end" font-family="Inter, Arial, sans-serif" font-size="42" font-weight="700" fill="#101816">%s</text>',
                         total_width - 46, photo_bottom - 48, firm_name))
writeLines(c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d">', left$w + gap + right$w, photo_bottom + credit_band),
             sprintf('<title>Aerial photographs of %s in %d and %d</title>', place_name, first, last),
             left$text, right$text, credit_text, "</svg>"), svg_file)
cat("Wrote", file.path(out_folder, paste0("naip_pair_", place, ".png")), "and", svg_file, "(", round(file.size(svg_file) / 1e6, 1), "MB )\n")
