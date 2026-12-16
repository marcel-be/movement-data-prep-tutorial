# =============================================================================
# study_area.R – restrict the data in space and time, derive the bounding box
# =============================================================================
# Functions for chapter 3: clip the fixes to a study area polygon, keep only a
# study period / season / daylight hours, and derive ONE bounding box that is
# used for all downloads of environmental data (chapters 4, 6 and 7).


#' Read the study area polygon
#'
#' Reads any vector file that `sf` understands (GeoPackage, shapefile, ...).
#' Several polygons in the file are merged into one.
#'
#' @param file Path to the file.
#' @return An `sf` object with one (multi)polygon, in the CRS of the file.
read_study_area <- function(file) {
  if (!file.exists(file)) stop("Study area file not found: ", file, call. = FALSE)
  area <- sf::st_read(file, quiet = TRUE)
  if (is.na(sf::st_crs(area))) {
    stop("The study area file has no coordinate reference system (CRS). ",
         "Define it in a GIS before using the file.", call. = FALSE)
  }
  area <- sf::st_sf(geometry = sf::st_union(sf::st_make_valid(area)))
  message("Study area: ", round(as.numeric(sf::st_area(area)) / 1e6), " km², CRS: ",
          sf::st_crs(area)$Name)
  area
}


#' Convert fixes to an sf point object
#'
#' @param data Data frame in the standard schema.
#' @return `sf` points in WGS84 (EPSG:4326), same row order as `data`.
tracks_to_sf <- function(data) {
  sf::st_as_sf(data.frame(location_long = data$location_long,
                          location_lat  = data$location_lat),
               coords = c("location_long", "location_lat"), crs = 4326)
}


#' Which fixes lie inside a polygon?
#'
#' The points are transformed to the CRS of the polygon before the test, so a
#' projected study area (e.g. EPSG:3035) is tested in that projection.
#'
#' @param data Data frame in the standard schema.
#' @param area `sf` polygon, see [read_study_area()].
#' @return Logical vector, one value per row of `data`.
in_area <- function(data, area) {
  pts <- sf::st_transform(tracks_to_sf(data), sf::st_crs(area))
  lengths(sf::st_intersects(pts, area)) > 0
}


#' Keep only fixes inside the study area
#'
#' @param data Data frame in the standard schema.
#' @param area `sf` polygon, see [read_study_area()].
#' @return Tibble with the fixes inside the area (step metrics updated,
#' because the previous fix of a track may now be a different one).
clip_to_area <- function(data, area) {
  n0 <- nrow(data)
  data <- tibble::as_tibble(data)[in_area(data, area), ]
  data <- calc_step_metrics(data)
  msg_step("Clip to study area", n0, nrow(data))
  data
}


#' Keep only fixes within a study period and/or certain months
#'
#' @param data Data frame in the standard schema.
#' @param start,end First and last day to keep, e.g. `"2018-03-01"`
#' (inclusive, UTC); `NULL` = no limit.
#' @param months Months to keep (numbers 1–12), e.g. `3:8` for March to
#' August; `NULL` = all months.
#' @return Filtered tibble (step metrics updated).
filter_period <- function(data, start = NULL, end = NULL, months = NULL) {
  n0 <- nrow(data)
  keep <- rep(TRUE, nrow(data))
  if (!is.null(start)) keep <- keep & data$timestamp >= as_utc(start)
  if (!is.null(end))   keep <- keep & data$timestamp < as_utc(end) + 86400  # whole last day
  if (!is.null(months)) {
    keep <- keep & as.integer(format(data$timestamp, "%m", tz = "UTC")) %in% months
  }
  data <- tibble::as_tibble(data)[keep, ]
  data <- calc_step_metrics(data)
  msg_step("Study period / season", n0, nrow(data))
  data
}


#' Add sunrise and sunset to every fix
#'
#' Sunrise and sunset are computed with `suncalc` for the position and the
#' local solar date of each fix. The local date is derived from the longitude
#' (15° = 1 hour), so no time zone has to be known – this works worldwide.
#' To save time, positions are rounded to 0.1° (the error is < 1 minute).
#'
#' @param data Data frame in the standard schema.
#' @return The tibble with two new POSIXct columns (UTC): `sunrise`,
#' `sunset`. In polar day or night they are `NA`.
add_sun_times <- function(data) {
  local_date <- as.Date(data$timestamp + data$location_long / 15 * 3600, tz = "UTC")
  key <- tibble::tibble(date = local_date,
                        lat  = round(data$location_lat, 1),
                        lon  = round(data$location_long, 1))
  sun <- suncalc::getSunlightTimes(data = as.data.frame(dplyr::distinct(key)),
                                   keep = c("sunrise", "sunset"), tz = "UTC") |>
    dplyr::select(date, lat, lon, sunrise, sunset)
  key <- dplyr::left_join(key, sun, by = c("date", "lat", "lon"))
  tibble::as_tibble(data) |>
    dplyr::mutate(sunrise = key$sunrise, sunset = key$sunset)
}


#' Keep only fixes recorded in daylight
#'
#' @param data Data frame in the standard schema.
#' @param buffer_min Minutes added before sunrise and after sunset
#' (e.g. 30 to include twilight; 0 = sunrise to sunset).
#' @return Filtered tibble with columns `sunrise` and `sunset`
#' (step metrics updated).
filter_daylight <- function(data, buffer_min = 0) {
  n0 <- nrow(data)
  if (!all(c("sunrise", "sunset") %in% names(data))) data <- add_sun_times(data)
  b <- buffer_min * 60
  keep <- !is.na(data$sunrise) &
    data$timestamp >= data$sunrise - b & data$timestamp <= data$sunset + b
  data <- tibble::as_tibble(data)[keep, ]
  data <- calc_step_metrics(data)
  msg_step("Daylight only", n0, nrow(data))
  data
}


#' Derive ONE bounding box for all downloads
#'
#' The bounding box is the rectangle (in longitude / latitude, WGS84) that
#' contains the study area – or, if no study area is given, all fixes – plus a
#' buffer. All later downloads (ERA5 weather, land cover, terrain model) use
#' this box, so they always cover every fix.
#'
#' @param data Data frame in the standard schema (used if `area` is `NULL`).
#' @param area Optional `sf` polygon of the study area.
#' @param buffer_km Buffer around the area / the fixes in km.
#' @return An `sf` bbox (class `bbox`) in EPSG:4326 with `xmin`, `ymin`,
#' `xmax`, `ymax`. Its size is printed.
get_bbox <- function(data, area = NULL, buffer_km = 30) {
  bb <- if (!is.null(area)) {
    sf::st_bbox(sf::st_transform(area, 4326))
  } else {
    sf::st_bbox(c(xmin = min(data$location_long), ymin = min(data$location_lat),
                  xmax = max(data$location_long), ymax = max(data$location_lat)),
                crs = sf::st_crs(4326))
  }
  # km -> degrees: 1° latitude ~ 111.32 km; 1° longitude gets shorter towards
  # the poles, so use the latitude closest to a pole (largest buffer in degrees)
  dlat <- buffer_km / 111.32
  max_abs_lat <- min(89, max(abs(bb[c("ymin", "ymax")])) + dlat)
  dlon <- buffer_km / (111.32 * cos(max_abs_lat * pi / 180))
  bb[c("xmin", "ymin", "xmax", "ymax")] <- c(
    max(-180, bb[["xmin"]] - dlon), max(-90, bb[["ymin"]] - dlat),
    min(180,  bb[["xmax"]] + dlon), min(90,  bb[["ymax"]] + dlat))
  size <- bbox_size_km(bb)
  message(sprintf("Bounding box: lon %.2f to %.2f, lat %.2f to %.2f (about %s x %s km, %s km²)",
                  bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]],
                  format(round(size[["width_km"]]), big.mark = ","),
                  format(round(size[["height_km"]]), big.mark = ","),
                  format(round(size[["area_km2"]]), big.mark = ",")))
  bb
}


#' Approximate size of a WGS84 bounding box
#'
#' @param bb An `sf` bbox in EPSG:4326.
#' @return Named numeric: `width_km` (at the middle latitude), `height_km`,
#' `area_km2`.
bbox_size_km <- function(bb) {
  mid_lat <- mean(c(bb[["ymin"]], bb[["ymax"]]))
  w <- (bb[["xmax"]] - bb[["xmin"]]) * 111.32 * cos(mid_lat * pi / 180)
  h <- (bb[["ymax"]] - bb[["ymin"]]) * 111.32
  c(width_km = w, height_km = h, area_km2 = w * h)
}


#' Save the bounding box so that later chapters can read it
#'
#' @param bb An `sf` bbox (see [get_bbox()]).
#' @param file Path of the GeoPackage to write (overwritten if it exists).
#' @return The file path (invisibly).
save_bbox <- function(bb, file) {
  poly <- sf::st_sf(name = "download_bbox", geometry = sf::st_as_sfc(bb))
  sf::st_write(poly, file, delete_dsn = TRUE, quiet = TRUE)
  message("Bounding box saved to ", file)
  invisible(file)
}


#' Read the bounding box saved in chapter 3
#'
#' @param file Path of the GeoPackage written by [save_bbox()].
#' @return An `sf` bbox in EPSG:4326.
read_bbox <- function(file) {
  if (!file.exists(file)) {
    stop("Bounding box not found: ", file, "\nRun chapter 3 first.", call. = FALSE)
  }
  sf::st_bbox(sf::st_read(file, quiet = TRUE))
}
