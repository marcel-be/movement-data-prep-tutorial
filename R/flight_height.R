# =============================================================================
# flight_height.R – GPS and barometric height, calibration, height above ground
# =============================================================================
# Functions for chapter 6:
# - transmitter table (tags.csv)
# - geoid conversion of GPS heights (ellipsoid / EGM96 / EGM2008) with PROJ
# - barometric height corrected with ERA5 weather (Eq. 1–6 of the manuscript)
# - calibration of the barometric sensor: A = stationary test run,
# B = median difference to GPS height in flight
# - ground elevation from a terrain model and flight height above ground
# - overview of extreme values


# ---- Transmitter table --------------------------------------------------------

#' Read the transmitter table (tags.csv)
#'
#' One row per transmitter with the columns `tag_local_identifier`,
#' `height_reference` ("msl" or "ellipsoid"), optional `msl_geoid`
#' (e.g. "EGM96") and optional `device_error` (m, if known from elsewhere).
#'
#' @param file Path to the csv file.
#' @return Tibble (all columns except `device_error` as character).
read_tags <- function(file) {
  tags <- tibble::as_tibble(utils::read.csv(file, colClasses = "character",
                                            na.strings = c("", "NA")))
  if (!"device_error" %in% names(tags)) tags$device_error <- NA_character_
  if (!"msl_geoid" %in% names(tags)) tags$msl_geoid <- NA_character_
  tags <- dplyr::mutate(tags,
    device_error = as.numeric(device_error),
    height_reference = tolower(height_reference))
  bad <- tags$tag_local_identifier[!tags$height_reference %in% c("msl", "ellipsoid")]
  if (length(bad) > 0) stop("height_reference must be 'msl' or 'ellipsoid' (tags: ",
                            paste(bad, collapse = ", "), ").")
  tags
}


# ---- Geoid conversion -----------------------------------------------------------

# EPSG codes of the vertical reference systems (geoid models) supported here
geoid_epsg <- c(EGM96 = "5773", EGM2008 = "3855")


#' Geoid undulation N: height of the geoid above the WGS84 ellipsoid
#'
#' Computed with PROJ (via `sf`). PROJ downloads the small part of the geoid
#' grid it needs from the internet (cdn.proj.org) the first time and keeps it
#' in a cache, so no geoid file has to be shipped. To keep it fast,
#' coordinates are rounded to 0.01° (~1 km; the geoid changes by only a few
#' centimetres over this distance).
#'
#' @param lon,lat Coordinates (WGS84, degrees).
#' @param geoid "EGM96" or "EGM2008".
#' @return N in m (one value per coordinate). Height above the geoid
#' H = ellipsoidal height h − N.
geoid_undulation <- function(lon, lat, geoid = "EGM2008") {
  if (!geoid %in% names(geoid_epsg)) stop("Unknown geoid '", geoid, "'. Supported: ",
                                          paste(names(geoid_epsg), collapse = ", "))
  key <- tibble::tibble(lon = round(lon, 2), lat = round(lat, 2))
  pts <- dplyr::distinct(dplyr::filter(key, !is.na(lon), !is.na(lat)))
  sf::sf_proj_network(TRUE)
  out <- sf::sf_project("EPSG:4979", paste0("EPSG:4326+", geoid_epsg[[geoid]]),
                        cbind(pts$lon, pts$lat, 0))
  pts$N <- -out[, 3]
  if (nrow(pts) > 0 && all(abs(pts$N) < 1e-6)) {
    stop("PROJ returned no geoid correction for ", geoid, ". Probably the geoid grid ",
         "could not be downloaded (no internet?). See chapter 6, 'Geoid models'.")
  }
  dplyr::left_join(key, pts, by = c("lon", "lat"))$N
}


#' Convert the GPS height of every fix to one common height reference
#'
#' Uses the transmitter table to decide per tag how the GPS height is given:
#' * `height_reference = "ellipsoid"`: H = `height_above_ellipsoid` − N(target)
#' * `"msl"` with known `msl_geoid` (e.g. EGM96): back to the ellipsoid with
#' that geoid, then to the target geoid: H = `height_above_msl` + N(source) − N(target)
#' * `"msl"` with the target geoid: unchanged
#' * `"msl"` with unknown geoid: unchanged (message)
#' `height_reference` describes the VALUES, whatever the column is called: if
#' a tag delivers only `height_above_ellipsoid` but its values are in fact
#' heights above sea level (or the other way round), the reference in
#' `tags.csv` wins and the values of the filled column are used (message).
#' Tags missing in the table are treated as "ellipsoid" if they deliver
#' `height_above_ellipsoid`, otherwise as "msl" with unknown geoid.
#'
#' @param data Data frame in the standard schema.
#' @param tags Transmitter table from [read_tags()].
#' @param target_geoid Vertical reference of the terrain model (e.g. "EGM2008").
#' @return The data (tibble) with the new column `height_gps` (m above the
#' target geoid).
add_gps_height <- function(data, tags, target_geoid = "EGM2008") {
  col_or_na <- function(x) if (x %in% names(data)) as.numeric(data[[x]]) else rep(NA_real_, nrow(data))
  h_ell <- col_or_na("height_above_ellipsoid")
  h_msl <- col_or_na("height_above_msl")

  # reference per tag
  tag_ids <- unique(data$tag_local_identifier)
  info <- tibble::tibble(tag_local_identifier = tag_ids) |>
    dplyr::left_join(dplyr::select(tags, tag_local_identifier, height_reference, msl_geoid),
                     by = "tag_local_identifier")
  missing_tags <- info$tag_local_identifier[is.na(info$height_reference)]
  if (length(missing_tags) > 0) {
    has_ell <- tibble::tibble(tag_local_identifier = data$tag_local_identifier,
                              ell = !is.na(h_ell)) |>
      dplyr::summarise(has_ell = any(ell), .by = tag_local_identifier)
    info <- info |>
      dplyr::left_join(has_ell, by = "tag_local_identifier") |>
      dplyr::mutate(height_reference = dplyr::coalesce(
        height_reference, ifelse(has_ell, "ellipsoid", "msl")))
    message("Tags not in the transmitter table (reference guessed from the data): ",
            paste(missing_tags, collapse = ", "))
  }
  i <- match(data$tag_local_identifier, info$tag_local_identifier)
  ref <- info$height_reference[i]
  src <- toupper(info$msl_geoid[i])

  # values per fix: the column named after the reference in tags.csv, or the
  # other column if only that one is filled (wrongly labelled column)
  val_ell <- dplyr::coalesce(h_ell, h_msl)
  val_msl <- dplyr::coalesce(h_msl, h_ell)
  swapped <- (ref == "ellipsoid" & is.na(h_ell) & !is.na(h_msl)) |
    (ref == "msl" & is.na(h_msl) & !is.na(h_ell))
  if (any(swapped, na.rm = TRUE)) {
    message("Tags ", paste(unique(data$tag_local_identifier[swapped %in% TRUE]), collapse = ", "),
            ": values taken from the other height column, interpreted as given in tags.csv (height_reference).")
  }

  N_target <- geoid_undulation(data$location_long, data$location_lat, target_geoid)
  h <- rep(NA_real_, nrow(data))

  is_ell <- ref == "ellipsoid"
  h[is_ell] <- val_ell[is_ell] - N_target[is_ell]

  is_same <- ref == "msl" & !is.na(src) & src == toupper(target_geoid)
  h[is_same] <- val_msl[is_same]

  is_unknown <- ref == "msl" & is.na(src)
  h[is_unknown] <- val_msl[is_unknown]
  if (any(is_unknown)) {
    message("Geoid unknown for tags ", paste(unique(data$tag_local_identifier[is_unknown]), collapse = ", "),
            ": their GPS height above sea level is used unchanged.")
  }

  for (g in setdiff(unique(src[ref == "msl" & !is.na(src)]), toupper(target_geoid))) {
    k <- ref == "msl" & !is.na(src) & src == g
    N_src <- geoid_undulation(data$location_long[k], data$location_lat[k], g)
    shift <- N_src - N_target[k]
    h[k] <- val_msl[k] + shift
    message("GPS height of ", sum(k), " fixes converted from ", g, " to ", target_geoid,
            ": shift ", round(min(shift, na.rm = TRUE), 2), " to ", round(max(shift, na.rm = TRUE), 2),
            " m (median ", round(stats::median(shift, na.rm = TRUE), 2), " m).")
  }
  if (any(is_ell)) {
    message("GPS height of ", sum(is_ell), " fixes converted from the ellipsoid to ", target_geoid,
            " (geoid height N: median ", round(stats::median(N_target[is_ell], na.rm = TRUE), 1), " m).")
  }
  dplyr::mutate(tibble::as_tibble(data), height_gps = h)
}


# ---- Barometric height ---------------------------------------------------------

# Physical constants of the barometric formula (as in the manuscript)
baro_constants <- list(
  g = 9.80665,    # gravitational acceleration (m/s²)
  M = 0.0289644,  # molar mass of dry air (kg/mol)
  R = 8.31432     # universal gas constant (J/(mol K))
)


#' Air pressure from a height above sea level (barometric formula, Eq. 1)
#'
#' Reverses the calculation of the tag: which pressure did the sensor measure
#' when it reported height `h` under the assumption of the standard atmosphere?
#'
#' @param h Height in m above sea level as reported by the tag.
#' @param P0 Sea-level pressure (hPa), `T0` sea-level temperature (K),
#' `L` lapse rate (K/m) – the values the tag uses (standard atmosphere).
#' @return Pressure in hPa.
baro_pressure_from_height <- function(h, P0 = 1013.25, T0 = 288.15, L = -0.0065) {
  k <- baro_constants
  P0 * (1 + L * h / T0)^(-k$g * k$M / (k$R * L))
}


#' Height above sea level from air pressure (barometric formula)
#'
#' @param P Pressure measured by the tag (hPa).
#' @param P0 Actual sea-level pressure (hPa), e.g. ERA5.
#' @param T0 Actual sea-level temperature (K).
#' @param L Actual lapse rate (K/m). Where L is (almost) 0, the formula of an
#' atmosphere with constant temperature is used.
#' @return Height in m above sea level.
baro_height_from_pressure <- function(P, P0, T0, L) {
  k <- baro_constants
  h <- (T0 / L) * ((P / P0)^(-k$R * L / (k$g * k$M)) - 1)
  flat <- !is.na(L) & abs(L) < 1e-6
  h[flat] <- (-k$R * T0[flat] / (k$g * k$M)) * log(P[flat] / P0[flat])
  h
}


#' Set constant barometer values to NA
#'
#' Some tags without a working barometer fill the barometer columns with the
#' same value for every fix (e.g. 0 m). Such a value is not a measurement but a
#' placeholder for "no value". Used as a height, it would give wrong flight
#' heights (e.g. 0 m above sea level = far below ground). The function checks
#' each tag: if a barometer column contains only ONE distinct value (over at
#' least `min_fixes` fixes), the column is set to NA for this tag. The tag
#' then uses GPS height only (case 3 of [correct_barometric_height()]).
#'
#' @param data Data frame in the standard schema.
#' @param columns Barometer columns to check (those not in the data are skipped).
#' @param min_fixes Minimum number of values per tag for the check.
#' @return The data (tibble) with constant barometer values set to NA.
remove_constant_baro <- function(data,
                                 columns = c("bar_barometric_height", "bar_barometric_pressure"),
                                 min_fixes = 100) {
  data <- tibble::as_tibble(data)
  for (col in intersect(columns, names(data))) {
    per_tag <- data |>
      dplyr::filter(!is.na(.data[[col]])) |>
      dplyr::summarise(n = dplyr::n(),
                       n_distinct_values = dplyr::n_distinct(.data[[col]]),
                       value = dplyr::first(.data[[col]]),
                       .by = tag_local_identifier)
    constant <- per_tag |>
      dplyr::filter(n >= min_fixes, n_distinct_values == 1)
    if (nrow(constant) == 0) {
      message(col, ": no tag with a constant value.")
      next
    }
    data[[col]][data$tag_local_identifier %in% constant$tag_local_identifier] <- NA
    message(col, ": the same value for every fix in tag(s) ",
            paste0(constant$tag_local_identifier, " (", constant$value, ")", collapse = ", "),
            " -> set to NA (no barometer data).")
  }
  data
}


#' Correct the barometric height with the actual weather
#'
#' For every fix, the pressure measured by the tag is determined (case 2:
#' `bar_barometric_pressure` delivered → used directly; case 1: only
#' `bar_barometric_height` delivered → pressure back-calculated with the
#' standard atmosphere; case 3: no barometer → `NA`). Then the height is
#' recomputed with ERA5 sea-level pressure (`era5_msl`), sea-level
#' temperature (`temp_sealevel`) and lapse rate (`lapse_rate`, chapter 5).
#'
#' @param data Data frame with the ERA5 and chapter-5 columns.
#' @param standard Named vector `c(P0, T0, L)`: standard atmosphere used by
#' the tags to convert pressure into height.
#' @return The data (tibble) with the new columns `baro_pressure_hpa`,
#' `baro_source` ("pressure", "height" or NA) and `height_baro_corrected`
#' (m above sea level).
correct_barometric_height <- function(data, standard = c(P0 = 1013.25, T0 = 288.15, L = -0.0065)) {
  n <- nrow(data)
  p <- rep(NA_real_, n)
  src <- rep(NA_character_, n)
  if ("bar_barometric_pressure" %in% names(data)) {
    k <- !is.na(data$bar_barometric_pressure)
    p[k] <- as.numeric(data$bar_barometric_pressure[k])
    src[k] <- "pressure"
  }
  if ("bar_barometric_height" %in% names(data)) {
    k <- is.na(p) & !is.na(data$bar_barometric_height)
    p[k] <- baro_pressure_from_height(as.numeric(data$bar_barometric_height[k]),
                                      standard[["P0"]], standard[["T0"]], standard[["L"]])
    src[k] <- "height"
  }
  data <- tibble::as_tibble(data) |>
    dplyr::mutate(
      baro_pressure_hpa = p,
      baro_source = src,
      height_baro_corrected = baro_height_from_pressure(baro_pressure_hpa, era5_msl / 100,
                                                        temp_sealevel, lapse_rate)
    )
  message("Barometric height corrected with ERA5: ",
          sum(src == "pressure", na.rm = TRUE), " fixes from measured pressure, ",
          sum(src == "height", na.rm = TRUE), " from reported height, ",
          sum(is.na(src)), " without barometer.")
  data
}


# ---- Bursts ----------------------------------------------------------------------

#' Mark high-frequency bursts
#'
#' A burst is a sequence of fixes that follow each other within
#' `max_lag_s` seconds (per individual and tag).
#'
#' @param data Data frame with `individual_local_identifier`,
#' `tag_local_identifier`, `timestamp`.
#' @param max_lag_s Maximum time between two fixes of the same burst (s).
#' @return The data (tibble) (sorted by individual and time) with the new
#' columns `burst_id` (NA for fixes outside bursts), `burst_n` (number of
#' fixes in the burst) and `burst_time_s` (seconds since the start of the burst).
mark_bursts <- function(data, max_lag_s = 10) {
  data <- tibble::as_tibble(data) |>
    dplyr::arrange(individual_local_identifier, timestamp) |>
    dplyr::mutate(
      .lag = as.numeric(timestamp - dplyr::lag(timestamp), units = "secs"),
      .seq = cumsum(is.na(.lag) | .lag > max_lag_s),
      .by = c(individual_local_identifier, tag_local_identifier)
    ) |>
    dplyr::mutate(
      burst_n = dplyr::n(),
      burst_time_s = as.numeric(timestamp - min(timestamp), units = "secs"),
      .by = c(individual_local_identifier, tag_local_identifier, .seq)
    ) |>
    dplyr::mutate(
      burst_id = ifelse(burst_n > 1, paste(individual_local_identifier, .seq, sep = "_"), NA_character_),
      burst_time_s = ifelse(burst_n == 1, NA_real_, burst_time_s)
    ) |>
    dplyr::select(-.lag, -.seq)
  message(dplyr::n_distinct(data$burst_id, na.rm = TRUE), " bursts with ",
          sum(!is.na(data$burst_id)), " fixes (",
          round(100 * mean(!is.na(data$burst_id)), 1), " % of all fixes).")
  data
}


# ---- Calibration -----------------------------------------------------------------

#' Read a stationary test run
#'
#' The test file uses the standard column names of the tracking data:
#' `timestamp`, `tag_local_identifier`, `location_long`, `location_lat`,
#' a GPS height (`height_above_msl` or `height_above_ellipsoid`), a
#' barometer column (`bar_barometric_height` or `bar_barometric_pressure`)
#' and the ERA5 columns of chapter 4 (`era5_msl`, `era5_t2m`, `era5_t_900`,
#' `era5_z_surface`, `era5_z_900`).
#'
#' @param file csv file of the test run (already annotated with ERA5).
#' @return Tibble.
read_calibration_test <- function(file) {
  test <- tibble::as_tibble(data.table::fread(file, data.table = FALSE))
  required <- c(
    "timestamp",
    "tag_local_identifier",
    "location_long",
    "location_lat",
    "era5_msl",
    "era5_t2m",
    "era5_t_900",
    "era5_z_surface",
    "era5_z_900"
  )
  missing <- setdiff(required, names(test))
  if (!any(c("height_above_msl", "height_above_ellipsoid") %in% names(test))) missing <- c(missing, "GPS height")
  if (!any(c("bar_barometric_height", "bar_barometric_pressure") %in% names(test))) missing <- c(missing, "barometer")
  if (length(missing) > 0) stop("Columns missing in the test file: ", paste(missing, collapse = ", "),
                                ". Use the same column names as in the tracking data.")
  test <- dplyr::mutate(test,
    tag_local_identifier = as.character(tag_local_identifier),
    timestamp = as_utc(timestamp))
  message("Test run: ", nrow(test), " fixes of ", dplyr::n_distinct(test$tag_local_identifier), " tags.")
  test
}


#' Calibration way A: device error from a stationary test run
#'
#' The device error is the median difference between the reference height
#' of the test site and the corrected barometric height of each tag. The
#' reference height is taken from the column `reference_height` if present
#' (known height of the site, m above the target geoid), otherwise it is the
#' median GPS height of all tags tested together (column `test_session`; if
#' missing, every tag is its own session).
#'
#' @param test Data frame with `tag_local_identifier`, `height_gps`,
#' `height_baro_corrected` and optionally `test_session`, `reference_height`.
#' @return Tibble with one row per tag: `tag_local_identifier`,
#' `device_error_A` (m; add it to the corrected barometric height),
#' `n_test` and `reference_height`.
calibrate_test_run <- function(test) {
  if (!"test_session" %in% names(test)) test$test_session <- test$tag_local_identifier
  if (!"reference_height" %in% names(test)) {
    test <- dplyr::mutate(test, reference_height = stats::median(height_gps, na.rm = TRUE),
                          .by = test_session)
    message("Reference height = median GPS height of each test session.")
  }
  dplyr::summarise(test,
    device_error_A = stats::median(reference_height - height_baro_corrected, na.rm = TRUE),
    n_test = sum(!is.na(height_baro_corrected)),
    reference_height = stats::median(reference_height),
    .by = tag_local_identifier)
}


#' Calibration way B: device error from the difference to GPS height in flight
#'
#' Device error = median(GPS height − corrected barometric height) per tag,
#' using only fixes in flight (ground speed above `min_speed_ms`). If a tag
#' has at least `min_fixes` such fixes inside bursts (after skipping the
#' first `burst_skip_s` seconds of each burst, when GPS height is still
#' settling), only these are used; otherwise all flight fixes of the tag.
#'
#' @param data Data frame with `height_gps`, `height_baro_corrected`,
#' `ground_speed` and the burst columns of [mark_bursts()].
#' @param min_speed_ms Ground speed (m/s) above which a fix counts as flight.
#' @param burst_skip_s Seconds skipped at the start of each burst.
#' @param min_fixes Minimum number of burst fixes for using bursts only.
#' @return Tibble with one row per tag: `tag_local_identifier`,
#' `device_error_B` (m), `n_B` (fixes used) and `fixes_B` (which fixes).
calibrate_from_gps <- function(data, min_speed_ms = 2, burst_skip_s = 30, min_fixes = 100) {
  out <- data |>
    dplyr::filter(!is.na(height_gps), !is.na(height_baro_corrected), ground_speed > min_speed_ms) |>
    dplyr::transmute(
      tag_local_identifier,
      diff = height_gps - height_baro_corrected,
      in_burst = !is.na(burst_id) & !is.na(burst_time_s) & burst_time_s >= burst_skip_s
    ) |>
    dplyr::summarise(
      use_burst = sum(in_burst) >= min_fixes,
      device_error_B = stats::median(if (use_burst) diff[in_burst] else diff),
      n_B = if (use_burst) sum(in_burst) else dplyr::n(),
      fixes_B = if (use_burst) "flight, bursts" else "flight, all fixes",
      .by = tag_local_identifier
    ) |>
    dplyr::select(-use_burst)
  if (any(out$fixes_B == "flight, all fixes")) {
    message("Fewer than ", min_fixes, " burst fixes in flight for tags ",
            paste(out$tag_local_identifier[out$fixes_B == "flight, all fixes"], collapse = ", "),
            ": all flight fixes are used for them.")
  }
  out
}


#' Combine the calibrations and choose one device error per tag
#'
#' @param tags Transmitter table (a `device_error` entered there counts as
#' way A and overrides a value from the test run).
#' @param calib_A Result of [calibrate_test_run()] or `NULL` (no test run).
#' @param calib_B Result of [calibrate_from_gps()].
#' @param method "auto" (A where available, otherwise B), "A" or "B".
#' @return Tibble with one row per tag: `device_error_A`,
#' `device_error_B`, `device_error` (the one used) and `calibration`.
choose_device_error <- function(tags, calib_A = NULL, calib_B, method = "auto") {
  method <- match.arg(method, c("auto", "A", "B"))
  if (is.null(calib_A)) calib_A <- tibble::tibble(tag_local_identifier = character(0),
                                                   device_error_A = numeric(0))
  out <- dplyr::full_join(calib_B, dplyr::select(calib_A, tag_local_identifier, device_error_A),
                          by = "tag_local_identifier") |>
    dplyr::arrange(tag_local_identifier)
  manual <- tags |>
    dplyr::filter(!is.na(device_error)) |>
    dplyr::select(tag_local_identifier, manual = device_error)
  if (nrow(manual) > 0) {
    out <- out |>
      dplyr::left_join(manual, by = "tag_local_identifier") |>
      dplyr::mutate(device_error_A = dplyr::coalesce(manual, device_error_A)) |>
      dplyr::select(-manual)
    message("Device error taken from the transmitter table for tags ",
            paste(manual$tag_local_identifier, collapse = ", "), ".")
  }
  if (method == "B") {
    out <- dplyr::mutate(out, device_error = device_error_B, calibration = "B")
  } else {
    out <- dplyr::mutate(out,
      device_error = dplyr::if_else(!is.na(device_error_A), device_error_A, device_error_B),
      calibration = dplyr::if_else(!is.na(device_error_A), "A", "B"))
    if (method == "A" && any(is.na(out$device_error_A))) {
      message("No test run for tags ", paste(out$tag_local_identifier[is.na(out$device_error_A)], collapse = ", "),
              ": way B is used for them.")
    }
  }
  dplyr::mutate(out, calibration = dplyr::if_else(is.na(device_error), NA_character_, calibration))
}


#' Apply the device error to the corrected barometric height
#'
#' @param data Data frame with `height_baro_corrected`.
#' @param device_errors Result of [choose_device_error()].
#' @return The data (tibble) with the new column `height_baro` (corrected and
#' calibrated barometric height, m above sea level).
apply_calibration <- function(data, device_errors) {
  err <- device_errors$device_error[match(data$tag_local_identifier, device_errors$tag_local_identifier)]
  if (any(is.na(err) & !is.na(data$height_baro_corrected))) {
    message("No device error for some tags; their barometric height stays uncalibrated.")
    err[is.na(err)] <- 0
  }
  dplyr::mutate(tibble::as_tibble(data), height_baro = height_baro_corrected + err)
}


# ---- Height above ground ----------------------------------------------------------

#' Add the ground elevation from a terrain model
#'
#' The terrain model is read at the position of every fix (bilinear
#' interpolation between the four nearest cells). The coordinates are
#' projected to the coordinate system of the terrain model first.
#'
#' @param data Data frame with `location_long`, `location_lat`.
#' @param dtm_file Path to the terrain model (GeoTIFF).
#' @return The data (tibble) with the new column `height_ground` (m above the
#' vertical reference of the terrain model). Fixes outside get `NA`.
add_ground_height <- function(data, dtm_file) {
  dtm <- terra::rast(dtm_file)
  xy <- terra::project(cbind(data$location_long, data$location_lat),
                       from = "EPSG:4326", to = terra::crs(dtm))
  val <- terra::extract(dtm, xy, method = "bilinear")
  data <- dplyr::mutate(tibble::as_tibble(data), height_ground = as.numeric(val[[1]]))
  message("Ground elevation from ", basename(dtm_file), ": median ",
          round(stats::median(data$height_ground, na.rm = TRUE)), " m; ",
          sum(is.na(data$height_ground)), " fixes outside the terrain model (NA).")
  data
}


#' Compute flight height above ground
#'
#' @param data Data frame with `height_baro`, `height_gps`, `height_ground`.
#' @return The data (tibble) with the new columns `flight_height_baro`,
#' `flight_height_gps` (m above ground), `flight_height` (barometric where
#' available, otherwise GPS) and `flight_height_source`.
add_flight_height <- function(data) {
  data <- tibble::as_tibble(data) |>
    dplyr::mutate(
      flight_height_baro = height_baro - height_ground,
      flight_height_gps  = height_gps - height_ground,
      flight_height = dplyr::coalesce(flight_height_baro, flight_height_gps),
      flight_height_source = dplyr::case_when(
        !is.na(flight_height_baro) ~ "barometer",
        !is.na(flight_height_gps)  ~ "gps",
        .default = NA_character_
      )
    )
  message("Flight height: ", sum(data$flight_height_source == "barometer", na.rm = TRUE), " fixes from the barometer, ",
          sum(data$flight_height_source == "gps", na.rm = TRUE), " from GPS, ",
          sum(is.na(data$flight_height)), " missing.")
  data
}


#' Plausibility check of the height references: height of resting birds
#'
#' A resting bird sits on the ground, on a tree or on a building, so its
#' height above ground should lie between about 0 m and the height of the
#' vegetation. If the median height of resting fixes of a tag lies far below
#' 0 m or far above the vegetation, the height reference of the tag is
#' probably wrong. A mix-up of ellipsoid and sea level shifts all heights by
#' the geoid undulation N (about 45-50 m in Central Europe): too low by N if
#' heights above sea level are treated as ellipsoidal, too high by N in the
#' opposite case.
#'
#' The barometric height is used WITHOUT calibration (`height_baro_corrected`),
#' because way B aligns the barometer with the GPS height and would hide a
#' wrong GPS reference.
#'
#' @param data Data frame with `ground_speed`, `height_gps`,
#' `height_baro_corrected`, `height_ground`.
#' @param tags Transmitter table from [read_tags()].
#' @param max_speed_ms Fixes with a ground speed below this count as resting.
#' @param target_geoid Geoid of the GPS heights (for N).
#' @return Tibble with one row per tag: number of resting fixes, median height
#' above ground of resting fixes (GPS, uncalibrated barometer), median geoid
#' undulation N and a hint if the GPS height looks shifted by about N (median
#' below -N/3 or above N; expected: about 0-30 m).
check_height_reference <- function(data, tags, max_speed_ms = 0.3, target_geoid = "EGM2008") {
  resting <- tibble::as_tibble(data) |>
    dplyr::filter(!is.na(ground_speed), ground_speed < max_speed_ms)
  resting$N <- geoid_undulation(resting$location_long, resting$location_lat, target_geoid)
  result <- resting |>
    dplyr::summarise(resting_fixes = dplyr::n(),
                     gps    = round(stats::median(height_gps - height_ground, na.rm = TRUE), 1),
                     baro   = round(stats::median(height_baro_corrected - height_ground, na.rm = TRUE), 1),
                     geoid_N = round(stats::median(N, na.rm = TRUE), 1),
                     .by = tag_local_identifier)
  # tags without any resting fix are kept in the table (with NA)
  no_resting <- setdiff(unique(data$tag_local_identifier), result$tag_local_identifier)
  if (length(no_resting) > 0) {
    message("No fixes with ground speed < ", max_speed_ms, " m/s for tag(s) ",
            paste(no_resting, collapse = ", "),
            ". Check whether ground_speed is missing or in another unit (e.g. km/h instead of m/s).")
  }
  result |>
    dplyr::bind_rows(tibble::tibble(tag_local_identifier = no_resting, resting_fixes = 0L)) |>
    dplyr::left_join(dplyr::select(tags, tag_local_identifier, height_reference),
                     by = "tag_local_identifier") |>
    dplyr::mutate(hint = dplyr::case_when(
      resting_fixes == 0 ~ "no resting fixes: check ground_speed",
      is.na(gps)         ~ "no GPS height",
      gps < -geoid_N / 3 ~ "GPS far below ground: height above sea level treated as ellipsoidal?",
      gps > geoid_N      ~ "GPS far above ground: ellipsoidal height treated as sea level?",
      .default = "ok"
    )) |>
    dplyr::arrange(tag_local_identifier)
}


#' Count extreme flight heights
#'
#' Nothing is removed – the table only shows how many values lie below
#' `lower` or above `upper`, so that users can decide what to do with them.
#'
#' @param data Data frame.
#' @param columns Height columns to check.
#' @param lower,upper Limits in m.
#' @return Tibble with one row per column.
summarise_extreme_heights <- function(data, columns = c("flight_height_baro", "flight_height_gps"),
                                      lower = -200, upper = 1000) {
  dplyr::bind_rows(lapply(columns, function(cl) {
    v <- data[[cl]]
    n <- sum(!is.na(v))
    tibble::tibble(
      column = cl, n_values = n,
      below = sum(v < lower, na.rm = TRUE), below_pct = round(100 * sum(v < lower, na.rm = TRUE) / n, 2),
      above = sum(v > upper, na.rm = TRUE), above_pct = round(100 * sum(v > upper, na.rm = TRUE) / n, 2),
      min = round(min(v, na.rm = TRUE)), max = round(max(v, na.rm = TRUE)))
  }))
}
