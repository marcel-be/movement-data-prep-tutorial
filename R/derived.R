# =============================================================================
# derived.R – variables derived from the ERA5 data and from the time of a fix
# =============================================================================
# Functions for chapter 5:
# - wind speed and direction at 10 m and 100 m, wind at hub height
# - heights of the ERA5 levels, temperature lapse rate, temperature at sea
# level (needed for the barometric height correction in chapter 6)
# - local time, day of the year, sunrise, sunset, day length, time since
# sunrise


# ---- Wind ---------------------------------------------------------------------

#' Wind speed from its u and v components
#'
#' ERA5 stores wind as two components: u = towards the east, v = towards the
#' north (m/s). The speed is the length of the wind vector (Pythagoras).
#'
#' @param u,v Wind components in m/s.
#' @return Wind speed in m/s.
wind_speed <- function(u, v) sqrt(u^2 + v^2)


#' Wind direction from its u and v components
#'
#' Meteorological convention: the direction the wind comes FROM, in degrees
#' clockwise from north (0 = from north, 90 = from east, 270 = from west).
#'
#' @param u,v Wind components in m/s.
#' @return Direction in degrees (0–360).
wind_direction <- function(u, v) (atan2(-u, -v) * 180 / pi) %% 360


#' Wind speed at any height above ground (power law)
#'
#' @param wind_speed_100m Wind speed at 100 m (m/s).
#' @param alpha Wind shear exponent (see [add_wind_variables()]).
#' @param height_m Height above ground in m: one value, or one value per fix
#' (e.g. the flight height of each fix). Heights at or below 0 give `NA`.
#' @return Wind speed at `height_m` in m/s.
wind_at_height <- function(wind_speed_100m, alpha, height_m) {
  height_m <- ifelse(height_m > 0, height_m, NA_real_)
  wind_speed_100m * (height_m / 100)^alpha
}


#' Add wind speed, direction and wind at hub height
#'
#' Wind at another height is extrapolated with the power law
#' \deqn{v_h = v_{100} (h / 100)^\alpha,}
#' where the exponent \eqn{\alpha} ("wind shear exponent") is computed for
#' every fix from the wind speeds at 10 m and 100 m:
#' \deqn{\alpha = \ln(v_{100} / v_{10}) / \ln(100 / 10).}
#'
#' @param data Data frame with the ERA5 columns `era5_u10`, `era5_v10`,
#' `era5_u100`, `era5_v100` (chapter 4).
#' @param hub_height_m Height in m to which the wind is extrapolated.
#' @return The data (tibble) with the new columns `wind_speed_10m`,
#' `wind_speed_100m`, `wind_dir_10m`, `wind_dir_100m`, `wind_shear_alpha`,
#' `wind_speed_hub` (all speeds in m/s, directions in degrees).
add_wind_variables <- function(data, hub_height_m = 160) {
  data <- tibble::as_tibble(data) |>
    dplyr::mutate(
      wind_speed_10m   = wind_speed(era5_u10, era5_v10),
      wind_speed_100m  = wind_speed(era5_u100, era5_v100),
      wind_dir_10m     = wind_direction(era5_u10, era5_v10),
      wind_dir_100m    = wind_direction(era5_u100, era5_v100),
      wind_shear_alpha = log(wind_speed_100m / wind_speed_10m) / log(100 / 10),
      wind_speed_hub   = wind_at_height(wind_speed_100m, wind_shear_alpha, hub_height_m)
    )
  message("Wind: median speed at 10 m = ", round(stats::median(data$wind_speed_10m, na.rm = TRUE), 1),
          " m/s, at ", hub_height_m, " m = ",
          round(stats::median(data$wind_speed_hub, na.rm = TRUE), 1),
          " m/s; median shear exponent alpha = ",
          round(stats::median(data$wind_shear_alpha, na.rm = TRUE), 2))
  data
}


# ---- Temperature lapse rate and temperature at sea level -----------------------

#' Geometric height above sea level from the ERA5 geopotential
#'
#' ERA5 gives the height of the ground and of pressure levels as
#' geopotential (m²/s²). Dividing by standard gravity gives the geopotential
#' height; a small correction for the decrease of gravity with height gives
#' the geometric height (difference < 1 m below 1,000 m).
#'
#' @param z Geopotential in m²/s².
#' @return Height above mean sea level in m.
geopotential_to_height <- function(z) {
  g <- 9.80665        # standard gravity (m/s²)
  r <- 6356766        # Earth radius used for this conversion (m)
  H <- z / g          # geopotential height
  r * H / (r - H)     # geometric height
}


#' Add the temperature lapse rate and the temperature at sea level
#'
#' The lapse rate L is the change of air temperature with height (K per m;
#' negative = colder with height). It is computed for every fix from the
#' ERA5 temperatures near the ground (2 m) and at the 900 hPa level, divided
#' by the height difference of the two levels. With L, the temperature near
#' the ground is extrapolated to sea level: T0 = T2m − L × ground height.
#' Both are needed for the barometric height correction (chapter 6).
#'
#' If the two levels are too close together (e.g. in mountains, where the
#' ground can be near the 900 hPa level) or a value is missing, the
#' standard-atmosphere lapse rate is used instead.
#'
#' @param data Data frame with `era5_t2m`, `era5_t_900` (K), `era5_z_surface`,
#' `era5_z_900` (m²/s²).
#' @param fallback Lapse rate used where it cannot be computed (K/m;
#' standard atmosphere: -0.0065).
#' @param min_layer_distance_m Minimum height difference between the two
#' levels for a reliable lapse rate (m).
#' @return The data (tibble) with the new columns `height_ground_era5`,
#' `height_900hpa` (m a.s.l.), `lapse_rate` (K/m), `temp_sealevel` (K).
add_lapse_rate <- function(data, fallback = -0.0065, min_layer_distance_m = 100) {
  data <- tibble::as_tibble(data) |>
    dplyr::mutate(
      height_ground_era5 = geopotential_to_height(era5_z_surface),
      height_900hpa      = geopotential_to_height(era5_z_900),
      lapse_rate = (era5_t_900 - era5_t2m) / (height_900hpa - height_ground_era5)
    )
  use_fallback <- is.na(data$lapse_rate) |
    (data$height_900hpa - data$height_ground_era5) < min_layer_distance_m
  data <- data |>
    dplyr::mutate(
      lapse_rate    = dplyr::if_else(use_fallback, fallback, lapse_rate),
      temp_sealevel = era5_t2m - lapse_rate * height_ground_era5
    )
  message("Lapse rate: median ", round(stats::median(data$lapse_rate) * 1000, 1),
          " K/km (", round(100 * mean(data$lapse_rate > 0), 1), " % of fixes with a temperature inversion, i.e. warmer air above colder air); ",
          sum(use_fallback), " fixes got the fallback value ", fallback * 1000, " K/km.")
  data
}


# ---- Time variables -----------------------------------------------------------

#' Add local time, day of the year and sun-related time variables
#'
#' * `timestamp_local`: the timestamp in the local time zone `tz`
#' (for plots and tables; all calculations use UTC),
#' * `doy`: day of the year (local date),
#' * `sunrise`, `sunset`: for the position and date of the fix (UTC), see
#' [add_sun_times()],
#' * `day_length_h`: time from sunrise to sunset (h),
#' * `time_since_sunrise_h`: hours since sunrise (negative before sunrise).
#'
#' @param data Data frame in the standard schema.
#' @param tz Local time zone, e.g. `"CET"`.
#' @return The data (tibble) with the new columns.
add_time_variables <- function(data, tz = "CET") {
  data <- tibble::as_tibble(data) |>
    dplyr::mutate(
      timestamp_local = structure(timestamp, tzone = tz),   # same instant, local display
      doy = as.integer(format(timestamp_local, "%j"))
    )
  if (!all(c("sunrise", "sunset") %in% names(data))) data <- add_sun_times(data)
  data <- data |>
    dplyr::mutate(
      day_length_h = as.numeric(sunset - sunrise, units = "hours"),
      time_since_sunrise_h = as.numeric(timestamp - sunrise, units = "hours")
    )
  message("Time variables added (local time zone ", tz, ").")
  data
}
