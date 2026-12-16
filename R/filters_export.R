# =============================================================================
# filters_export.R – study-specific selection of fixes and final export
# =============================================================================
# Functions for chapter 9:
# - information on the individuals (sex, age) from individuals.csv
# - age class per year (juveniles become adults after a number of years)
# - phases of the year (e.g. breeding phases)
# - study-specific selection of fixes (one condition, set in config.R)
# - minimum tracking duration per individual and year
# - time series for statistical models (series_id, series_start)
# - export as CSV and RDS, with a description of every column


# ---- Information on the individuals --------------------------------------------

#' Read the table of individuals
#'
#' One row per animal, filled in by the user (like tags.csv). Required
#' column: `individual_local_identifier`. All other columns are optional;
#' the example uses `sex` ("female" / "male"), `age_at_tagging`
#' ("adult" / "juvenile") and `year_tagged`. Further columns (e.g. colony,
#' population) are simply added to the data.
#'
#' @param file Path to the csv file.
#' @return Tibble.
read_individuals <- function(file) {
  ind <- tibble::as_tibble(data.table::fread(
    file, colClasses = c(individual_local_identifier = "character"), data.table = FALSE))
  if (!"individual_local_identifier" %in% names(ind)) {
    stop("Column 'individual_local_identifier' is missing in ", file, call. = FALSE)
  }
  if (anyDuplicated(ind$individual_local_identifier)) {
    stop("Some individuals appear more than once in ", file, call. = FALSE)
  }
  ind
}


#' Add the information on the individuals to every fix
#'
#' @param data Data frame in the standard schema.
#' @param individuals Result of [read_individuals()].
#' @return The data (tibble) with all columns of `individuals` added. Animals
#' that are missing in the table get `NA` (with a message).
add_individual_info <- function(data, individuals) {
  new_cols <- setdiff(names(individuals), "individual_local_identifier")
  clash <- intersect(new_cols, names(data))
  data <- tibble::as_tibble(data)
  if (length(clash) > 0) {
    data <- dplyr::select(data, -dplyr::all_of(clash))
    message("Replaced existing column(s): ", paste(clash, collapse = ", "))
  }
  missing <- setdiff(unique(data$individual_local_identifier), individuals$individual_local_identifier)
  if (length(missing) > 0) {
    message("Not in the table of individuals (their information is NA): ",
            paste(missing, collapse = ", "))
  }
  dplyr::left_join(data, individuals, by = "individual_local_identifier")
}


#' Age class of every fix
#'
#' Animals tagged as adults are adults in every year. Animals tagged as
#' juveniles count as juveniles in the year of tagging and the following
#' years, and as adults from `year_tagged + years_until_adult` on.
#'
#' @param data Data frame with `timestamp`, `age_at_tagging` and
#' `year_tagged` (see [add_individual_info()]).
#' @param years_until_adult Number of calendar years after tagging until a
#' juvenile counts as adult (red kite: 3).
#' @return The data (tibble) with the new columns `year` (calendar year of the
#' fix, UTC) and `age_class` ("adult", "juvenile" or NA).
add_age_class <- function(data, years_until_adult = 3) {
  if (!all(c("age_at_tagging", "year_tagged") %in% names(data))) {
    stop("Columns 'age_at_tagging' and 'year_tagged' are needed (table of individuals).",
         call. = FALSE)
  }
  tibble::as_tibble(data) |>
    dplyr::mutate(
      year = as.integer(format(timestamp, "%Y", tz = "UTC")),
      age_class = dplyr::case_when(
        age_at_tagging == "adult" ~ "adult",
        age_at_tagging == "juvenile" & year >= year_tagged + years_until_adult ~ "adult",
        age_at_tagging == "juvenile" ~ "juvenile",
        .default = NA_character_
      )
    )
}


# ---- Phases of the year ------------------------------------------------------------

#' Assign every fix to a phase of the year
#'
#' The phases are given by their first day ("MM-DD"). A phase lasts until the
#' day before the next phase starts; the last phase continues over New Year
#' until the first phase starts again (the year is treated as a circle).
#' The same dates are used in every year. Dates are local dates
#' (`tz`), so that a phase starts at local midnight.
#'
#' @param data Data frame with `timestamp` (UTC).
#' @param phases Named character vector: names = phase names, values = first
#' day of the phase ("MM-DD"), in chronological order.
#' @param tz Local time zone (e.g. "CET").
#' @return The data (tibble) with the new column `phase` (a factor with the
#' phases in chronological order).
add_phase <- function(data, phases, tz = "CET") {
  if (is.null(names(phases)) || any(!nzchar(names(phases)))) {
    stop("'phases' needs a name for every phase.", call. = FALSE)
  }
  if (any(!grepl("^[0-9]{2}-[0-9]{2}$", phases))) {
    stop("Start days of the phases must look like \"04-07\" (month-day).", call. = FALSE)
  }
  if (is.unsorted(phases)) stop("The phases must be in chronological order.", call. = FALSE)
  # month-day of every fix as a number, e.g. 7 April = 407
  md <- as.integer(format(data$timestamp, "%m%d", tz = tz))
  starts <- as.integer(sub("-", "", phases))
  idx <- findInterval(md, starts)
  # before the first start date: still the last phase of the previous year
  idx[idx == 0] <- length(phases)
  dplyr::mutate(tibble::as_tibble(data), phase = factor(names(phases)[idx], levels = names(phases)))
}


# ---- Selection of fixes -----------------------------------------------------------

#' Keep only the fixes that fulfil a study-specific condition
#'
#' @param data Data frame.
#' @param condition An R condition created with `quote()`, e.g.
#' `quote(age_class == "adult")`, or `NULL` (keep all fixes).
#' @return The filtered data (tibble). Fixes for which the condition cannot be
#' evaluated (result `NA`, e.g. because the sex of an animal is unknown) are
#' removed as well; their number is reported separately.
apply_study_filter <- function(data, condition) {
  if (is.null(condition)) {
    message("No study-specific filter (study_filter = NULL).")
    return(data)
  }
  n0 <- nrow(data)
  keep <- eval(condition, envir = data, enclos = parent.frame())
  if (!is.logical(keep) || length(keep) != n0) {
    stop("The condition must give TRUE or FALSE for every fix.", call. = FALSE)
  }
  n_na <- sum(is.na(keep))
  if (n_na > 0) {
    message(format(n_na, big.mark = ","), " fixes removed because the condition could not ",
            "be evaluated (NA, e.g. unknown sex or age).")
  }
  data <- tibble::as_tibble(data)[keep %in% TRUE, ]
  msg_step("Study-specific filter", n0, nrow(data))
  data
}


#' Tracking duration per individual and year
#'
#' @param data Data frame with `individual_local_identifier`, `timestamp`.
#' @return Tibble with `individual_local_identifier`, `year`, `n_fixes`,
#' `first_fix`, `last_fix`, `duration_days` (last minus first fix) and
#' `days_with_fixes` (number of different days with at least one fix).
tracking_duration <- function(data) {
  data |>
    dplyr::mutate(year = as.integer(format(timestamp, "%Y", tz = "UTC"))) |>
    dplyr::summarise(
      n_fixes         = dplyr::n(),
      first_fix       = min(timestamp),
      last_fix        = max(timestamp),
      duration_days   = round(as.numeric(difftime(max(timestamp), min(timestamp), units = "days")), 1),
      days_with_fixes = dplyr::n_distinct(as.Date(timestamp)),
      .by = c(individual_local_identifier, year)
    )
}


#' Remove individual-years that were tracked for too short a time
#'
#' @param data Data frame with `individual_local_identifier`, `timestamp`.
#' @param min_days Minimum tracking duration (days between the first and the
#' last fix of an individual in a calendar year). `NULL` = no filter.
#' @return The filtered data (tibble). The removed individual-years are listed
#' in a message.
filter_min_duration <- function(data, min_days) {
  if (is.null(min_days)) {
    message("No minimum tracking duration (min_tracking_days = NULL).")
    return(data)
  }
  n0 <- nrow(data)
  dur <- tracking_duration(data)
  short <- dplyr::filter(dur, duration_days < min_days)
  if (nrow(short) > 0) {
    message("Tracked for less than ", min_days, " days (removed): ",
            paste0(short$individual_local_identifier, " ", short$year,
                   " (", short$duration_days, " d)", collapse = ", "))
    data <- tibble::as_tibble(data) |>
      dplyr::mutate(.year = as.integer(format(timestamp, "%Y", tz = "UTC"))) |>
      dplyr::anti_join(short, by = c("individual_local_identifier", .year = "year")) |>
      dplyr::select(-.year)
  }
  msg_step("Minimum tracking duration", n0, nrow(data))
  data
}


# ---- Time series for statistical models ------------------------------------------

#' Mark the time series of every individual and year
#'
#' Consecutive fixes of one animal are not independent (autocorrelation).
#' Statistical models that account for this (e.g. `mgcv::bam()` with an
#' AR(1) term, argument `AR.start`) need to know where each time series
#' starts. Here, every individual and calendar year is one time series,
#' as in the red-kite study.
#'
#' @param data Data frame with `individual_local_identifier`, `timestamp`.
#' @return The data (tibble) (sorted by individual and time) with the new
#' columns `series_id` ("<individual>_<year>") and `series_start` (TRUE for
#' the first fix of each series).
add_series_start <- function(data) {
  data <- tibble::as_tibble(data) |>
    dplyr::arrange(individual_local_identifier, timestamp) |>
    dplyr::mutate(
      series_id = paste(individual_local_identifier, format(timestamp, "%Y", tz = "UTC"), sep = "_"),
      series_start = !duplicated(series_id)
    )
  message(sum(data$series_start), " time series (individual x year).")
  data
}


# ---- Export ---------------------------------------------------------------------

#' Description of the columns created in this tutorial
#'
#' One line per column: column name, unit, chapter, description. Used by
#' [column_dictionary()]. Columns of the land-cover share
#' (`lc_share_<group>_<radius>m`) are described by a pattern.
column_info <- matrix(ncol = 4, byrow = TRUE, data = c(
  # column, unit, chapter, description
  "event_id", "-", "2", "Movebank ID of the fix",
  "timestamp", "UTC", "2", "date and time of the fix",
  "location_long", "degrees", "2", "longitude (WGS84)",
  "location_lat", "degrees", "2", "latitude (WGS84)",
  "ground_speed", "m/s", "2", "ground speed measured by the tag",
  "heading", "degrees", "2", "direction of movement measured by the tag",
  "external_temperature", "°C", "2", "temperature measured by the tag",
  "height_above_msl", "m", "2", "GPS height above sea level as delivered by the tag",
  "height_above_ellipsoid", "m", "2", "GPS height above the WGS84 ellipsoid as delivered by the tag",
  "bar_barometric_height", "m", "2", "barometric height as delivered by the tag",
  "bar_barometric_pressure", "hPa", "2", "air pressure measured by the tag",
  "gps_hdop", "-", "2", "horizontal dilution of precision of the GPS fix (lower = better satellite geometry)",
  "acceleration_raw_x", "raw units", "2", "raw acceleration, x axis",
  "acceleration_raw_y", "raw units", "2", "raw acceleration, y axis",
  "acceleration_raw_z", "raw units", "2", "raw acceleration, z axis",
  "tag_local_identifier", "-", "2", "transmitter ID",
  "individual_local_identifier", "-", "2", "animal ID",
  "time_lag_s", "s", "2", "time since the previous fix of the animal",
  "step_m", "m", "2", "distance to the previous fix of the animal",
  "speed_kmh", "km/h", "2", "speed between the previous fix and this fix",
  "era5_u10", "m/s", "4", "ERA5 wind at 10 m, east-west component",
  "era5_v10", "m/s", "4", "ERA5 wind at 10 m, north-south component",
  "era5_u100", "m/s", "4", "ERA5 wind at 100 m, east-west component",
  "era5_v100", "m/s", "4", "ERA5 wind at 100 m, north-south component",
  "era5_t2m", "K", "4", "ERA5 air temperature at 2 m",
  "era5_msl", "Pa", "4", "ERA5 air pressure reduced to sea level",
  "era5_z_surface", "m²/s²", "4", "ERA5 geopotential of the ground surface",
  "era5_z_900", "m²/s²", "4", "ERA5 geopotential of the 900 hPa level",
  "era5_t_900", "K", "4", "ERA5 air temperature at 900 hPa",
  "wind_speed_10m", "m/s", "5", "wind speed at 10 m",
  "wind_speed_100m", "m/s", "5", "wind speed at 100 m",
  "wind_dir_10m", "degrees", "5", "direction the wind at 10 m comes from (0 = north)",
  "wind_dir_100m", "degrees", "5", "direction the wind at 100 m comes from (0 = north)",
  "wind_shear_alpha", "-", "5", "wind shear exponent (power law) from the wind at 10 m and 100 m",
  "wind_speed_hub", "m/s", "5", "wind speed extrapolated to hub_height_m (config.R)",
  "height_ground_era5", "m a.s.l.", "5", "ground height in the ERA5 model (coarse)",
  "height_900hpa", "m a.s.l.", "5", "height of the 900 hPa level",
  "lapse_rate", "K/m", "5", "temperature lapse rate between 2 m and 900 hPa",
  "temp_sealevel", "K", "5", "air temperature extrapolated to sea level",
  "timestamp_local", "local time", "5", "date and time of the fix in local time (local_tz in config.R)",
  "doy", "-", "5", "day of the year (local time)",
  "sunrise", "UTC", "5", "time of sunrise at the position of the fix",
  "sunset", "UTC", "5", "time of sunset at the position of the fix",
  "day_length_h", "h", "5", "day length (sunset minus sunrise)",
  "time_since_sunrise_h", "h", "5", "time since sunrise",
  "height_gps", "m", "6", "GPS height above the geoid of the terrain model",
  "baro_pressure_hpa", "hPa", "6", "air pressure measured by the tag (delivered or back-calculated)",
  "baro_source", "-", "6", "origin of the pressure: pressure, height or NA (no barometer)",
  "height_baro_corrected", "m a.s.l.", "6", "barometric height corrected with ERA5 weather",
  "height_baro", "m a.s.l.", "6", "barometric height, corrected and calibrated",
  "burst_id", "-", "6", "ID of the burst the fix belongs to (NA = no burst)",
  "burst_n", "-", "6", "number of fixes in the burst",
  "burst_time_s", "s", "6", "seconds since the start of the burst",
  "height_ground", "m a.s.l.", "6", "ground elevation from the terrain model",
  "flight_height_baro", "m", "6", "flight height above ground from the barometer",
  "flight_height_gps", "m", "6", "flight height above ground from GPS",
  "flight_height", "m", "6", "flight height above ground (barometer, else GPS)",
  "flight_height_source", "-", "6", "source of flight_height: barometer or gps",
  "landcover_code", "-", "7", "CLCplus Backbone raster value at the fix",
  "landcover_class", "-", "7", "CLCplus Backbone class at the fix",
  "landcover_group", "-", "7", "land-cover group at the fix (landcover_groups in config.R)",
  "lc_share_*", "0-1", "7", "share of a land-cover group within the radius around the fix",
  "acc_mag", "g", "8", "magnitude of the raw acceleration",
  "activity", "-", "8", "state estimated by the hidden Markov model: resting or flying",
  "p_flying", "0-1", "8", "probability that the animal was flying",
  "activity_source", "-", "8", "hmm = fix used in the model, nearest fix = state of the nearest model fix",
  "sex", "-", "9", "sex of the animal (table of individuals)",
  "age_at_tagging", "-", "9", "age of the animal when it was tagged (table of individuals)",
  "year_tagged", "-", "9", "year in which the animal was tagged (table of individuals)",
  "year", "-", "9", "calendar year of the fix (UTC)",
  "age_class", "-", "9", "age class of the animal in the year of the fix",
  "phase", "-", "9", "phase of the year (year_phases in config.R)",
  "series_id", "-", "9", "time series = individual and year",
  "series_start", "-", "9", "TRUE for the first fix of each time series"
))
column_info <- data.frame(
  column      = column_info[, 1],
  unit        = column_info[, 2],
  chapter     = column_info[, 3],
  description = column_info[, 4]
)


#' Table describing every column of a data set
#'
#' @param data Data frame.
#' @param info Table of known columns ([column_info]).
#' @return data.frame with one row per column of `data`: `column`, `type`,
#' `unit`, `chapter`, `description`. Columns that are not in `info` (e.g.
#' additional columns of your tags or of the table of individuals) get an
#' empty description, which you can fill in by hand.
column_dictionary <- function(data, info = column_info) {
  cols <- names(data)
  key <- ifelse(grepl("^lc_share_", cols), "lc_share_*", cols)
  m <- match(key, info$column)
  data.frame(
    column      = cols,
    type        = vapply(data, function(x) class(x)[1], character(1)),
    unit        = ifelse(is.na(m), "", info$unit[m]),
    chapter     = ifelse(is.na(m), "", info$chapter[m]),
    description = ifelse(is.na(m), "", info$description[m]),
    row.names   = NULL
  )
}


#' Export the final data set
#'
#' Writes the data as RDS (for R: keeps all column types) and/or CSV (for
#' other programs), plus a csv file that describes every column.
#' In the CSV file, `timestamp` and other UTC times are written as
#' "2018-02-23T10:00:00Z" (ISO 8601, UTC); local times (`timestamp_local`)
#' as "2018-02-23 11:00:00 CET".
#'
#' @param data Data frame.
#' @param dir Output folder (created if missing).
#' @param name File name without extension.
#' @param columns Columns to export; `NULL` = all.
#' @param formats Any of "csv", "rds" and "move2". "move2" writes
#' `<name>_move2.rds`, a move2 object (see [as_move2()]) for the move2 package
#' and MoveApps.
#' @param track_data Optional table with one row per animal (e.g. the table of
#' individuals); stored as track data of the move2 object.
#' @return The paths of the written files (invisibly).
export_tracks <- function(data, dir, name, columns = NULL, formats = c("csv", "rds"),
                          track_data = NULL) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  if (!is.null(columns)) {
    missing <- setdiff(columns, names(data))
    if (length(missing) > 0) message("Columns not in the data (skipped): ", paste(missing, collapse = ", "))
    data <- dplyr::select(data, dplyr::any_of(columns))
  }
  files <- character(0)
  if ("rds" %in% formats) {
    f <- file.path(dir, paste0(name, ".rds"))
    saveRDS(data, f)
    files <- c(files, f)
  }
  if ("csv" %in% formats) {
    # local times: write as text in their own time zone, not converted to UTC
    is_local_time <- function(x) {
      tz <- attr(x, "tzone")
      inherits(x, "POSIXct") && !is.null(tz) && !tz %in% c("UTC", "GMT", "")
    }
    out <- dplyr::mutate(data, dplyr::across(dplyr::where(is_local_time),
                                             function(x) format(x, "%Y-%m-%d %H:%M:%S %Z")))
    f <- file.path(dir, paste0(name, ".csv"))
    data.table::fwrite(out, f)
    files <- c(files, f)
  }
  if ("move2" %in% formats) {
    f <- file.path(dir, paste0(name, "_move2.rds"))
    saveRDS(as_move2(data, track_data = track_data), f)
    files <- c(files, f)
  }
  f <- file.path(dir, paste0(name, "_columns.csv"))
  data.table::fwrite(column_dictionary(data), f)
  files <- c(files, f)
  for (f in files) {
    message(sprintf("Written: %-45s %8.1f MB", f, file.size(f) / 1e6))
  }
  invisible(files)
}


#' Number of fixes after every chapter
#'
#' @param files Named vector of saved results (.rds), names = step names.
#' Missing files are skipped.
#' @return data.frame with `step`, `file`, `fixes`, `individuals`.
workflow_overview <- function(files) {
  files <- files[file.exists(files)]
  res <- lapply(names(files), function(s) {
    d <- readRDS(files[[s]])
    data.frame(step = s,
               file = basename(files[[s]]),
               fixes = nrow(d),
               individuals = dplyr::n_distinct(d$individual_local_identifier))
  })
  do.call(rbind, res)
}
