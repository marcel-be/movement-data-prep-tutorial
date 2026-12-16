# =============================================================================
# cleaning.R – remove erroneous or redundant GPS fixes
# =============================================================================
# All functions take a data frame in the standard schema (see chapter 0),
# return a tibble and print how many rows they removed. The data must be
# sorted by individual and time ([read_tracking_csv()] does this).


#' Remove fixes that were flagged as outliers in Movebank
#'
#' Movebank lets users (or automatic filters) mark outliers. In a Movebank
#' export, flagged fixes have `visible == FALSE`; older exports may instead
#' contain `manually_marked_outlier` or `import_marked_outlier` (`TRUE` =
#' outlier). Columns that do not exist are ignored, so the function is safe for
#' non-Movebank data.
#'
#' @param data Data frame in the standard schema.
#' @return Tibble without flagged fixes.
remove_marked_outliers <- function(data) {
  n0 <- nrow(data)
  keep <- rep(TRUE, n0)
  if ("visible" %in% names(data)) {
    keep <- keep & !(data$visible %in% FALSE)
  }
  for (col in intersect(c("manually_marked_outlier", "import_marked_outlier"), names(data))) {
    keep <- keep & !(as.logical(data[[col]]) %in% TRUE)
  }
  data <- tibble::as_tibble(data)[keep, ]
  msg_step("Movebank outlier flags", n0, nrow(data))
  data
}


#' Drop columns that are not needed
#'
#' @param data Data frame.
#' @param columns Character vector of column names to remove. Names that do
#' not exist are silently ignored. Required standard columns are never
#' removed.
#' @return Tibble with fewer columns.
drop_columns <- function(data, columns) {
  columns <- setdiff(intersect(clean_column_names(columns), names(data)),
                     standard_columns$required)
  data <- dplyr::select(tibble::as_tibble(data), -dplyr::all_of(columns))
  message("Dropped ", length(columns), " column(s); ", ncol(data), " columns left.")
  data
}


# Helper: first value that is not NA (or NA of the right type if all are NA)
first_non_na <- function(x) {
  i <- which(!is.na(x))[1]
  x[if (is.na(i)) NA_integer_ else i]
}


#' Merge rows that describe the same GPS fix
#'
#' Some devices write more than one row per fix (e-obs, for example, stores
#' GPS position and sensor values in two separate rows with the same
#' timestamp). Rows with the same individual and timestamp are combined into
#' one row: for every column the first non-missing value is kept.
#'
#' The function also reports how many duplicate groups contain *different*
#' coordinates – a hint that the duplicates are not simply split rows.
#'
#' @param data Data frame in the standard schema.
#' @param keys Columns that identify one fix (default individual + timestamp).
#' @return Tibble with exactly one row per individual and timestamp.
merge_duplicate_fixes <- function(data, keys = c("individual_local_identifier", "timestamp")) {
  n0 <- nrow(data)
  data <- dplyr::mutate(tibble::as_tibble(data), .dup_n = dplyr::n(), .by = dplyr::all_of(keys))
  dups <- dplyr::filter(data, .dup_n > 1)
  if (nrow(dups) == 0) {
    msg_step("Merge duplicate fixes", n0, n0)
    return(dplyr::select(data, -.dup_n))
  }
  n_conflict <- dups |>
    dplyr::filter(!is.na(location_long)) |>
    dplyr::summarise(n_pos = dplyr::n_distinct(location_long, location_lat),
                     .by = dplyr::all_of(keys)) |>
    dplyr::filter(n_pos > 1) |>
    nrow()
  merged <- dplyr::summarise(dups, dplyr::across(dplyr::everything(), first_non_na),
                             .by = dplyr::all_of(keys))
  data <- dplyr::bind_rows(dplyr::filter(data, .dup_n == 1), merged) |>
    dplyr::select(-.dup_n) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(keys)))
  message(sprintf("Found %d groups of duplicated fixes (%d rows); %d of them have different coordinates.",
                  nrow(merged), nrow(dups), n_conflict))
  msg_step("Merge duplicate fixes", n0, nrow(data))
  data
}


#' Remove fixes with missing or impossible coordinates or timestamps
#'
#' Removes rows where longitude, latitude or timestamp is missing, where both
#' coordinates are exactly 0 (a typical "no fix" value), or where the values
#' are outside the valid range (longitude -180…180, latitude -90…90).
#'
#' @param data Data frame in the standard schema.
#' @return Tibble with valid locations only.
remove_invalid_locations <- function(data) {
  n0 <- nrow(data)
  data <- dplyr::filter(tibble::as_tibble(data),
                        !is.na(location_long), !is.na(location_lat), !is.na(timestamp),
                        !(location_long == 0 & location_lat == 0),
                        abs(location_long) <= 180, abs(location_lat) <= 90)
  msg_step("Invalid coordinates/timestamps", n0, nrow(data))
  data
}


#' Time lag, distance and speed between consecutive fixes
#'
#' Adds three columns, computed separately for each individual (the first fix
#' of each individual gets `NA`):
#' * `time_lag_s` – seconds since the previous fix,
#' * `step_m` – distance to the previous fix in metres,
#' * `speed_kmh` – speed needed to cover that distance, in km/h.
#'
#' @param data Data frame in the standard schema, sorted by individual and time.
#' @param id Column with the animal ID.
#' @return The data (tibble) with the three new columns.
calc_step_metrics <- function(data, id = "individual_local_identifier") {
  tibble::as_tibble(data) |>
    dplyr::mutate(
      time_lag_s = as.numeric(timestamp - dplyr::lag(timestamp), units = "secs"),
      step_m     = haversine_m(dplyr::lag(location_long), dplyr::lag(location_lat),
                               location_long, location_lat),
      .by = dplyr::all_of(id)
    ) |>
    dplyr::mutate(speed_kmh = step_m / time_lag_s * 3.6)
}


#' Iterative speed filter
#'
#' Removes fixes that could only be reached with an unrealistically high
#' speed. Because removing one fix changes the speed of the neighbouring steps,
#' the filter is repeated until no step is faster than the threshold (or
#' `max_iter` is reached).
#'
#' For every step that is too fast, one of its two fixes must go. Which one?
#' * `method = "check_neighbours"` (default): the fix whose removal makes the
#' track plausible again. If dropping the *earlier* fix gives a plausible
#' speed but dropping the *later* fix does not, the earlier fix is removed;
#' otherwise the later fix. This removes a single wrong fix ("spike")
#' instead of the correct fixes that follow it.
#' * `method = "remove_later"`: always remove the later fix (the rule of the
#' original red-kite scripts). Simple, but if a wrong fix is followed by
#' many correct fixes in quick succession, the correct fixes are removed one
#' after the other and the wrong fix is kept.
#'
#' @param data Data frame in the standard schema, sorted by individual and time.
#' @param max_speed_kmh Speed threshold in km/h (red kite: 100 km/h).
#' @param method `"check_neighbours"` or `"remove_later"`, see above.
#' @param max_iter Maximum number of rounds.
#' @param id Column with the animal ID.
#' @param verbose Print the number of removed fixes per round?
#' @return Tibble without speed outliers (with up-to-date step metrics).
filter_speed_iterative <- function(data, max_speed_kmh,
                                   method = c("check_neighbours", "remove_later"),
                                   max_iter = 100, id = "individual_local_identifier",
                                   verbose = TRUE) {
  method <- match.arg(method)
  n0 <- nrow(data)
  for (i in seq_len(max_iter)) {
    data <- calc_step_metrics(data, id = id)
    fast <- !is.na(data$speed_kmh) & data$speed_kmh > max_speed_kmh
    if (!any(fast)) break
    k <- which(fast)                      # step from fix k-1 to fix k is too fast
    remove_earlier <- rep(FALSE, length(k))
    if (method == "check_neighbours") {
      ids <- data[[id]]
      # speed if the earlier fix (k-1) were removed: k-2 -> k
      v_drop_earlier <- speed_between(data, ids, k - 2, k)
      # speed if the later fix (k) were removed: k-1 -> k+1
      v_drop_later   <- speed_between(data, ids, k - 1, k + 1)
      ok_earlier <- !is.na(v_drop_earlier) & v_drop_earlier <= max_speed_kmh
      ok_later   <- !is.na(v_drop_later)   & v_drop_later   <= max_speed_kmh
      first_of_track <- k - 2 < 1 | ids[pmax(k - 2, 1)] != ids[k]
      remove_earlier <- !ok_later & (ok_earlier | first_of_track)
    }
    drop <- unique(c(k[remove_earlier] - 1, k[!remove_earlier]))
    if (verbose) message(sprintf("  round %d: %d too-fast steps, %d fixes removed",
                                 i, length(k), length(drop)))
    data <- data[-drop, ]
    if (i == max_iter) warning("Speed filter stopped after ", max_iter,
                               " rounds; some outliers may remain.", call. = FALSE)
  }
  data <- calc_step_metrics(data, id = id)
  msg_step("Speed filter", n0, nrow(data))
  data
}


# Helper for filter_speed_iterative(): speed (km/h) between rows i and j.
# Returns NA if a row does not exist or belongs to another individual.
speed_between <- function(data, ids, i, j) {
  n <- nrow(data)
  valid <- i >= 1 & j <= n & i <= n & j >= 1
  out <- rep(NA_real_, length(i))
  ii <- i[valid]; jj <- j[valid]
  same <- ids[ii] == ids[jj]
  dt <- as.numeric(data$timestamp[jj]) - as.numeric(data$timestamp[ii])
  d  <- haversine_m(data$location_long[ii], data$location_lat[ii],
                    data$location_long[jj], data$location_lat[jj])
  out[valid] <- ifelse(same & dt > 0, d / dt * 3.6, NA_real_)
  out
}


#' Thin bursts: keep fixes at least `min_time_lag_s` apart
#'
#' Many devices record "bursts" – several fixes within a few seconds. For
#' analyses that assume (roughly) regular intervals, these are thinned out:
#' going through each track in time order, a fix is kept only if at least
#' `min_time_lag_s` seconds have passed since the last *kept* fix. The first
#' fix of every burst is therefore kept and the rest of the burst is dropped.
#'
#' @param data Data frame in the standard schema, sorted by individual and time.
#' @param min_time_lag_s Minimum time between kept fixes in seconds (e.g. 58).
#' @param id Column with the animal ID.
#' @return Thinned tibble (with up-to-date step metrics).
thin_bursts <- function(data, min_time_lag_s, id = "individual_local_identifier") {
  n0 <- nrow(data)
  keep_greedy <- function(t) {
    keep <- logical(length(t))
    last <- -Inf
    for (k in seq_along(t)) {
      if (t[k] - last >= min_time_lag_s) {
        keep[k] <- TRUE
        last <- t[k]
      }
    }
    keep
  }
  data <- tibble::as_tibble(data) |>
    dplyr::filter(keep_greedy(as.numeric(timestamp)), .by = dplyr::all_of(id))
  data <- calc_step_metrics(data, id = id)
  msg_step("Thin bursts", n0, nrow(data))
  data
}


#' Check the unit of the ground speed reported by the tags
#'
#' `ground_speed` should be in m/s, but some tags (or imports) deliver km/h.
#' The function compares, per tag, the reported ground speed with the speed
#' calculated from the distance between consecutive fixes (`speed_kmh`, see
#' [calc_step_metrics()]), using only clearly moving steps. Ground speed is an
#' instantaneous value and usually somewhat higher than the straight-line
#' speed between fixes (e.g. circling birds), so a ratio of about 1-2 is
#' normal. A ratio around 3.6 or higher points to km/h.
#'
#' @param data Data frame with `tag_local_identifier`, `ground_speed`,
#' `speed_kmh`, `time_lag_s`.
#' @param min_speed_ms Only steps faster than this (m/s) are used.
#' @param max_lag_s Only steps with at most this time between fixes are used.
#' @param min_steps Tags with fewer usable steps get no verdict.
#' @return Tibble with one row per tag: number of steps used, median ratio
#' ground speed / speed between fixes, share of whole-number values, hint.
check_ground_speed_unit <- function(data, min_speed_ms = 3, max_lag_s = 600, min_steps = 30) {
  if (!"ground_speed" %in% names(data)) {
    message("No column ground_speed - nothing to check.")
    return(invisible(NULL))
  }
  data |>
    dplyr::filter(!is.na(ground_speed), !is.na(speed_kmh),
                  time_lag_s <= max_lag_s, speed_kmh / 3.6 > min_speed_ms) |>
    dplyr::summarise(steps = dplyr::n(),
                     ratio = round(stats::median(ground_speed / (speed_kmh / 3.6)), 2),
                     share_whole_numbers = round(mean(ground_speed == round(ground_speed)), 2),
                     .by = tag_local_identifier) |>
    dplyr::mutate(hint = dplyr::case_when(
      steps < min_steps ~ "too few moving steps for a check",
      ratio > 2.5       ~ "ground speed much too high: km/h instead of m/s?",
      .default = "ok"
    )) |>
    dplyr::arrange(tag_local_identifier)
}


#' Overview table: one row per individual
#'
#' @param data Data frame in the standard schema.
#' @param id Column with the animal ID.
#' @return Tibble with number of fixes, first and last fix, tracking
#' duration (days) and median time lag (minutes) per individual.
summarise_tracks <- function(data, id = "individual_local_identifier") {
  dplyr::summarise(data,
    tag = paste(unique(tag_local_identifier), collapse = ", "),
    n_fixes = dplyr::n(),
    first_fix = min(timestamp),
    last_fix = max(timestamp),
    duration_days = round(as.numeric(difftime(max(timestamp), min(timestamp), units = "days")), 1),
    median_lag_min = round(stats::median(diff(as.numeric(timestamp))) / 60, 1),
    .by = dplyr::all_of(id)
  )
}
