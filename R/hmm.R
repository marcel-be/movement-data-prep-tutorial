# =============================================================================
# hmm.R – classify flight activity with a hidden Markov model (momentuHMM)
# =============================================================================
# A hidden Markov model (HMM) assumes that the bird is, at every fix, in one
# of a few hidden "states" (here: resting or flying). The states cannot be
# observed directly, but each state produces typical values of the measured
# variables ("data streams", e.g. ground speed, flight height). The model
# estimates these typical values and the probability of switching between
# the states from one fix to the next, and then assigns each fix its most
# likely state.
#
# The HMM assumes (roughly) regular time intervals between fixes, so the
# data are thinned first; the states are transferred back to all fixes
# afterwards (transfer_states()).


# ---- Preparing the data ----------------------------------------------------------

#' Add the magnitude of the raw acceleration
#'
#' Many tags record one acceleration value per axis with every GPS fix. A
#' single sample cannot describe a behaviour (that needs bursts of many
#' samples), but the overall magnitude sqrt(x^2 + y^2 + z^2) differs
#' somewhat between resting (close to 1 g, gravity only) and flying.
#'
#' @param data Data frame with `acceleration_raw_x/_y/_z`.
#' @param scale Raw units per g (Ornitela: about 1000). The result is in g.
#' @return The data (tibble) with the new column `acc_mag` (in g). If the
#' acceleration columns are missing, the data are returned unchanged with
#' a message.
add_acc_magnitude <- function(data, scale = 1000) {
  cols <- paste0("acceleration_raw_", c("x", "y", "z"))
  if (!all(cols %in% names(data))) {
    message("No acceleration columns in the data - acc_mag is not calculated.")
    return(data)
  }
  data <- dplyr::mutate(tibble::as_tibble(data),
    acc_mag = sqrt(acceleration_raw_x^2 + acceleration_raw_y^2 + acceleration_raw_z^2) / scale)
  message("acc_mag added: median ", round(stats::median(data$acc_mag, na.rm = TRUE), 2),
          " g, ", sum(is.na(data$acc_mag)), " fixes without acceleration (NA).")
  # plausibility: most fixes are resting fixes, so the median should be about 1 g
  per_tag <- data |>
    dplyr::summarise(median_g = stats::median(acc_mag, na.rm = TRUE), .by = tag_local_identifier) |>
    dplyr::filter(!is.na(median_g), median_g < 0.5 | median_g > 2)
  if (nrow(per_tag) > 0) {
    warning("Median acc_mag far from 1 g for tags ", paste(per_tag$tag_local_identifier, collapse = ", "),
            ": their raw units per g probably differ from 'scale' (other manufacturer?). ",
            "Convert them separately or set their acc_mag to NA.", call. = FALSE)
  }
  data
}


#' Prepare the data for the HMM: thin, sort and split into segments
#'
#' @param data Data frame (all fixes).
#' @param min_time_lag_s Minimum time between the fixes used for the HMM
#' (see [thin_bursts()]).
#' @param max_gap_s Optional: tracks are split into separate segments at
#' gaps longer than this (seconds). `NULL` = no splitting.
#' @param value_limits Optional named list: plausible range per data stream,
#' e.g. `list(flight_height = c(-500, 3000))`. Values outside are set to NA
#' in this working copy only (extreme outliers make the model fail); the fix
#' still gets a state from the other data streams.
#' @param id Column with the individual.
#' @return Tibble with the thinned fixes and a column `hmm_segment`
#' (individual, plus a running number if the track is split).
prepare_hmm_data <- function(data, min_time_lag_s, max_gap_s = NULL, value_limits = NULL,
                             id = "individual_local_identifier") {
  hd <- thin_bursts(data, min_time_lag_s = min_time_lag_s, id = id) |>
    dplyr::arrange(.data[[id]], timestamp) |>
    dplyr::mutate(hmm_dt_s = as.numeric(difftime(timestamp, dplyr::lag(timestamp), units = "secs")),
                  .by = dplyr::all_of(id))
  if (is.null(max_gap_s)) {
    hd <- dplyr::mutate(hd, hmm_segment = .data[[id]])
  } else {
    hd <- dplyr::mutate(hd,
      hmm_segment = paste0(.data[[id]], "_", cumsum(is.na(hmm_dt_s) | hmm_dt_s > max_gap_s)),
      .by = dplyr::all_of(id))
    message("Tracks split at gaps > ", max_gap_s / 3600, " h: ",
            dplyr::n_distinct(hd$hmm_segment), " segments.")
  }
  for (s in intersect(names(value_limits), names(hd))) {
    outside <- !is.na(hd[[s]]) & (hd[[s]] < value_limits[[s]][1] | hd[[s]] > value_limits[[s]][2])
    hd[[s]][outside] <- NA
    message(s, ": ", sum(outside), " values outside ", value_limits[[s]][1], " to ",
            value_limits[[s]][2], " set to NA for the model.")
  }
  share_regular <- mean(abs(hd$hmm_dt_s - stats::median(hd$hmm_dt_s, na.rm = TRUE)) < 60, na.rm = TRUE)
  message("Time between fixes used for the HMM: median ",
          round(stats::median(hd$hmm_dt_s, na.rm = TRUE) / 60, 1), " min; ",
          round(100 * share_regular), " % of intervals within 1 min of the median.")
  hd
}


# ---- Model settings ---------------------------------------------------------------

#' Distributions and initial values for momentuHMM from the config
#'
#' @param streams Named list (see `hmm_init_values` in config.R): one element per
#' data stream with `dist` ("gamma" or "norm"), `mean` and `sd` (one value
#' per state), and for "gamma" optionally `zeromass` (probability of an
#' exact 0 in each state; needed if the stream contains zeros).
#' @param data Data that will be used; streams whose column is missing or
#' completely empty are dropped with a message.
#' @return list with `dist` and `Par0` in the format of `momentuHMM::fitHMM()`.
hmm_settings <- function(streams, data) {
  keep <- vapply(names(streams), function(s) s %in% names(data) && any(!is.na(data[[s]])), TRUE)
  if (any(!keep)) {
    message("Data stream(s) not available and therefore not used: ",
            paste(names(streams)[!keep], collapse = ", "))
  }
  streams <- streams[keep]
  if (length(streams) == 0) stop("No data stream available for the HMM.", call. = FALSE)
  dist <- lapply(streams, `[[`, "dist")
  Par0 <- lapply(streams, function(s) c(s$mean, s$sd, s$zeromass))
  list(dist = dist, Par0 = Par0)
}


# ---- Fitting ------------------------------------------------------------------------

#' Fit the HMM for one individual (internal helper)
#'
#' @param d data.frame of one individual with the columns of the data
#' streams and `hmm_segment`.
#' @param settings Result of [hmm_settings()].
#' @param state_names Names of the two states (first = resting).
#' @param check_stream Stream used for the safety check (the second state
#' must have the higher mean); `NULL` = no check.
#' @return list with `model`, `state` (character) and `p_state2`
#' (probability of the second state), or an `error` message.
fit_hmm_one <- function(d, settings, state_names = c("resting", "flying"),
                        check_stream = "ground_speed") {
  tryCatch({
    # per individual: drop streams without any value (e.g. a tag without
    # acceleration) and the zero-mass parameter if a stream has no exact zeros
    # (momentuHMM refuses zero-mass parameters then)
    for (s in names(settings$dist)) {
      if (all(is.na(d[[s]]))) {
        settings$dist[[s]] <- NULL
        settings$Par0[[s]] <- NULL
      } else if (settings$dist[[s]] == "gamma" && length(settings$Par0[[s]]) == 6 &&
                 !any(d[[s]] == 0, na.rm = TRUE)) {
        settings$Par0[[s]] <- settings$Par0[[s]][1:4]
      }
    }
    md <- data.frame(ID = d$hmm_segment, d[, names(settings$dist), drop = FALSE])
    hd <- momentuHMM::prepData(md, coordNames = NULL)
    utils::capture.output(suppressMessages(
      m <- momentuHMM::fitHMM(hd, nbStates = 2, dist = settings$dist, Par0 = settings$Par0,
                              stateNames = state_names)
    ))
    state <- momentuHMM::viterbi(m)
    p2 <- momentuHMM::stateProbs(m)[, 2]
    swapped <- FALSE
    # safety check: the second state ("flying") must have the higher mean
    # (e.g. ground speed); otherwise the model has swapped the labels
    if (!is.null(check_stream) && check_stream %in% names(settings$dist)) {
      mu <- m$mle[[check_stream]]["mean", ]
      if (mu[2] < mu[1]) {
        state <- 3L - state
        p2 <- 1 - p2
        swapped <- TRUE
      }
    }
    list(model = m, state = state_names[state], p_state2 = p2, swapped = swapped, error = NULL)
  }, error = function(e) list(error = conditionMessage(e)))
}


#' Fit a two-state HMM separately for every individual
#'
#' Each individual gets its own model, because individuals can differ (e.g.
#' in their typical flight height). Individuals are fitted in parallel if
#' `workers` > 1.
#'
#' @param hd Thinned data (see [prepare_hmm_data()]).
#' @param streams Data streams and initial values (`hmm_init_values` in config.R).
#' @param workers Number of individuals fitted at the same time.
#' @param min_fixes Individuals with fewer fixes are skipped.
#' @param id Column with the individual.
#' @return list with
#' - `states`: tibble with `id`, `timestamp`, `activity` and `p_flying`,
#' - `models`: one fitted momentuHMM model per individual,
#' - `summary`: tibble with the estimated mean of each stream and state.
fit_hmm <- function(hd, streams, workers = 1, min_fixes = 100,
                    id = "individual_local_identifier") {
  if (!requireNamespace("momentuHMM", quietly = TRUE)) {
    stop("Package 'momentuHMM' is needed: install.packages('momentuHMM')", call. = FALSE)
  }
  settings <- hmm_settings(streams, hd)
  ids <- unique(hd[[id]])
  n <- table(hd[[id]])
  too_few <- names(n)[n < min_fixes]
  if (length(too_few) > 0) {
    message("Skipped (fewer than ", min_fixes, " fixes): ", paste(too_few, collapse = ", "))
    ids <- setdiff(ids, too_few)
  }
  parts <- lapply(ids, function(i) as.data.frame(hd[hd[[id]] == i, ]))
  names(parts) <- ids

  t0 <- Sys.time()
  message("Fitting the HMM for ", length(ids), " individual(s) with ", workers, " worker(s) ...")
  if (workers > 1) {
    old_plan <- future::plan(future::multisession, workers = workers)
    on.exit(future::plan(old_plan), add = TRUE)
    fits <- future.apply::future_lapply(parts, fit_hmm_one, settings = settings, future.seed = TRUE)
  } else {
    fits <- lapply(parts, fit_hmm_one, settings = settings)
  }

  states <- list(); models <- list(); summ <- list()
  for (i in ids) {
    f <- fits[[i]]
    if (!is.null(f$error)) {
      message("  ", i, ": model FAILED (", f$error, "). Try other initial values (hmm_init_values).")
      next
    }
    if (f$swapped) warning(i, ": states were swapped (state 2 had the lower ", "mean); labels corrected.",
                           call. = FALSE)
    # plausibility: "resting" should be (almost) stationary
    if ("ground_speed" %in% names(f$model$mle) && f$model$mle$ground_speed["mean", 1] > 2) {
      warning(i, ": mean ground speed of the 'resting' state is ",
              round(f$model$mle$ground_speed["mean", 1], 1), " m/s. The states may separate slow ",
              "and fast flight (too few resting fixes?). Check this individual in the state plot.",
              call. = FALSE)
    }
    states[[i]] <- tibble::tibble(id = i, timestamp = parts[[i]]$timestamp,
                                  activity = f$state, p_flying = round(f$p_state2, 4))
    models[[i]] <- f$model
    for (s in intersect(names(settings$dist), names(f$model$mle))) {
      mu <- f$model$mle[[s]]["mean", ]
      summ[[length(summ) + 1]] <- tibble::tibble(individual = i, stream = s,
                                                 resting = mu[1], flying = mu[2])
    }
    message("  ", i, ": ", round(100 * mean(f$state == "flying"), 1), " % of fixes flying")
  }
  if (length(states) == 0) stop("The model failed for all individuals.", call. = FALSE)
  message("Done in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min.")
  states <- dplyr::rename(dplyr::bind_rows(states), dplyr::all_of(stats::setNames("id", id)))
  list(states = states, models = models, summary = dplyr::bind_rows(summ))
}


# ---- Back to all fixes ------------------------------------------------------------

#' Transfer the states from the thinned fixes to all fixes
#'
#' Fixes used in the HMM keep their own state. All other fixes (e.g. burst
#' fixes) get the state of the nearest HMM fix of the same individual in
#' time, if it is at most `max_dt_s` away. The matching is done with
#' `move2::mt_join_time()` (method "closest"); if two HMM fixes are equally
#' close, the earlier one is used.
#'
#' @param data Data frame with all fixes.
#' @param states `states` element of the result of [fit_hmm()].
#' @param max_dt_s Maximum time difference in seconds.
#' @param id Column with the individual.
#' @return `data` with the new columns `activity`, `p_flying` and
#' `activity_source` (`"hmm"` = fix used in the model, `"nearest fix"` =
#' transferred, `NA` = no state).
transfer_states <- function(data, states, max_dt_s, id = "individual_local_identifier") {
  data <- dplyr::select(tibble::as_tibble(data),
                        -dplyr::any_of(c("activity", "p_flying", "activity_source")))
  # all fixes as a move2 object (only the columns needed for the join)
  x <- as_move2(dplyr::mutate(data[c(id, "timestamp", "location_long", "location_lat")],
                              .row = dplyr::row_number()), id = id)
  y <- states |>
    dplyr::mutate(hmm_time = timestamp) |>
    dplyr::arrange(.data[[id]], timestamp)          # ties: the earlier HMM fix
  m <- move2::mt_join_time(x, y, method = "closest",
                           window = units::set_units(max_dt_s, "s"),
                           multiple = "first", on_reused_y = "ignore") |>
    sf::st_drop_geometry() |>
    dplyr::arrange(.row)
  data <- dplyr::mutate(data,
    activity = m$activity,
    p_flying = m$p_flying,
    activity_source = dplyr::case_when(
      is.na(m$activity) ~ NA_character_,
      m$hmm_time == m$timestamp ~ "hmm",
      .default = "nearest fix"
    ))
  message("States: ", sum(data$activity_source == "hmm", na.rm = TRUE), " fixes from the model, ",
          sum(data$activity_source == "nearest fix", na.rm = TRUE), " transferred from the nearest fix, ",
          sum(is.na(data$activity)), " without state.")
  data
}


# ---- Plots ----------------------------------------------------------------------------

#' Data of the HMM streams in long format (internal helper)
hmm_long <- function(data, streams, limits) {
  streams <- names(streams)[names(streams) %in% names(data)]
  out <- dplyr::bind_rows(lapply(streams, function(s) {
    v <- data[[s]]
    keep <- !is.na(v)
    if (!is.null(limits[[s]])) keep <- keep & v >= limits[[s]][1] & v <= limits[[s]][2]
    tibble::tibble(stream = s, value = v[keep],
                   activity = if ("activity" %in% names(data)) data$activity[keep] else NA)
  }))
  dplyr::mutate(out, stream = factor(stream, levels = streams))
}


#' Histograms of the data streams with the initial values
#'
#' Helps to choose the initial values (`hmm_init_values` in config.R): the
#' dashed lines show the initial means of the two states; they should lie
#' roughly in the centre of the "resting" and "flying" part of each
#' distribution.
#'
#' @param data Thinned data (see [prepare_hmm_data()]).
#' @param streams `hmm_init_values` from config.R.
#' @param limits Named list with the range shown per stream (values outside
#' are not shown; this does not affect the model).
#' @return A ggplot.
plot_hmm_initial <- function(data, streams, limits = list()) {
  d <- hmm_long(data, streams, limits)
  init <- dplyr::bind_rows(lapply(names(streams), function(s) {
    tibble::tibble(stream = s, state = c("resting", "flying"), mean = streams[[s]]$mean)
  })) |>
    dplyr::filter(stream %in% levels(d$stream)) |>
    dplyr::mutate(stream = factor(stream, levels = levels(d$stream)))
  ggplot2::ggplot(d, ggplot2::aes(value)) +
    ggplot2::geom_histogram(bins = 60, fill = "grey60") +
    ggplot2::geom_vline(data = init, ggplot2::aes(xintercept = mean, colour = state),
                        linetype = "dashed", linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = c(resting = "darkorange", flying = "steelblue")) +
    ggplot2::facet_wrap(~ stream, scales = "free", ncol = 1) +
    ggplot2::labs(x = NULL, y = "number of fixes", colour = "initial mean") +
    ggplot2::theme_bw()
}


#' Histograms of the data streams by estimated state
#'
#' @param data Data with the column `activity` (see [transfer_states()]).
#' @param streams `hmm_init_values` from config.R.
#' @param limits As in [plot_hmm_initial()].
#' @return A ggplot.
plot_hmm_states <- function(data, streams, limits = list()) {
  d <- hmm_long(dplyr::filter(data, !is.na(activity)), streams, limits)
  ggplot2::ggplot(d, ggplot2::aes(value, fill = activity)) +
    ggplot2::geom_histogram(bins = 60, position = "identity", alpha = 0.6) +
    ggplot2::scale_fill_manual(values = c(resting = "darkorange", flying = "steelblue")) +
    ggplot2::facet_wrap(~ stream, scales = "free", ncol = 1) +
    ggplot2::labs(x = NULL, y = "number of fixes", fill = "state") +
    ggplot2::theme_bw()
}
