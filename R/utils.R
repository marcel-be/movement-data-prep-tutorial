# =============================================================================
# utils.R – small helper functions used by several chapters
# =============================================================================
# These helpers are not specific to one processing step. They print messages,
# keep a log of how many rows each filter removed and compute distances.


#' Load all function files of the tutorial
#'
#' Sources every `.R` file in the folder `R/`. Called at the start of each
#' chapter (after `source("config.R")`).
#'
#' @param dir Folder that contains the function files (default `"R"`).
#' @return Nothing; the functions are created in the global environment.
load_tutorial_functions <- function(dir = "R") {
  files <- list.files(dir, pattern = "\\.[Rr]$", full.names = TRUE)
  for (f in files) source(f)
  invisible(files)
}


#' Print a short message about one processing step
#'
#' @param step Name of the step (e.g. "Speed filter").
#' @param n_before Number of rows before the step.
#' @param n_after Number of rows after the step.
#' @return Nothing (prints a message).
msg_step <- function(step, n_before, n_after) {
  removed <- n_before - n_after
  share <- if (n_before > 0) 100 * removed / n_before else 0
  message(sprintf("%-32s %10s rows removed (%5.2f %%), %s rows left",
                  paste0(step, ":"),
                  format(removed, big.mark = ","),
                  share,
                  format(n_after, big.mark = ",")))
}


#' Add one entry to the filter log
#'
#' The filter log is a small table that records how many rows are left after
#' each processing step. At the end of a chapter it shows at a glance how much
#' data each step removed.
#'
#' @param log The existing log (a data.frame) or `NULL` to start a new one.
#' @param step Name of the step that has just been run.
#' @param data The data *after* the step.
#' @return The log with one additional row. Columns: `step`, `rows_left`,
#' `rows_removed`, `percent_removed` (relative to the previous step).
log_step <- function(log, step, data) {
  n <- nrow(data)
  if (is.null(log) || nrow(log) == 0) {
    return(data.frame(step = step, rows_left = n,
                      rows_removed = 0L, percent_removed = 0))
  }
  n_prev <- log$rows_left[nrow(log)]
  rbind(log, data.frame(step = step,
                        rows_left = n,
                        rows_removed = n_prev - n,
                        percent_removed = round(100 * (n_prev - n) / n_prev, 2)))
}


#' Great-circle distance between two sets of coordinates (haversine formula)
#'
#' Computes the distance in metres between points given in decimal degrees
#' (WGS84). Vectorised: all arguments can be vectors of the same length.
#' Accurate to well below 1 % – more than enough for speed filtering.
#' The default Earth radius is the one used by `sf` / `s2` and therefore by
#' `move2::mt_distance()` and `move2::mt_speed()`, so distances and speeds
#' agree with those of `move2`.
#'
#' @param lon1,lat1 Longitude and latitude of the first point(s).
#' @param lon2,lat2 Longitude and latitude of the second point(s).
#' @param r Earth radius in metres (default 6,371,010 m, as in `s2`).
#' @return Distance in metres (numeric vector).
haversine_m <- function(lon1, lat1, lon2, lat2, r = 6371010) {
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 + cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}


#' Check that the example data (or your own input files) are in place
#'
#' @param files Character vector of file paths that should exist.
#' @return A data.frame with the file name, whether it exists and its size in MB
#' (invisibly). Prints a message for missing files.
check_input_files <- function(files) {
  out <- data.frame(file = files,
                    exists = file.exists(files),
                    size_mb = round(file.size(files) / 1e6, 1))
  if (any(!out$exists)) {
    message("Missing file(s):\n  ", paste(out$file[!out$exists], collapse = "\n  "),
            "\nSee chapter 1 ('Getting the example data').")
  } else {
    message("All ", length(files), " files found.")
  }
  out
}
