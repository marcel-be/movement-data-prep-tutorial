# =============================================================================
# move2_bridge.R – convert between the tables of this tutorial and move2
# =============================================================================
# The chapters work with plain tables (tibbles, one row per fix, coordinates
# in the columns location_long / location_lat). The R package move2 and the
# MoveApps platform use "move2" objects: the same table, but the coordinates
# are stored as a point geometry (an sf object), the object knows which
# column holds the animal and which the time, and information on the animals
# is kept in a separate table (one row per animal, see move2::mt_track_data()).
# The two functions below convert in both directions, so that data can be
# passed between this tutorial, move2 and MoveApps at any chapter boundary.


#' Convert a table of fixes into a move2 object
#'
#' @param data Data frame in the standard schema (see chapter 0).
#' @param track_data Optional table with one row per animal (e.g. the table
#' of individuals of chapter 9). It must contain the column given in `id`.
#' Its other columns are stored as track data of the move2 object and removed
#' from the fixes, if they are also there.
#' @param id Column with the animal ID (becomes the track ID).
#' @return A move2 object (coordinates as point geometry in WGS84,
#' EPSG:4326). Fixes without coordinates get an empty point.
as_move2 <- function(data, track_data = NULL, id = "individual_local_identifier") {
  if (!requireNamespace("move2", quietly = TRUE)) {
    stop("Package 'move2' is needed: install.packages('move2')", call. = FALSE)
  }
  data <- tibble::as_tibble(data)
  if (!is.null(track_data)) {
    track_data <- tibble::as_tibble(track_data)
    if (!id %in% names(track_data)) {
      stop("'track_data' needs the column ", id, ".", call. = FALSE)
    }
    # information on the animals is kept once per animal, not with every fix
    data <- dplyr::select(data, -dplyr::any_of(setdiff(names(track_data), id)))
  }
  x <- move2::mt_as_move2(data,
                          coords = c("location_long", "location_lat"),
                          na.fail = FALSE,
                          crs = 4326,
                          time_column = "timestamp",
                          track_id_column = id)
  if (!is.null(track_data)) {
    track_data <- dplyr::filter(track_data, .data[[id]] %in% unique(data[[id]]))
    x <- move2::mt_set_track_data(x, dplyr::left_join(move2::mt_track_data(x),
                                                       track_data, by = id))
  }
  x
}


#' Convert a move2 object into a table in the standard schema
#'
#' Use this to continue with the chapters of this tutorial after working
#' with move2 or MoveApps (e.g. with an .rds file saved from a MoveApps
#' workflow). The coordinates are written to `location_long` and
#' `location_lat` (WGS84), the time column is called `timestamp`, values with
#' units (e.g. ground speed in m/s) become plain numbers, and the track data
#' (information on the animals) are added to every fix.
#'
#' @param x A move2 object.
#' @return A tibble, sorted by animal and time. If the track ID column is not
#' `individual_local_identifier` (e.g. a deployment ID), a column
#' `individual_local_identifier` is added from the track ID if it is missing.
from_move2 <- function(x) {
  if (!inherits(x, "move2")) stop("'x' is not a move2 object.", call. = FALSE)
  # column names are cleaned as in read_tracking_csv() (e.g. "location-long")
  id_col   <- clean_column_names(move2::mt_track_id_column(x))
  time_col <- clean_column_names(move2::mt_time_column(x))
  if (!isTRUE(sf::st_is_longlat(x))) x <- sf::st_transform(x, 4326)

  # coordinates (empty points -> NA)
  empty <- sf::st_is_empty(x)
  lon <- lat <- rep(NA_real_, nrow(x))
  xy <- sf::st_coordinates(x[!empty, ])
  lon[!empty] <- xy[, "X"]
  lat[!empty] <- xy[, "Y"]

  is_units <- function(v) inherits(v, "units")
  events <- tibble::as_tibble(sf::st_drop_geometry(x))
  names(events) <- clean_column_names(names(events))
  events <- events |>
    dplyr::select(-dplyr::any_of(c("location_long", "location_lat"))) |>
    dplyr::mutate(location_long = lon, location_lat = lat,
                  dplyr::across(dplyr::where(is_units), as.numeric))

  # information on the animals: add the columns that the fixes do not have yet
  tracks <- tibble::as_tibble(move2::mt_track_data(x))
  names(tracks) <- clean_column_names(names(tracks))
  tracks <- tracks |>
    dplyr::mutate(dplyr::across(dplyr::where(is_units), as.numeric)) |>
    dplyr::select(dplyr::where(function(v) !is.list(v)))
  new_cols <- setdiff(names(tracks), names(events))
  if (length(new_cols) > 0) {
    events <- dplyr::left_join(events, dplyr::select(tracks, dplyr::all_of(c(id_col, new_cols))),
                               by = id_col)
  }

  if (time_col != "timestamp") events <- dplyr::rename(events, timestamp = dplyr::all_of(time_col))
  if (!"individual_local_identifier" %in% names(events)) {
    events$individual_local_identifier <- events[[id_col]]
  }
  events <- apply_column_aliases(events)
  events |>
    dplyr::mutate(
      timestamp = as_utc(timestamp),
      dplyr::across(dplyr::any_of(c("individual_local_identifier", "tag_local_identifier")),
                    as.character)
    ) |>
    dplyr::arrange(individual_local_identifier, timestamp)
}
