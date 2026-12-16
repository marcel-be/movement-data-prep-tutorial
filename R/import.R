# =============================================================================
# import.R – read tracking data and bring them into the standard schema
# =============================================================================
# All later chapters expect the same column names (the "standard schema",
# see chapter 0). The functions in this file read the raw data – either
# directly from Movebank or from a CSV file – and rename the columns.


#' Standard column names expected by the tutorial
#'
#' `required` columns must be present after mapping; `optional` columns are
#' used by later chapters if available (e.g. barometric height for chapter 6,
#' acceleration for chapter 8).
standard_columns <- list(
  required = c(
    "individual_local_identifier",
    "tag_local_identifier",
    "timestamp",
    "location_long",
    "location_lat"
  ),
  optional = c(
    "ground_speed",
    "height_above_msl",
    "height_above_ellipsoid",
    "bar_barometric_height",
    "bar_barometric_pressure",
    "acceleration_raw_x",
    "acceleration_raw_y",
    "acceleration_raw_z"
  )
)


#' Other names under which standard columns appear
#'
#' The same variable is not always called the same, even within Movebank:
#' the CSV export writes `bar:barometric-height`, the download interface
#' `barometric_height`; some studies use `height_above_mean_sea_level`
#' instead of `height_above_msl`. Names on the right are renamed to the
#' standard name on the left (only if the standard column does not exist yet).
column_aliases <- c(
  bar_barometric_height   = "barometric_height",
  bar_barometric_pressure = "barometric_pressure",
  height_above_msl        = "height_above_mean_sea_level"
)


#' Rename known alternative column names to the standard names
#'
#' @param data A data frame with cleaned column names.
#' @param aliases Named character vector, see [column_aliases].
#' @return The data with renamed columns.
apply_column_aliases <- function(data, aliases = column_aliases) {
  use <- aliases %in% names(data) & !names(aliases) %in% names(data)
  if (any(use)) {
    data <- dplyr::rename(data, dplyr::all_of(aliases[use]))
    message("Renamed to standard name: ",
            paste(aliases[use], "->", names(aliases)[use], collapse = ", "))
  }
  data
}


#' Clean column names the way Movebank / move2 do
#'
#' Turns names such as `"individual-local-identifier"` or
#' `"bar:barometric-height"` into `"individual_local_identifier"` and
#' `"bar_barometric_height"`: lower case, and every `-`, `:`, `.` or space
#' replaced by `_`.
#'
#' @param x Character vector of column names.
#' @return Cleaned character vector.
clean_column_names <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[-:. ]+", "_", x)
  gsub("_+", "_", x)
}


#' Rename user columns to the standard schema
#'
#' @param data A data frame whose names have already been cleaned
#' with [clean_column_names()].
#' @param column_map Named character vector: `standard_name = "your_name"`
#' (same order as in `dplyr::rename()`). Your names may be given in the
#' original or in the cleaned spelling. Entries where both are identical are
#' allowed and simply do nothing. If a column for a REQUIRED standard name
#' is missing, the function stops; missing OPTIONAL columns (e.g. a
#' barometer your tags do not have) are skipped with a message.
#' @return The data (tibble) with renamed columns.
apply_column_mapping <- function(data, column_map) {
  data <- tibble::as_tibble(data)
  if (length(column_map) == 0) return(data)
  user_names <- clean_column_names(unname(column_map))
  std_names  <- names(column_map)

  missing <- !user_names %in% names(data) & !std_names %in% names(data)
  missing_req <- missing & std_names %in% standard_columns$required
  if (any(missing_req)) {
    stop("These required columns from 'column_map' (config.R) are not in your data: ",
         paste(unname(column_map)[missing_req], collapse = ", "),
         "\nAvailable columns: ", paste(names(data), collapse = ", "),
         call. = FALSE)
  }
  if (any(missing)) {
    message("Not in your data (optional, skipped): ",
            paste(unname(column_map)[missing], collapse = ", "))
  }
  # columns that already carry the standard name need no renaming
  keep <- user_names %in% names(data)
  user_names <- user_names[keep]
  std_names  <- std_names[keep]
  if (length(user_names) == 0) return(data)
  to_rename <- user_names != std_names
  if (any(to_rename)) {
    clash <- std_names[to_rename] %in% setdiff(names(data), user_names[to_rename])
    if (any(clash)) {
      stop("Cannot rename: the data already contain a column called ",
           paste(std_names[to_rename][clash], collapse = ", "), call. = FALSE)
    }
    data <- dplyr::rename(data, dplyr::all_of(
      stats::setNames(user_names[to_rename], std_names[to_rename])))
    message("Renamed ", sum(to_rename), " column(s): ",
            paste(user_names[to_rename], "->", std_names[to_rename], collapse = ", "))
  } else {
    message("After cleaning, the column names already match the standard schema – nothing renamed.")
  }
  data
}


#' Make sure the timestamp is POSIXct in UTC
#'
#' @param x Timestamp vector (POSIXct or character).
#' @param tz Time zone in which character timestamps are recorded
#' (Movebank: always `"UTC"`).
#' @param format Optional format string for character timestamps
#' (e.g. `"%d.%m.%Y %H:%M:%S"`); `NULL` tries the ISO format
#' `"YYYY-mm-dd HH:MM:SS"` (with or without fractional seconds).
#' @return POSIXct vector with time zone UTC.
as_utc <- function(x, tz = "UTC", format = NULL) {
  if (!inherits(x, "POSIXct")) {
    x <- if (is.null(format)) {
      as.POSIXct(as.character(x), tz = tz,
                 tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS",
                                "%Y/%m/%d %H:%M:%OS", "%Y-%m-%d"))
    } else {
      as.POSIXct(as.character(x), tz = tz, format = format)
    }
  }
  attr(x, "tzone") <- "UTC"   # same instant, displayed in UTC
  x
}


#' Check that data follow the standard schema
#'
#' Stops with an informative error if required columns are missing and lists
#' which optional columns are available.
#'
#' @param data Data in the standard schema.
#' @return `TRUE` (invisibly) if all required columns are present.
check_standard_schema <- function(data) {
  req <- standard_columns$required
  opt <- standard_columns$optional
  miss <- setdiff(req, names(data))
  if (length(miss) > 0) {
    stop("Required column(s) missing: ", paste(miss, collapse = ", "),
         "\nAdd them to 'column_map' in config.R.", call. = FALSE)
  }
  if (!inherits(data$timestamp, "POSIXct")) {
    stop("'timestamp' must be a date-time (POSIXct). Use as_utc().", call. = FALSE)
  }
  have_opt <- intersect(opt, names(data))
  # share of rows with a value: a column may exist but be filled only for
  # some tags (e.g. studies with tags of several manufacturers)
  filled <- vapply(have_opt, function(col) mean(!is.na(data[[col]])), numeric(1))
  message("All required columns present.\nOptional columns available (% of rows with a value): ",
          if (length(have_opt)) paste0(have_opt, " (", round(100 * filled), " %)",
                                       collapse = ", ") else "none",
          if (length(setdiff(opt, have_opt)))
            paste0("\nOptional columns NOT available: ",
                   paste(setdiff(opt, have_opt), collapse = ", ")) else "")
  invisible(TRUE)
}


#' Read a tracking-data CSV file and convert it to the standard schema
#'
#' Reads the file with `data.table::fread()`, cleans the column names, applies
#' the column mapping from `config.R`, converts the timestamp to UTC and sorts
#' the data by individual and time.
#'
#' @param file Path to the CSV file (e.g. a Movebank export).
#' @param column_map Named character vector, see [apply_column_mapping()].
#' @param tz Time zone of the timestamps in the file (Movebank: `"UTC"`).
#' @param timestamp_format Optional format of the timestamp, see [as_utc()].
#' @return A tibble in the standard schema.
read_tracking_csv <- function(file, column_map, tz = "UTC", timestamp_format = NULL) {
  if (!file.exists(file)) stop("File not found: ", file, call. = FALSE)
  # fread() reads large files much faster than read.csv()
  data <- data.table::fread(file, showProgress = FALSE, data.table = FALSE)
  names(data) <- clean_column_names(names(data))
  data <- apply_column_mapping(data, column_map)
  data <- apply_column_aliases(data)
  data <- data |>
    dplyr::mutate(
      timestamp = as_utc(timestamp, tz = tz, format = timestamp_format),
      individual_local_identifier = as.character(individual_local_identifier),
      tag_local_identifier = as.character(tag_local_identifier)
    ) |>
    dplyr::arrange(individual_local_identifier, timestamp)
  message("Read ", format(nrow(data), big.mark = ","), " rows and ",
          ncol(data), " columns from ", basename(file), ".")
  data
}


#' Run a function again if it fails (e.g. Movebank server busy)
#'
#' Movebank sometimes answers with "server overloaded" or a time-out. This
#' helper simply tries again after a pause that gets longer with every try.
#'
#' @param f Function without arguments that does the actual work.
#' @param what Short description used in the messages.
#' @param retries Number of attempts.
#' @param wait_s Pause before the 2nd attempt in seconds (doubled each time).
#' @return The result of `f()`.
with_retries <- function(f, what, retries = 4, wait_s = 30) {
  for (i in seq_len(retries)) {
    res <- tryCatch(f(), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    msg <- conditionMessage(res)
    if (i == retries) {
      stop("Giving up on ", what, " after ", retries, " attempts. Last error:\n",
           msg, "\nThe Movebank server may be busy - simply run the code again later; ",
           "parts that were already downloaded are kept.", call. = FALSE)
    }
    pause <- wait_s * 2^(i - 1)
    message("  Attempt ", i, " failed (", substr(gsub("\\s+", " ", msg), 1, 120),
            "). Retrying in ", pause, " s ...")
    Sys.sleep(pause)
  }
}


#' Download GPS data of a Movebank study, individual by individual
#'
#' Downloads the GPS fixes of a Movebank study with `move2` and returns a plain
#' tibble in the standard schema (same structure as [read_tracking_csv()]).
#' You need a Movebank account, download permission for the study and your
#' login stored with `move2::movebank_store_credentials()` (see chapter 1).
#'
#' To keep downloads of large studies small and robust, the function
#' - downloads only the selected individuals, time window and columns,
#' - downloads one individual at a time and saves each one as an `.rds` file
#' in `cache_dir`. If the connection breaks, running the function again
#' continues where it stopped; later runs read the saved files instead of
#' downloading again (unless `refresh = TRUE`),
#' - tries again automatically if the Movebank server is busy.
#'
#' Fixes that are not assigned to an animal in Movebank (no deployment) are
#' not downloaded. Fixes flagged as outliers in Movebank are kept here and
#' removed (or not) in chapter 2, depending on `use_movebank_outlier_flags`.
#'
#' @param study_id Movebank study ID (number shown on the study page).
#' @param individuals Character vector of animal names
#' (`individual_local_identifier`) to download; `NULL` = all animals.
#' @param start,end Optional time window, e.g. `"2018-01-01"` (UTC);
#' `NULL` = no limit.
#' @param attributes Columns to download (Movebank names with underscores).
#' Names that do not exist in the study are skipped. `"all"` = every column.
#' @param sensor Sensor type (default `"gps"`).
#' @param column_map Named character vector, see [apply_column_mapping()].
#' Usually not needed for Movebank data (`character(0)`).
#' @param cache_dir Folder for the downloaded files (one per individual).
#' Note: the files are re-used as long as they exist. If you change
#' `start`, `end` or `attributes`, set `refresh = TRUE` once.
#' @param refresh `TRUE` = download again even if files exist in `cache_dir`.
#' @return A tibble in the standard schema.
download_movebank_study <- function(study_id, individuals = NULL,
                                    start = NULL, end = NULL,
                                    attributes = "all", sensor = "gps",
                                    column_map = character(0),
                                    cache_dir = file.path("data/raw",
                                                          paste0("movebank_", study_id)),
                                    refresh = FALSE) {
  if (!requireNamespace("move2", quietly = TRUE)) {
    stop("Package 'move2' is needed: install.packages('move2')", call. = FALSE)
  }
  if (is.na(study_id)) stop("Set 'movebank_study_id' in config.R.", call. = FALSE)
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  if (!is.null(start)) start <- as_utc(start)
  if (!is.null(end))   end   <- as_utc(end)

  # 1. Which animals and which columns does the study have? -------------------
  deployments <- with_retries(
    function() tibble::as_tibble(
      sf::st_drop_geometry(move2::movebank_download_deployment(study_id))),
    "the list of animals")
  deployments <- deployments |>
    dplyr::select(dplyr::any_of(c("deployment_id", "individual_local_identifier",
                                  "tag_local_identifier"))) |>
    dplyr::distinct() |>
    dplyr::mutate(individual_local_identifier = as.character(individual_local_identifier),
                  tag_local_identifier        = as.character(tag_local_identifier))
  all_ind <- sort(unique(deployments$individual_local_identifier))
  if (is.null(individuals)) {
    individuals <- all_ind
  } else {
    unknown <- setdiff(individuals, all_ind)
    if (length(unknown)) {
      warning("Not found in the study (check spelling): ",
              paste(unknown, collapse = ", "), call. = FALSE)
    }
    individuals <- intersect(individuals, all_ind)
  }
  if (length(individuals) == 0) stop("No individuals to download.", call. = FALSE)

  if (!identical(attributes, "all")) {
    available <- with_retries(
      function() move2::movebank_retrieve("study_attribute", study_id = study_id,
                                          sensor_type_id = sensor)$short_name,
      "the list of columns")
    available <- c(available, "visible")   # outlier flag, always available
    # animal and tag IDs are added from the deployment table below
    attributes <- setdiff(attributes, c("individual_local_identifier",
                                        "tag_local_identifier"))
    # The download interface sometimes uses other names than the CSV export,
    # e.g. "barometric_height" instead of "bar_barometric_height".
    # Translate and rename back after the download.
    # Known alternative names (column_aliases) are tried first, then the name
    # without its prefix.
    alias <- unname(column_aliases[attributes])
    without_prefix <- ifelse(!is.na(alias) & alias %in% available, alias,
                             sub("^[a-z]+_", "", attributes))
    use_short <- !attributes %in% available & without_prefix %in% available
    rename_back <- stats::setNames(attributes[use_short], without_prefix[use_short])
    attributes[use_short] <- without_prefix[use_short]
    skipped <- setdiff(attributes, available)
    if (length(skipped)) {
      message("Not available in this study (skipped): ", paste(skipped, collapse = ", "))
    }
    attributes <- unique(c("deployment_id", "timestamp", "location_long",
                           "location_lat", intersect(attributes, available)))
  } else {
    rename_back <- character(0)
  }
  message("Study ", study_id, ": ", length(individuals), " of ", length(all_ind),
          " individual(s) selected. Files are saved in ", cache_dir, "/")

  # 2. Download each individual (or read it from cache_dir) -------------------
  parts <- vector("list", length(individuals))
  for (k in seq_along(individuals)) {
    id <- individuals[k]
    cache_file <- file.path(cache_dir, paste0(gsub("[^A-Za-z0-9_-]", "_", id), ".rds"))
    if (file.exists(cache_file) && !refresh) {
      parts[[k]] <- tibble::as_tibble(readRDS(cache_file))
      message("[", k, "/", length(individuals), "] ", id, ": read from ",
              basename(cache_file), " (", format(nrow(parts[[k]]), big.mark = ","), " rows)")
      next
    }
    message("[", k, "/", length(individuals), "] ", id, ": downloading ...")
    args <- list(entity_type = "event", study_id = study_id,
                 sensor_type_id = sensor, individual_local_identifier = id,
                 attributes = attributes)
    if (!is.null(start)) args$timestamp_start <- start
    if (!is.null(end))   args$timestamp_end   <- end
    ev <- with_retries(function() do.call(move2::movebank_retrieve, args),
                       paste("individual", id))
    # move2 stores some values with units (e.g. m/s); keep the plain numbers
    ev <- tibble::as_tibble(ev) |>
      dplyr::mutate(dplyr::across(dplyr::where(function(x) inherits(x, "units")), as.numeric)) |>
      dplyr::filter(!is.na(deployment_id))
    saveRDS(ev, cache_file)
    parts[[k]] <- ev
    message("    ", format(nrow(ev), big.mark = ","), " rows saved to ", basename(cache_file))
  }

  # 3. Combine and bring into the standard schema -----------------------------
  data <- dplyr::bind_rows(parts)
  names(data) <- clean_column_names(names(data))
  if (length(rename_back)) {
    data <- dplyr::rename(data, dplyr::any_of(
      stats::setNames(names(rename_back), unname(rename_back))))
  }
  data <- apply_column_aliases(data)   # e.g. when attributes = "all"
  data <- data |>
    dplyr::select(-dplyr::any_of(c("individual_local_identifier", "tag_local_identifier"))) |>
    dplyr::left_join(deployments, by = "deployment_id")
  data <- apply_column_mapping(data, column_map)
  data <- data |>
    dplyr::mutate(timestamp = as_utc(timestamp)) |>
    dplyr::arrange(individual_local_identifier, timestamp)
  message("Movebank data: ", format(nrow(data), big.mark = ","), " rows, ",
          dplyr::n_distinct(data$individual_local_identifier), " individual(s).")
  data
}
