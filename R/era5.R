# =============================================================================
# era5.R – download ERA5 weather data and annotate the fixes with them
# =============================================================================
# ERA5 is the global weather reanalysis of the European Centre for
# Medium-Range Weather Forecasts (ECMWF): hourly values on a 0.25° grid
# (about 28 x 18 km in Central Europe) from 1940 until a few days ago.
#
# Files are stored as one NetCDF file per variable and year:
# ERA5_<file_name>_<year>.nc, e.g. ERA5_sl_wind_u_10m_2018.nc
# This is the format downloaded by download_era5() and the format of the
# files of the original red-kite project, so existing files can be re-used.
# Optionally (argument `months` of download_era5()), one file per variable and
# month is downloaded, each with its own area:
# ERA5_<file_name>_<year>_<month>.nc, e.g. ERA5_sl_wind_u_10m_2018_03.nc


# ---- Download ------------------------------------------------------------------

#' Area of the ERA5 request derived from the bounding box
#'
#' The Climate Data Store (CDS) expects the area as north, west, south, east
#' in degrees. The box is enlarged to the next 0.25° grid line, so that the
#' outermost grid points lie outside the bounding box.
#'
#' @param bb An `sf` bbox in EPSG:4326 (see [get_bbox()]).
#' @param res Grid resolution in degrees (ERA5: 0.25).
#' @return Numeric vector `c(N, W, S, E)`.
era5_area <- function(bb, res = 0.25) {
  c(N = ceiling(bb[["ymax"]] / res) * res, W = floor(bb[["xmin"]] / res) * res,
    S = floor(bb[["ymin"]] / res) * res,   E = ceiling(bb[["xmax"]] / res) * res)
}


#' Path of the ERA5 file for one variable and year (or month)
#'
#' @param dir Folder with the ERA5 files.
#' @param file_name Short name of the variable, e.g. `"sl_wind_u_10m"`.
#' @param year Year (number).
#' @param month Optional month (1–12) for monthly files; `NULL` or `NA` =
#' yearly file.
#' @return File path.
era5_file <- function(dir, file_name, year, month = NULL) {
  period <- if (is.null(month)) {
    year
  } else {
    ifelse(is.na(month), year, sprintf("%s_%02d", year, as.integer(month)))
  }
  file.path(dir, paste0("ERA5_", file_name, "_", period, ".nc"))
}


#' Area of the ERA5 request for every month with fixes
#'
#' For monthly downloads (optional): one area per month, around the fixes of
#' that month plus a buffer (see [get_bbox()] and [era5_area()]). Worth it if
#' the animals move far during the year (e.g. migratory birds), so that not
#' the whole range has to be downloaded for every month.
#'
#' @param data Data frame with `timestamp`, `location_long`, `location_lat`.
#' @param buffer_km Buffer around the fixes of each month in km.
#' @return Data frame with one row per month: `year`, `month`, `N`, `W`, `S`,
#' `E`.
era5_months <- function(data, buffer_km = 30) {
  data <- dplyr::mutate(data,
                        year  = as.integer(format(timestamp, "%Y", tz = "UTC")),
                        month = as.integer(format(timestamp, "%m", tz = "UTC")))
  out <- dplyr::group_by(data, year, month) |>
    dplyr::group_modify(~ dplyr::as_tibble(as.list(
      era5_area(suppressMessages(get_bbox(.x, buffer_km = buffer_km)))))) |>
    dplyr::ungroup() |>
    as.data.frame()
  message(nrow(out), " months with fixes.")
  out
}


#' Download ERA5 data from the Copernicus Climate Data Store
#'
#' Downloads one file per variable and year (all hours of the year) for the
#' given area. Files that already exist are skipped, so the function can
#' simply be run again after an interruption. Needs a CDS account and the
#' personal access token stored with `ecmwfr::wf_set_key()` (chapter 1), and
#' the licences of both ERA5 data sets must have been accepted on the CDS
#' website.
#'
#' @param variables data.frame with the columns `file_name`, `variable` and
#' `pressure_level` (`NA` for single-level variables), see `config.R`.
#' @param years Years to download, e.g. `2018:2020`.
#' @param area Area as `c(N, W, S, E)`, see [era5_area()].
#' @param dir Folder for the files (created if needed).
#' @param months Optional: table from [era5_months()]. Then one file per
#' variable and month is downloaded, each with the area of its month, and
#' `years` and `area` are not used.
#' @param retries How often a failed request is repeated (with a 5-min pause).
#' @return data.frame with one row per file and whether it is available
#' (invisibly).
download_era5 <- function(variables, years = NULL, area = NULL, dir, months = NULL,
                          retries = 2) {
  if (!requireNamespace("ecmwfr", quietly = TRUE)) {
    stop("Package 'ecmwfr' is needed: install.packages('ecmwfr')", call. = FALSE)
  }
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  periods <- if (is.null(months)) {
    data.frame(year = years, month = NA, N = area[["N"]], W = area[["W"]],
               S = area[["S"]], E = area[["E"]])
  } else {
    months
  }
  jobs <- merge(periods, variables, by = NULL)
  jobs$file <- era5_file(dir, jobs$file_name, jobs$year, jobs$month)
  message(nrow(jobs), " files needed, ", sum(file.exists(jobs$file)), " already there.",
          if (is.null(months)) paste0(" Area (N, W, S, E): ", paste(area, collapse = ", ")))

  for (attempt in seq_len(retries + 1)) {
    todo <- which(!file.exists(jobs$file))
    if (length(todo) == 0) break
    if (attempt > 1) {
      message("Retrying ", length(todo), " failed download(s) in 5 minutes ...")
      Sys.sleep(300)
    }
    for (j in todo) {
      pl <- jobs$pressure_level[j]
      request <- list(
        dataset_short_name = if (is.na(pl)) "reanalysis-era5-single-levels"
                             else "reanalysis-era5-pressure-levels",
        product_type    = "reanalysis",
        variable        = jobs$variable[j],
        year            = as.character(jobs$year[j]),
        month           = if (is.na(jobs$month[j])) sprintf("%02d", 1:12)
                          else sprintf("%02d", as.integer(jobs$month[j])),
        day             = sprintf("%02d", 1:31),   # days that do not exist are ignored
        time            = sprintf("%02d:00", 0:23),
        data_format     = "netcdf",
        download_format = "unarchived",
        area            = unname(unlist(jobs[j, c("N", "W", "S", "E")])),
        target          = basename(jobs$file[j])
      )
      if (!is.na(pl)) request$pressure_level <- as.character(pl)
      message("[", j, "/", nrow(jobs), "] requesting ", basename(jobs$file[j]),
              " (the CDS queue can take minutes to hours) ...")
      ok <- tryCatch({
        ecmwfr::wf_request(request, transfer = TRUE, path = dir,
                           time_out = 6 * 3600, verbose = FALSE)
        TRUE
      }, error = function(e) {
        message("  failed: ", conditionMessage(e))
        FALSE
      })
      if (ok) message("  saved ", basename(jobs$file[j]))
    }
  }
  jobs$available <- file.exists(jobs$file)
  if (any(!jobs$available)) {
    warning(sum(!jobs$available), " file(s) could not be downloaded; run the ",
            "function again later.", call. = FALSE)
  }
  invisible(jobs[, c("file_name", "year", "month", "file", "available")])
}


#' Check which ERA5 files are available
#'
#' @param variables,years,dir,months See [download_era5()].
#' @return data.frame with one row per variable and year (or month), whether
#' the file exists and its size in MB.
check_era5_files <- function(variables, years = NULL, dir, months = NULL) {
  periods <- if (is.null(months)) data.frame(year = years, month = NA) else months[, c("year", "month")]
  jobs <- merge(periods, variables[, c("file_name", "column")], by = NULL)
  jobs$file <- era5_file(dir, jobs$file_name, jobs$year, jobs$month)
  jobs$exists <- file.exists(jobs$file)
  jobs$size_mb <- round(file.size(jobs$file) / 1e6, 1)
  if (any(!jobs$exists)) {
    message(sum(!jobs$exists), " of ", nrow(jobs), " ERA5 file(s) missing in ", dir)
  } else {
    message("All ", nrow(jobs), " ERA5 files found in ", dir)
  }
  cols <- if (is.null(months)) c("file_name", "year", "exists", "size_mb")
          else c("file_name", "year", "month", "exists", "size_mb")
  jobs[order(jobs$file_name, jobs$year, jobs$month), cols]
}


