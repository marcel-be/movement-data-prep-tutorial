# =============================================================================
# era5_annotation.R – interpolate ERA5 weather data to the GPS fixes
# =============================================================================
# The value of a weather variable at a fix is interpolated
# - in space: bilinear, from the four ERA5 grid points around the fix,
# - in time: linear, between the full hour before and the full hour after the
# fix (e.g. a fix at 12:15 gets 3/4 of the 12:00 value and 1/4 of the 13:00
# value).
# The files are read with the package ncdf4, and only the part of each file
# that is needed (area around the fixes, hours around the fixes) is read.
# Downloading is in era5.R.


#' Open an ERA5 file and describe its content
#'
#' @param file Path to an ERA5 NetCDF file.
#' @return A list: `variable` (name in the file, e.g. `"u10"`), `unit`,
#' `dims` (dimension names in storage order), `lon`, `lat` (grid
#' coordinates), `time` (POSIXct of every time step, UTC).
era5_info <- function(file) {
  nc <- ncdf4::nc_open(file)
  on.exit(ncdf4::nc_close(nc))
  # the weather variable is the one with a longitude, latitude and time axis
  vars <- names(nc$var)[vapply(nc$var, function(v) v$ndims >= 3, logical(1))]
  if (length(vars) != 1) {
    stop("Expected exactly one weather variable in ", basename(file), ", found: ",
         paste(vars, collapse = ", "), call. = FALSE)
  }
  v <- nc$var[[vars]]
  dims <- vapply(v$dim, function(d) d$name, character(1))
  lon_dim  <- grep("^(lon|longitude|x)$", dims, value = TRUE)
  lat_dim  <- grep("^(lat|latitude|y)$", dims, value = TRUE)
  time_dim <- grep("time", dims, value = TRUE)
  if (length(lon_dim) != 1 || length(lat_dim) != 1 || length(time_dim) != 1) {
    stop("Cannot identify longitude, latitude and time in ", basename(file), call. = FALSE)
  }
  td <- nc$dim[[time_dim]]
  # time units look like "seconds since 1970-01-01" or "hours since 1900-01-01 00:00:00.0"
  unit  <- sub("^(\\w+) since .*$", "\\1", td$units)
  origin <- as.POSIXct(sub("^\\w+ since ", "", td$units), tz = "UTC",
                       tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d"))
  mult <- c(seconds = 1, minutes = 60, hours = 3600, days = 86400)[[unit]]
  list(variable = vars, unit = v$units, dims = dims,
       lon_dim = lon_dim, lat_dim = lat_dim, time_dim = time_dim,
       lon = nc$dim[[lon_dim]]$vals, lat = nc$dim[[lat_dim]]$vals,
       time = origin + td$vals * mult)
}


# Helper: order of the dimensions so that longitude, latitude and time come
# first (other dimensions, e.g. the pressure level, have length 1 and follow).
lon_lat_time_first <- function(info) {
  first <- match(c(info$lon_dim, info$lat_dim, info$time_dim), info$dims)
  c(first, setdiff(seq_along(info$dims), first))
}


#' Position of points on a regular grid axis
#'
#' @param grid Coordinates of the grid points along one axis (ascending or
#' descending, regular spacing).
#' @param x Coordinates of the points.
#' @return Data frame with `i0` (index of the grid point before the point,
#' between 1 and n-1), `w` (weight of the next grid point, 0–1) and
#' `outside` (TRUE if the point is more than half a cell outside the grid).
grid_position <- function(grid, x) {
  n <- length(grid)
  step <- (grid[n] - grid[1]) / (n - 1)
  idx <- (x - grid[1]) / step + 1                     # fractional index
  outside <- is.na(idx) | idx < 0.5 | idx > n + 0.5
  i0 <- pmin(pmax(floor(idx), 1), n - 1)
  w  <- pmin(pmax(idx - i0, 0), 1)                    # edge: value of the edge point
  data.frame(i0 = i0, w = w, outside = outside)
}


# Helper: all files of one variable (yearly and/or monthly, see era5_file())
# that cover the given times (seconds since 1970, UTC).
era5_files_for <- function(dir, file_name, t) {
  # only the different days (formatting all times would be slow)
  tt <- as.POSIXct(unique(floor(t / 86400) * 86400), origin = "1970-01-01", tz = "UTC")
  files <- c(era5_file(dir, file_name, unique(format(tt, "%Y", tz = "UTC"))),
             file.path(dir, paste0("ERA5_", file_name, "_",
                                   unique(format(tt, "%Y_%m", tz = "UTC")), ".nc")))
  files[file.exists(files)]
}


#' Annotate fixes with one ERA5 variable
#'
#' Bilinear in space, linear in time (see top of this file). Works with yearly
#' and monthly files; the files may cover different areas (e.g. one area per
#' month). Fixes in the last hour of the last available file (or outside the
#' area of the next file) get the value of the hour that is available.
#'
#' @param data Data frame with `location_long`, `location_lat`, `timestamp`.
#' @param file_name Short name of the variable (part of the file name, e.g.
#' `"sl_wind_u_10m"`).
#' @param dir Folder with the ERA5 files.
#' @param chunk_days Number of days read from a file at once (smaller = less
#' memory).
#' @return Numeric vector, one value per row of `data` (`NA` if the fix lies
#' outside the files in space or time). The unit is stored as attribute
#' `"unit"`.
annotate_era5_variable <- function(data, file_name, dir, chunk_days = 31) {
  t_num <- as.numeric(data$timestamp)
  t0 <- floor(t_num / 3600) * 3600                    # full hour before the fix
  wt <- (t_num - t0) / 3600                           # weight of the next hour
  files <- era5_files_for(dir, file_name, c(t0, t0 + 3600))
  if (length(files) == 0) {
    warning("No ERA5 files for '", file_name, "' in ", dir, call. = FALSE)
    return(rep(NA_real_, nrow(data)))
  }
  info <- lapply(files, era5_info)
  # hour -> (file, time index)
  index <- do.call(rbind, lapply(seq_along(files), function(k) {
    data.frame(file = k, t = seq_along(info[[k]]$time),
               time = as.numeric(info[[k]]$time))
  }))

  # value at the full hours t (bilinear in space); p = row of the fix for each t
  value_at <- function(t, p) {
    out <- rep(NA_real_, length(t))
    pos <- match(t, index$time)
    for (k in unique(index$file[pos[!is.na(pos)]])) {
      fk <- info[[k]]
      rows <- which(!is.na(pos) & index$file[pos] == k)
      # position of the fixes in the grid of this file; fixes outside the area
      # of this file get NA
      px <- grid_position(fk$lon, data$location_long[p[rows]])
      py <- grid_position(fk$lat, data$location_lat[p[rows]])
      inside <- !(px$outside | py$outside)
      rows <- rows[inside]; px <- px[inside, ]; py <- py[inside, ]
      if (length(rows) == 0) next
      nc <- ncdf4::nc_open(files[k])
      ti <- index$t[pos[rows]]
      for (grp in split(seq_along(rows), (ti - 1) %/% (24 * chunk_days))) {
        rr <- rows[grp]
        gx <- px[grp, ]; gy <- py[grp, ]
        # only read the hours and the window of grid points around the fixes
        # of this block (e.g. only Spain in winter for a migratory bird)
        ts <- min(ti[grp]); te <- max(ti[grp])
        xs <- min(gx$i0); xe <- max(gx$i0) + 1
        ys <- min(gy$i0); ye <- max(gy$i0) + 1
        start <- count <- rep(1L, length(fk$dims))
        names(start) <- names(count) <- fk$dims
        start[c(fk$lon_dim, fk$lat_dim, fk$time_dim)] <- c(xs, ys, ts)
        count[c(fk$lon_dim, fk$lat_dim, fk$time_dim)] <- c(xe - xs + 1, ye - ys + 1, te - ts + 1)
        a <- ncdf4::ncvar_get(nc, fk$variable, start = start, count = count,
                              collapse_degen = FALSE)
        # keep only longitude, latitude and time (in this order); reorder the
        # axes only if necessary, because reordering makes a copy in memory
        perm <- lon_lat_time_first(fk)
        if (!identical(perm, seq_along(perm))) a <- aperm(a, perm)
        dim(a) <- count[c(fk$lon_dim, fk$lat_dim, fk$time_dim)]
        i <- gx$i0 - xs + 1; j <- gy$i0 - ys + 1; tt <- index$t[pos[rr]] - ts + 1
        wx <- gx$w; wy <- gy$w
        out[rr] <- a[cbind(i, j, tt)]         * (1 - wx) * (1 - wy) +
                   a[cbind(i + 1, j, tt)]     * wx       * (1 - wy) +
                   a[cbind(i, j + 1, tt)]     * (1 - wx) * wy +
                   a[cbind(i + 1, j + 1, tt)] * wx       * wy
      }
      ncdf4::nc_close(nc)
    }
    out
  }
  # hour before and hour after in ONE pass, so every file is read only once
  n <- length(t0)
  v <- value_at(c(t0, t0 + 3600), c(seq_len(n), seq_len(n)))
  v0 <- v[seq_len(n)]
  v1 <- v[n + seq_len(n)]
  v1[wt == 0] <- v0[wt == 0]                 # fix exactly on the full hour
  v1[is.na(v1)] <- v0[is.na(v1)]             # last hour of the last year:
  v0[is.na(v0)] <- v1[is.na(v0)]             #   use the hour that is available
  out <- v0 + (v1 - v0) * wt
  attr(out, "unit") <- gsub("**", "^", info[[1]]$unit, fixed = TRUE)   # "m s**-1" -> "m s^-1"
  out
}


#' Annotate fixes with all ERA5 variables
#'
#' Calls [annotate_era5_variable()] for every variable and adds the results
#' as new columns (names from `variables$column`). With `workers > 1`, the
#' variables are processed in parallel (package `future`).
#'
#' @param data Data frame in the standard schema.
#' @param variables data.frame with `file_name` and `column`, see `config.R`.
#' @param dir Folder with the ERA5 files.
#' @param workers Number of variables processed at the same time.
#' @param chunk_days Number of days read from a file at once. Memory needed
#' per block: grid points east-west x north-south x hours x 8 bytes (whole
#' Europe, 31 days: about 250 MB). Use fewer days if memory runs short.
#' @return The data (tibble) with one new column per variable. A table of the
#' units is stored as attribute `"era5_units"`.
annotate_era5 <- function(data, variables, dir, workers = 1, chunk_days = 31) {
  data <- tibble::as_tibble(data)
  xy <- dplyr::select(data, location_long, location_lat, timestamp)
  run_one <- function(i) annotate_era5_variable(xy, variables$file_name[i], dir,
                                                chunk_days = chunk_days)
  t_start <- Sys.time()
  if (workers > 1) {
    old_plan <- future::plan(future::multisession, workers = workers)
    on.exit(future::plan(old_plan), add = TRUE)
    res <- future.apply::future_lapply(seq_len(nrow(variables)), run_one,
                                       future.seed = TRUE)
  } else {
    res <- lapply(seq_len(nrow(variables)), function(i) {
      message("  ", variables$column[i], " (", variables$file_name[i], ") ...")
      run_one(i)
    })
  }
  for (i in seq_len(nrow(variables))) {
    data[[variables$column[i]]] <- as.numeric(res[[i]])
  }
  units <- data.frame(column = variables$column,
                      unit = vapply(res, function(v) {
                        u <- attr(v, "unit"); if (is.null(u)) NA_character_ else u
                      }, character(1)),
                      missing = vapply(res, function(v) sum(is.na(v)), numeric(1)))
  message("Annotated ", format(nrow(data), big.mark = ","), " fixes with ",
          nrow(variables), " ERA5 variables in ",
          round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), " min.")
  if (any(units$missing > 0)) {
    message("Fixes without ERA5 value (outside the files in space or time): ",
            paste0(units$column[units$missing > 0], " = ", units$missing[units$missing > 0],
                   collapse = ", "))
  }
  attr(data, "era5_units") <- units
  data
}


#' Crop existing ERA5 files to a smaller area
#'
#' Useful if you already have ERA5 files for a large region (e.g. from an
#' earlier project) and need them only for a smaller study area. If the large
#' files are on the original ERA5 grid (grid points at multiples of 0.25°),
#' the result is identical to downloading the smaller area. If they were
#' requested with corner coordinates that are not multiples of 0.25°, the CDS
#' has interpolated them to a shifted grid; a message says so (the
#' differences to the original grid values are usually small).
#' Existing output files are not overwritten.
#'
#' @param in_files Paths of the large files.
#' @param area Area as `c(N, W, S, E)`, see [era5_area()].
#' @param out_dir Folder for the cropped files (same file names).
#' @return Paths of the new files (invisibly).
crop_era5_files <- function(in_files, area, out_dir) {
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  out <- file.path(out_dir, basename(in_files))
  for (k in seq_along(in_files)) {
    if (file.exists(out[k])) next
    fi <- era5_info(in_files[k])
    on_grid <- function(v) all(abs(v / 0.25 - round(v / 0.25)) < 1e-6)
    if (k == 1 && !(on_grid(fi$lon) && on_grid(fi$lat))) {
      message("Note: the grid points of ", basename(in_files[k]), " are not at multiples ",
              "of 0.25° (e.g. longitude ", fi$lon[1], "). The CDS has interpolated these ",
              "files to a shifted grid, so they differ slightly from the original ERA5 values.")
    }
    xi <- which(fi$lon >= area[["W"]] - 1e-6 & fi$lon <= area[["E"]] + 1e-6)
    yi <- which(fi$lat >= area[["S"]] - 1e-6 & fi$lat <= area[["N"]] + 1e-6)
    nc <- ncdf4::nc_open(in_files[k])
    start <- count <- rep(1L, length(fi$dims)); names(start) <- names(count) <- fi$dims
    start[c(fi$lon_dim, fi$lat_dim)] <- c(min(xi), min(yi))
    count[c(fi$lon_dim, fi$lat_dim)] <- c(length(xi), length(yi))
    count[fi$time_dim] <- length(fi$time)
    a <- ncdf4::ncvar_get(nc, fi$variable, start = start, count = count, collapse_degen = FALSE)
    longname <- ncdf4::ncatt_get(nc, fi$variable, "long_name")$value
    ncdf4::nc_close(nc)
    a <- array(aperm(a, lon_lat_time_first(fi)),
               dim = count[c(fi$lon_dim, fi$lat_dim, fi$time_dim)])
    d_lon  <- ncdf4::ncdim_def("longitude", "degrees_east", fi$lon[xi])
    d_lat  <- ncdf4::ncdim_def("latitude", "degrees_north", fi$lat[yi])
    d_time <- ncdf4::ncdim_def("valid_time", "seconds since 1970-01-01",
                               as.numeric(fi$time))
    v <- ncdf4::ncvar_def(fi$variable, fi$unit, list(d_lon, d_lat, d_time),
                          missval = NA, longname = if (is.numeric(longname)) fi$variable else longname,
                          prec = "float", compression = 5)
    nc_out <- ncdf4::nc_create(out[k], v, force_v4 = TRUE)
    ncdf4::ncvar_put(nc_out, v, a)
    ncdf4::nc_close(nc_out)
    message("Cropped ", basename(in_files[k]))
  }
  invisible(out)
}
