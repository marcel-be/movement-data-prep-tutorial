# =============================================================================
# land_cover.R – download CLCplus Backbone land cover and annotate the fixes
# =============================================================================
# CLCplus Backbone is a European land-cover map of the Copernicus Land
# Monitoring Service with 10 m resolution (years 2018, 2021, 2023). WEkEO
# delivers it in two forms (checked 2026-11-24):
# - 2023: tiles of 100 x 100 km of the European reference grid (EPSG:3035),
# e.g. "..._E41N29_..." = the tile whose lower-left corner is at
# x = 4,100,000 m, y = 2,900,000 m; one zip file of 2-15 MB per tile.
# - 2018, 2021: ONE zip file for the whole of Europe (7-9 GB). It is
# downloaded once and cut to the bounding box.


# ---- Class table -----------------------------------------------------------------

#' The land-cover classes of CLCplus Backbone
#'
#' Raster values and class names of the CLCplus Backbone raster product
#' (11 classes plus three technical codes). The technical codes (253-255)
#' are not land cover; fixes on such cells get `NA` as land-cover group.
clcplus_classes <- matrix(ncol = 3, byrow = TRUE, data = c(
  # code, class, description
  1,   "sealed",                      "Sealed (buildings, roads, other artificial surfaces)",
  2,   "needle_leaved_trees",         "Woody - needle-leaved trees",
  3,   "broadleaved_deciduous_trees", "Woody - broadleaved deciduous trees",
  4,   "broadleaved_evergreen_trees", "Woody - broadleaved evergreen trees",
  5,   "low_growing_woody_plants",    "Low-growing woody plants (bushes, shrubs)",
  6,   "permanent_herbaceous",        "Permanent herbaceous (grassland, meadows)",
  7,   "periodically_herbaceous",     "Periodically herbaceous (mainly arable land)",
  8,   "lichens_and_mosses",          "Lichens and mosses",
  9,   "non_and_sparsely_vegetated",  "Non- and sparsely vegetated",
  10,  "water",                       "Water",
  11,  "snow_and_ice",                "Snow and ice",
  253, "coastal_seawater_buffer",     "Coastal seawater buffer (technical)",
  254, "outside_area",                "Outside area (technical)",
  255, "no_data",                     "No data (technical)"
))
clcplus_classes <- data.frame(
  code        = as.numeric(clcplus_classes[, 1]),
  class       = clcplus_classes[, 2],
  description = clcplus_classes[, 3]
)


# ---- Download --------------------------------------------------------------------

#' Log in to WEkEO
#'
#' Reads user name and password from `.Renviron` (`WEKEO_USER`,
#' `WEKEO_PASSWORD`, see chapter 1) – they never appear in a script.
#'
#' @return An authenticated `hdar` client.
wekeo_client <- function() {
  if (!requireNamespace("hdar", quietly = TRUE)) {
    stop("Package 'hdar' is needed: install.packages('hdar')", call. = FALSE)
  }
  user <- Sys.getenv("WEKEO_USER"); pw <- Sys.getenv("WEKEO_PASSWORD")
  if (!nzchar(user) || !nzchar(pw)) {
    stop("WEKEO_USER / WEKEO_PASSWORD not found. Add them to .Renviron and ",
         "restart R (chapter 1).", call. = FALSE)
  }
  client <- hdar::Client$new(user, pw)
  client$get_token()
  client
}


#' Bounding box in the coordinate system of CLCplus (EPSG:3035)
#'
#' The outline of the box is projected with many intermediate points,
#' because straight lines in lon/lat are curved in EPSG:3035.
#'
#' @param bb An `sf` bbox in EPSG:4326.
#' @return A `terra` SpatExtent in EPSG:3035 (rounded outwards to 10 m).
bbox_3035 <- function(bb) {
  lon <- seq(bb[["xmin"]], bb[["xmax"]], length.out = 100)
  lat <- seq(bb[["ymin"]], bb[["ymax"]], length.out = 100)
  outline <- rbind(cbind(lon, bb[["ymin"]]), cbind(lon, bb[["ymax"]]),
                   cbind(bb[["xmin"]], lat), cbind(bb[["xmax"]], lat))
  xy <- sf::sf_project("EPSG:4326", "EPSG:3035", outline)
  terra::ext(floor(min(xy[, 1]) / 10) * 10, ceiling(max(xy[, 1]) / 10) * 10,
             floor(min(xy[, 2]) / 10) * 10, ceiling(max(xy[, 2]) / 10) * 10)
}


#' Download CLCplus Backbone from WEkEO
#'
#' Searches all files of the requested year that overlap the bounding box
#' and downloads them into `dir`:
#' - **tiles** (2023): every tile is downloaded and its GeoTIFF unpacked;
#' - **one file for Europe** (2018, 2021; 7-9 GB): the file is downloaded
#' once and only the bounding box is cut out and saved as GeoTIFF
#' (`CLCplus_<year>_bbox.tif`). The big zip file is deleted afterwards
#' unless `keep_zip = TRUE`.
#'
#' Files that are already in `dir` are skipped, so the function can simply
#' be run again after an interruption. Failed files are retried after a
#' pause.
#'
#' @param client An authenticated `hdar` client (see [wekeo_client()]).
#' @param bb An `sf` bbox in EPSG:4326 (see [get_bbox()]).
#' @param dir Folder for the files (created if needed). Use one folder per
#' year.
#' @param year Reference year of CLCplus Backbone (2018, 2021 or 2023).
#' @param retries How often failed files are tried again.
#' @param wait_s Pause in seconds before a retry.
#' @param keep_zip Keep the downloaded zip files?
#' @return data.frame with one row per file and its status (invisibly).
download_clcplus <- function(client, bb, dir, year = 2023, retries = 2,
                             wait_s = 120, keep_zip = FALSE) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  query <- jsonlite::toJSON(list(
    dataset_id  = "EO:EEA:DAT:CLC-PLUS",
    productType = "Raster Layer",     # (older WEkEO versions: "product_type")
    resolution  = "10m",
    year        = as.character(year),
    bbox        = unname(c(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])),
    itemsPerPage = 200, startIndex = 0
  ), auto_unbox = TRUE, digits = NA)
  matches <- suppressMessages(client$search(query))
  if (matches$total_count == 0) stop("No CLCplus data found for year ", year,
                                     " in this bounding box.", call. = FALSE)
  res <- matches$results
  files <- data.frame(id = vapply(res, function(x) as.character(x$id), ""),
                      size_mb = round(vapply(res, function(x) {
                        if (is.null(x$properties$size)) NA_real_ else as.numeric(x$properties$size)
                      }, 0) / 1e6))
  files$europe <- !grepl("_E[0-9]+N[0-9]+_", files$id)
  files$result <- vapply(seq_len(nrow(files)), function(i) clcplus_result_file(dir, files[i, ], year), "")
  files$status <- ifelse(file.exists(files$result), "already there", "to do")
  message(nrow(files), " file(s) found for ", year, " (", sum(files$size_mb, na.rm = TRUE),
          " MB), ", sum(files$status == "already there"), " already there.")
  if (any(files$europe & files$status == "to do")) {
    message("Year ", year, " is delivered as ONE file for the whole of Europe (",
            max(files$size_mb[files$europe]), " MB). The download can take hours.")
  }
  if (any(files$europe & files$status == "already there")) {
    clcplus_check_extent(files$result[files$europe][1], bb)
  }

  for (attempt in seq_len(retries + 1)) {
    todo <- which(files$status %in% c("to do", "failed"))
    if (length(todo) == 0) break
    if (attempt > 1) {
      message("Retrying ", length(todo), " failed file(s) in ", wait_s, " s ...")
      Sys.sleep(wait_s)
    }
    for (i in todo) {
      files$status[i] <- tryCatch({
        zip <- wekeo_download(client, "EO:EEA:DAT:CLC-PLUS", res[[i]], dir)
        if (files$europe[i]) {
          clcplus_crop_zip(zip, bbox_3035(bb), files$result[i])
        } else {
          utils::unzip(zip, exdir = dir)
        }
        if (!keep_zip) unlink(zip)
        if (!file.exists(files$result[i])) stop("no GeoTIFF found after download")
        message("  ", files$id[i], ": done")
        "downloaded"
      }, error = function(e) {
        message("  ", files$id[i], ": FAILED (", conditionMessage(e), ")")
        "failed"
      })
    }
  }

  n_failed <- sum(files$status == "failed")
  message("Files: ", sum(files$status != "failed"), " available, ", n_failed, " failed.")
  if (n_failed > 0) {
    warning(n_failed, " file(s) could not be downloaded. Run download_clcplus() again later.",
            call. = FALSE)
  }
  invisible(files[, c("id", "size_mb", "status", "result")])
}


#' GeoTIFF that a search result produces in `dir` (internal helper)
clcplus_result_file <- function(dir, file, year) {
  if (file$europe) file.path(dir, paste0("CLCplus_", year, "_bbox.tif"))
  else file.path(dir, paste0(file$id, ".tif"))
}


#' Download one file from WEkEO straight to disk (internal helper)
#'
#' Same steps as `hdar` (order the file, wait until the server has prepared
#' it, download it), but the file is written to disk while it is
#' downloaded. `hdar` keeps the whole file in memory first, which fails for
#' files of several GB.
#'
#' @param client An authenticated `hdar` client.
#' @param dataset_id WEkEO data set.
#' @param result One element of `client$search(...)$results`.
#' @param dir Target folder.
#' @param max_wait_min Maximum time to wait for the server (minutes).
#' @return Path of the downloaded file. An existing file is not downloaded again.
wekeo_download <- function(client, dataset_id, result, dir, max_wait_min = 60) {
  loc <- result$properties$location
  file <- file.path(dir, if (is.null(loc)) paste0(result$id, ".zip") else basename(loc))
  if (file.exists(file)) return(file)

  # 1. order the file
  req <- httr2::req_body_json(
    httr2::req_method(httr2::request(paste0(client$apiUrl, "/dataaccess/download")), "POST"),
    list(cachable = "true", dataset_id = dataset_id, product_id = result$id,
         location = result$properties$location))
  id <- client$send_request(req)$data$download_id
  url <- paste0(client$apiUrl, "/dataaccess/download/", id)

  # 2. wait until the server has prepared it
  t0 <- Sys.time()
  repeat {
    status <- client$send_request(httr2::req_method(httr2::request(url), "HEAD"))$status_code
    if (status == 200) break
    if (difftime(Sys.time(), t0, units = "mins") > max_wait_min) {
      stop("server did not prepare the file within ", max_wait_min, " min")
    }
    Sys.sleep(10)
  }

  # 3. download to a temporary name, rename when complete
  tmp <- paste0(file, ".part")
  resp <- httr2::request(url) |>
    httr2::req_headers(Authorization = paste("Bearer", client$token())) |>
    httr2::req_timeout(24 * 3600) |>
    httr2::req_perform(path = tmp)
  if (httr2::resp_status(resp) != 200) stop("download failed (HTTP ", httr2::resp_status(resp), ")")
  file.rename(tmp, file)
  file
}


#' Cut the bounding box out of the zipped Europe-wide CLCplus file (internal helper)
#'
#' Reads the GeoTIFF directly from the zip file (no need to unpack 10+ GB).
#'
#' @param zip Zip file downloaded from WEkEO.
#' @param ext Extent in EPSG:3035 (see [bbox_3035()]).
#' @param out GeoTIFF to write.
#' @return `out` (invisibly).
clcplus_crop_zip <- function(zip, ext, out) {
  inner <- utils::unzip(zip, list = TRUE)$Name
  tif <- inner[grepl("\\.tif$", inner, ignore.case = TRUE)]
  if (length(tif) == 0) stop("no GeoTIFF in ", basename(zip))
  r <- terra::rast(paste0("/vsizip/", normalizePath(zip, winslash = "/"), "/", tif[1]))
  message("  cutting the bounding box out of ", basename(tif[1]), " ...")
  # write to a temporary name, rename when complete: an interrupted run must
  # not leave a half-written file that would count as "already there"
  part <- sub("\\.tif$", "_part.tif", out)
  terra::crop(r, ext, filename = part, overwrite = TRUE,
              datatype = "INT1U", gdal = c("COMPRESS=DEFLATE"))
  file.rename(part, out)
  invisible(out)
}


#' Does an existing cut-out (2018, 2021) cover the bounding box? (internal helper)
#'
#' The cut-out is always called `CLCplus_<year>_bbox.tif`. If it was made
#' for a smaller bounding box, it must be deleted before a new download.
#'
#' @param tif Existing cut-out.
#' @param bb An `sf` bbox in EPSG:4326.
#' @return `TRUE` if the cut-out covers the bounding box (invisibly).
clcplus_check_extent <- function(tif, bb) {
  have <- terra::ext(terra::rast(tif))
  need <- bbox_3035(bb)
  covers <- have$xmin <= need$xmin && have$xmax >= need$xmax &&
    have$ymin <= need$ymin && have$ymax >= need$ymax
  if (!covers) {
    warning(basename(tif), " does not cover the whole bounding box. If it was made for ",
            "another area, delete or rename it and run download_clcplus() again.", call. = FALSE)
  }
  invisible(covers)
}


# ---- Reading and annotation -------------------------------------------------------

#' Open the CLCplus land-cover raster
#'
#' Accepts either one GeoTIFF (e.g. the example file) or a folder with the
#' downloaded files. For a folder with several tiles, a *virtual raster*
#' (VRT) is created: a small text file that lists all tiles, so that they
#' can be used like one big map without merging them or loading them into
#' memory.
#'
#' @param path A GeoTIFF file or a folder with GeoTIFF files (of ONE year).
#' @return A `SpatRaster`.
read_land_cover <- function(path) {
  if (dir.exists(path)) {
    files <- list.files(path, pattern = "\\.tif$", full.names = TRUE, ignore.case = TRUE)
    if (length(files) == 0) stop("No GeoTIFF files in ", path, call. = FALSE)
    if (length(files) == 1) {
      r <- terra::rast(files)
    } else {
      # the VRT is written to the temporary folder of the R session, so that
      # nothing is written into the folder with the map tiles
      # - new file name for every call: overwriting the VRT of a map that is
      #   still in use would silently give wrong values for that map
      # - "-vrtnodata 0": areas without a tile become NA (0 is not a CLCplus code)
      vrt_file <- tempfile("clcplus_mosaic_", fileext = ".vrt")
      r <- terra::vrt(files, vrt_file, options = c("-vrtnodata", "0"))
      message("Virtual raster of ", length(files), " tiles created.")
    }
  } else if (file.exists(path)) {
    r <- terra::rast(path)
  } else {
    stop("Land-cover file or folder not found: ", path, call. = FALSE)
  }
  names(r) <- "landcover_code"
  # downloaded tiles contain class names; use the numeric codes instead
  if (terra::is.factor(r)) levels(r) <- NULL
  r
}


#' Add the land cover at the position of every fix
#'
#' The land-cover class is read from the cell in which the fix lies (no
#' interpolation: classes are categories, an "average" of forest and water
#' makes no sense). Classes are then combined into user-defined groups.
#'
#' @param data Data frame with `location_long`, `location_lat`.
#' @param lc Land-cover raster (see [read_land_cover()]).
#' @param groups Named character vector: CLCplus class name (see
#' `clcplus_classes`) -> group name. Classes not listed get `NA`.
#' @param classes Class table (default `clcplus_classes`).
#' @return The data (tibble) with the new columns `landcover_code`,
#' `landcover_class` and `landcover_group`.
add_land_cover <- function(data, lc, groups, classes = clcplus_classes) {
  check_landcover_groups(groups, classes)
  xy <- terra::project(cbind(data$location_long, data$location_lat),
                       from = "EPSG:4326", to = terra::crs(lc))
  code <- terra::extract(lc, xy, method = "simple")[[1]]
  data <- tibble::as_tibble(data) |>
    dplyr::mutate(
      landcover_code  = as.integer(code),
      landcover_class = classes$class[match(landcover_code, classes$code)],
      landcover_group = unname(groups[landcover_class])
    )

  n_out  <- sum(is.na(data$landcover_code))
  n_tech <- sum(data$landcover_code %in% c(253L, 254L, 255L))
  message("Land cover added. Fixes outside the map: ", n_out,
          "; on technical codes (no data / outside area / sea buffer): ", n_tech,
          "; without group: ", sum(is.na(data$landcover_group)), ".")
  data
}


#' Check the class -> group table (internal helper)
check_landcover_groups <- function(groups, classes) {
  unknown <- setdiff(names(groups), classes$class)
  if (length(unknown) > 0) {
    stop("Unknown class name(s) in landcover_groups: ", paste(unknown, collapse = ", "),
         "\nValid names: ", paste(classes$class, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}


#' Share of each land-cover group in a circle around every fix
#'
#' The land cover of a single 10 m cell is sensitive to the position error
#' of GPS (a fix at a forest edge may fall into the wrong cell). The share of
#' each group within a radius around the fix is more robust and also
#' describes the surroundings (e.g. "40 % forest within 250 m").
#'
#' For every fix, all map cells whose centre lies within `radius_m` of the
#' centre of the fix's cell are read and counted. Fixes in the same map cell
#' (e.g. at a roost) are computed only once.
#'
#' @param data Data frame with `location_long`, `location_lat`.
#' @param lc Land-cover raster (see [read_land_cover()]).
#' @param groups Named vector class -> group (as in [add_land_cover()]).
#' @param radius_m Radius of the circle in metres (at least 2 map cells).
#' @param classes Class table (default `clcplus_classes`).
#' @param chunk_size Number of map cells processed at once (memory:
#' about chunk_size x cells in the circle x 8 bytes).
#' @return The data (tibble) with one new column per group,
#' `lc_share_<group>_<radius_m>m` (0-1). Cells without a group (no data,
#' outside the map) are ignored, so the shares add up to 1.
add_land_cover_share <- function(data, lc, groups, radius_m = 100,
                                 classes = clcplus_classes, chunk_size = 5000) {
  check_landcover_groups(groups, classes)
  t0 <- Sys.time()
  res <- terra::res(lc)[1]
  if (radius_m < 2 * res) stop("radius_m must be at least ", 2 * res, " m.", call. = FALSE)

  # row/column offsets of all cells inside the circle
  k <- floor(radius_m / res)
  off <- expand.grid(dr = -k:k, dc = -k:k)
  off <- off[(off$dr^2 + off$dc^2) * res^2 <= radius_m^2, ]

  xy <- terra::project(cbind(data$location_long, data$location_lat),
                       from = "EPSG:4326", to = terra::crs(lc))
  fix_cell <- terra::cellFromXY(lc, xy)
  cells <- unique(stats::na.omit(fix_cell))
  rc <- terra::rowColFromCell(lc, cells)

  group_names <- sort(unique(stats::na.omit(unname(groups))))
  code_group <- unname(groups[classes$class])          # group of every code
  grp_of_code <- rep(NA_integer_, 256)                  # lookup: code -> group number
  ok <- !is.na(code_group) & classes$code <= 255
  grp_of_code[classes$code[ok] + 1] <- match(code_group[ok], group_names)

  share <- matrix(NA_real_, length(cells), length(group_names))
  for (s in seq(1, length(cells), by = chunk_size)) {
    idx <- s:min(s + chunk_size - 1, length(cells))
    rr <- outer(rc[idx, 1], off$dr, "+")
    cc <- outer(rc[idx, 2], off$dc, "+")
    nb <- terra::cellFromRowCol(lc, as.vector(rr), as.vector(cc))   # NA outside the map
    val <- rep(NA_integer_, length(nb))
    val[!is.na(nb)] <- terra::extract(lc, nb[!is.na(nb)])[[1]]
    g <- matrix(grp_of_code[val + 1], nrow = length(idx))
    n <- rowSums(!is.na(g))
    for (j in seq_along(group_names)) share[idx, j] <- rowSums(g == j, na.rm = TRUE) / n
  }
  share[is.nan(share)] <- NA

  pos <- match(fix_cell, cells)
  data <- tibble::as_tibble(data)
  for (j in seq_along(group_names)) {
    col <- paste0("lc_share_", group_names[j], "_", radius_m, "m")
    data[[col]] <- round(share[pos, j], 3)
  }
  message("Land-cover shares within ", radius_m, " m added for ", length(group_names), " groups (",
          format(length(cells), big.mark = ","), " different map cells, ",
          round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min).")
  data
}


#' Share of each land-cover group in the study area ("available")
#'
#' Counts the raster cells of each class inside the study area polygon and
#' combines them into groups. Can take a minute for large areas at 10 m.
#'
#' @param lc Land-cover raster.
#' @param area `sf` polygon of the study area (any CRS).
#' @param groups Named vector class -> group (as in [add_land_cover()]).
#' @param classes Class table (default `clcplus_classes`).
#' @return Tibble with `landcover_group`, `area_km2`, `percent`.
land_cover_available <- function(lc, area, groups, classes = clcplus_classes) {
  area_v <- terra::vect(sf::st_transform(area, terra::crs(lc)))
  r <- terra::mask(terra::crop(lc, area_v), area_v)
  cell_km2 <- prod(terra::res(lc)) / 1e6
  terra::freq(r) |>
    dplyr::mutate(landcover_group = unname(groups[classes$class[match(value, classes$code)]])) |>
    dplyr::filter(!is.na(landcover_group)) |>
    dplyr::summarise(area_km2 = sum(count) * cell_km2, .by = landcover_group) |>
    dplyr::mutate(percent = round(100 * area_km2 / sum(area_km2), 1),
                  area_km2 = round(area_km2)) |>
    dplyr::arrange(dplyr::desc(percent))
}
