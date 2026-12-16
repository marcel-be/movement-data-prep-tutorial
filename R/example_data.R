# =============================================================================
# example_data.R – download the example data from Zenodo
# =============================================================================


#' Download the example data from Zenodo
#'
#' Creates the folder for the example data (default `data/example/`) and
#' downloads every expected file that is not there yet from the Zenodo record
#' of the tutorial. The newest version of the record is used, so the code
#' keeps working when the record is updated. Files that belong into a
#' sub-folder (e.g. `era5/...`) are taken from a zip file of the same name in
#' the record (e.g. `era5.zip`), if there is one.
#' If all expected files are already present, nothing is downloaded.
#'
#' @param record Zenodo record number (any version of the record; set in
#' `config.R`).
#' @param dest_dir Folder for the example data (`dir_example` in `config.R`).
#' @param files Names of the expected files, relative to `dest_dir`.
#' @param timeout_s Maximum download time per file in seconds.
#' @return The paths of the example files (invisibly).
get_example_data <- function(record, dest_dir, files, timeout_s = 1800) {
  if (!dir.exists(dest_dir)) {
    dir.create(dest_dir, recursive = TRUE)
    message("Created folder ", dest_dir)
  }
  paths <- file.path(dest_dir, files)
  if (all(file.exists(paths))) {
    message("Example data already present in ", dest_dir, " - nothing to download.")
    return(invisible(paths))
  }

  # 1. Which files does the newest version of the Zenodo record contain?
  api <- paste0("https://zenodo.org/api/records/", record, "/versions/latest")
  rec <- tryCatch(jsonlite::fromJSON(api), error = function(e) {
    stop("Cannot reach Zenodo (", conditionMessage(e), ").\nDownload the files by hand from ",
         "https://zenodo.org/records/", record, " and copy them into ", dest_dir, call. = FALSE)
  })
  available <- stats::setNames(rec$files$links$self, rec$files$key)   # file name -> download link
  message("Zenodo record ", rec$id, " (published ", rec$metadata$publication_date, ")")

  old_timeout <- options(timeout = max(timeout_s, getOption("timeout")))
  on.exit(options(old_timeout), add = TRUE)
  todo <- files[!file.exists(paths)]

  # 2. Single files (mode = "wb" is essential on Windows for binary files)
  for (f in todo[dirname(todo) == "." & todo %in% names(available)]) {
    message("Downloading ", f, " ...")
    utils::download.file(available[[f]], file.path(dest_dir, f), mode = "wb", quiet = TRUE)
  }

  # 3. Files in a sub-folder: download "<sub-folder>.zip" and unpack it there
  for (sub in setdiff(unique(dirname(todo)), ".")) {
    zip_name <- paste0(sub, ".zip")
    if (!zip_name %in% names(available)) next
    message("Downloading ", zip_name, " ...")
    zip_file <- tempfile(fileext = ".zip")
    utils::download.file(available[[zip_name]], zip_file, mode = "wb", quiet = TRUE)
    unpack_zip_files(zip_file, dest_dir, todo[dirname(todo) == sub])
    unlink(zip_file)
  }

  # 4. Check (files in a sub-folder are summarised as "folder/ (n files)")
  missing <- files[!file.exists(paths)]
  if (length(missing) > 0) {
    grp <- ifelse(dirname(missing) == ".", missing, paste0(dirname(missing), "/"))
    n <- table(grp)
    lbl <- ifelse(grepl("/$", names(n)), paste0(names(n), " (", n, " files)"), names(n))
    warning("Not in the Zenodo record, so missing in ", dest_dir, ":\n  ",
            paste(lbl, collapse = "\n  "), call. = FALSE)
  } else {
    message("Example data saved in ", dest_dir, ".")
  }
  invisible(paths)
}


#' Copy expected files out of a zip file
#'
#' The files are searched by name anywhere in the zip (they may sit in a
#' sub-folder of the zip) and copied to `dest_dir/<expected path>`.
#' Existing files are not overwritten.
#'
#' @param zip_file Path of the zip file.
#' @param dest_dir Folder for the example data.
#' @param files Expected files, relative to `dest_dir` (e.g. `"era5/ERA5_..."`).
#' @return Logical vector: was each file found in the zip? (invisibly)
unpack_zip_files <- function(zip_file, dest_dir, files) {
  tmp_dir <- tempfile("example_data_")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  utils::unzip(zip_file, exdir = tmp_dir)
  found <- list.files(tmp_dir, recursive = TRUE, full.names = TRUE)
  ok <- logical(length(files))
  for (k in seq_along(files)) {
    src <- found[basename(found) == basename(files[k])]
    dest <- file.path(dest_dir, files[k])
    if (!dir.exists(dirname(dest))) dir.create(dirname(dest), recursive = TRUE)
    if (length(src) >= 1) ok[k] <- file.copy(src[1], dest, overwrite = FALSE) || file.exists(dest)
  }
  invisible(ok)
}
