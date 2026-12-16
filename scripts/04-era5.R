# Script version of the chapter '04-era5.qmd'
# Explanations for every step: https://marcel-be.github.io/movement-data-prep-tutorial/
#
# How to use: open the project (.Rproj) in RStudio, then run this script
# line by line (Ctrl+Enter) or completely (Ctrl+Shift+S).
# The outline button (top right of the editor) shows all sections.
#
# Run this script inside the downloaded project: it needs config.R, the
# functions in R/ and the results of the previous chapters.
# Package versions: see renv.lock; install them with renv::restore()
# (chapter 1, 'R packages').
#
# Note: this file is created from the chapter by tools/make_scripts.R.
# You can change it freely for your own tests, but your changes are
# overwritten when the scripts are created again. Keep a copy under
# another name if you want to keep your changes.

###############################################################################
# 4 Weather data from ERA5 ====
###############################################################################

library(dplyr, warn.conflicts = FALSE)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_area)   # result of chapter 3
bbox   <- read_bbox(file_bbox)        # bounding box from chapter 3

# Which weather variables? ---------------------------------------------------

# Downloading ERA5 data ------------------------------------------------------

## Yearly files (default) ----

era5_area(bbox)    # north, west, south, east in degrees

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# download_era5(variables = era5_variables,   # set in config.R (example: 9 variables)
#               years     = era5_years,       # set in config.R (example: 2018:2020)
#               area      = era5_area(bbox),
#               dir       = dir_era5)         # set in config.R (example: data/example/era5)

## Monthly files (optional) ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# months <- era5_months(tracks, buffer_km = bbox_buffer_km)   # set in config.R (example: 30 km)
# months                                                        # one row per month: year, month, area
# download_era5(variables = era5_variables,   # set in config.R (example: 9 variables)
#               months    = months,
#               dir       = dir_era5)         # set in config.R (example: data/example/era5)
# check_era5_files(era5_variables, dir = dir_era5, months = months)

## Downloading your own data ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# crop_era5_files(in_files = list.files("path/to/large/files", pattern = "\\.nc$",
#                                       full.names = TRUE),
#                 area     = era5_area(bbox),
#                 out_dir  = dir_era5)

check_era5_files(era5_variables, era5_years, dir_era5)

# Annotating the fixes -------------------------------------------------------

tracks <- annotate_era5(tracks,
                        variables  = era5_variables,    # set in config.R (example: 9 variables)
                        dir        = dir_era5,          # set in config.R (example: data/example/era5)
                        workers    = era5_workers,      # set in config.R (example: 1)
                        chunk_days = era5_chunk_days)   # set in config.R (example: 31 days)

attr(tracks, "era5_units")

## Plausibility check ----

one <- tracks |>
  filter(individual_local_identifier == individual_local_identifier[1],
         format(timestamp, "%Y") == format(timestamp[1], "%Y"))
ggplot(one, aes(timestamp, era5_t2m - 273.15)) +
  geom_point(size = 0.3, alpha = 0.3) +
  labs(x = NULL, y = "Temperature at 2 m (°C)",
       title = paste(one$individual_local_identifier[1], format(one$timestamp[1], "%Y"))) +
  theme_bw()

tracks |>
  reframe(statistic = c("minimum", "median", "maximum"),
          across(all_of(era5_variables$column),
                 function(x) round(quantile(x, c(0, 0.5, 1), na.rm = TRUE), 1)))

# Saving the result ----------------------------------------------------------

saveRDS(tracks, file_tracks_era5)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_era5)
