# Script version of the chapter '02-import-cleaning.qmd'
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
# 2 Import and cleaning ====
###############################################################################

library(dplyr, warn.conflicts = FALSE)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

# Importing the data ---------------------------------------------------------

## Route A: download directly from Movebank ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# # >>> ADJUST:
# # All settings are in config.R, section 3 (study ID, animals, time window,
# # columns).
# tracks <- download_movebank_study(
#   study_id    = movebank_study_id,
#   individuals = movebank_individuals,   # NULL = all animals
#   start       = movebank_start,         # NULL = no limit
#   end         = movebank_end,
#   attributes  = movebank_attributes,    # only the columns we need
#   cache_dir   = movebank_cache_dir,     # downloaded data are saved here
#   refresh     = movebank_refresh
# )

## Route B: read a CSV file (used for the example data) ----

if (data_source == "movebank") {   # set in config.R (example: "csv")
  # Route A (see above) - needs a Movebank login
  tracks <- download_movebank_study(
    study_id = movebank_study_id, individuals = movebank_individuals,
    start = movebank_start, end = movebank_end,
    attributes = movebank_attributes,
    cache_dir = movebank_cache_dir, refresh = movebank_refresh)
} else if (data_source == "move2") {
  # Route C (see below) - a move2 object, e.g. from MoveApps
  tracks <- from_move2(readRDS(file_tracks_move2))
} else {
  # Route B - CSV file
  tracks <- read_tracking_csv(
    file             = file_tracks_csv,   # set in config.R (example: data/example/00_RMdata.csv)
    column_map       = column_map,        # set in config.R (example: Movebank export names)
    tz               = timestamp_tz,      # set in config.R (example: "UTC")
    timestamp_format = timestamp_format   # set in config.R (example: NULL = detected automatically)
  )
}

## Route C: continue with data from move2 or MoveApps ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# tracks <- from_move2(readRDS(file_tracks_move2))   # set in config.R

## Mapping your columns to the standard schema ----

## Differences between tag manufacturers ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# move2::movebank_retrieve("study_attribute", study_id = movebank_study_id,
#                          sensor_type_id = "gps")$short_name

check_standard_schema(tracks)

dim(tracks)
count(tracks, individual_local_identifier, tag_local_identifier)

filter_log <- log_step(NULL, "Raw data", tracks)

# Fixes flagged as outliers in Movebank --------------------------------------

if (use_movebank_outlier_flags) {   # set in config.R (example: TRUE)
  tracks <- remove_marked_outliers(tracks)
}
filter_log <- log_step(filter_log, "Movebank outlier flags", tracks)

## Removing columns that are not needed ----

tracks <- drop_columns(tracks, columns_to_drop)   # set in config.R (list of column names)
names(tracks)

# Duplicated fixes -----------------------------------------------------------

tracks <- merge_duplicate_fixes(tracks)
filter_log <- log_step(filter_log, "Merge duplicates", tracks)

# Invalid positions ----------------------------------------------------------

tracks <- remove_invalid_locations(tracks)
filter_log <- log_step(filter_log, "Invalid positions", tracks)

# Time between fixes ---------------------------------------------------------

tracks <- calc_step_metrics(tracks)
summary(tracks$time_lag_s)

ggplot(filter(tracks, !is.na(time_lag_s)), aes(x = time_lag_s)) +
  geom_histogram(bins = 100, fill = "grey40") +
  scale_x_log10(breaks = c(1, 10, 60, 300, 3600, 86400),
                labels = c("1 s", "10 s", "1 min", "5 min", "1 h", "1 d")) +
  labs(x = "Time since previous fix", y = "Number of fixes") +
  theme_bw()

# Speed filter ---------------------------------------------------------------

example_rows <- tracks |>
  filter(individual_local_identifier == "kite_2",
         timestamp >= as.POSIXct("2018-03-07 12:33:50", tz = "UTC"),
         timestamp <= as.POSIXct("2018-03-07 13:03:22", tz = "UTC")) |>
  transmute(timestamp, location_long, location_lat, time_lag_s,
            step_m = round(step_m), speed_kmh = round(speed_kmh))
example_rows

tracks <- filter_speed_iterative(tracks,
                                 max_speed_kmh = max_speed_kmh,   # set in config.R (example: 100 km/h)
                                 method = "check_neighbours")
filter_log <- log_step(filter_log, "Speed filter", tracks)

# Check: the fastest remaining step must be below the threshold
max(tracks$speed_kmh, na.rm = TRUE)

## Check: the unit of the ground speed ----

check_ground_speed_unit(tracks)

# Optional: thinning bursts --------------------------------------------------

n_after_thinning <- suppressMessages(
  nrow(thin_bursts(tracks,
                   min_time_lag_s = min_time_lag_s)))   # set in config.R (example: 58 s)
message(sprintf("Preview only: thinning would remove %s of %s fixes (%.1f %%).",
                format(nrow(tracks) - n_after_thinning, big.mark = ","),
                format(nrow(tracks), big.mark = ","),
                100 * (1 - n_after_thinning / nrow(tracks))))

if (apply_burst_thinning) {   # set in config.R (example: FALSE = bursts are kept)
  tracks <- thin_bursts(tracks, min_time_lag_s = min_time_lag_s)   # set in config.R (example: 58 s)
  filter_log <- log_step(filter_log, "Burst thinning", tracks)
}

# Result ---------------------------------------------------------------------

## Summary of all cleaning steps ----

filter_log

## Overview per individual ----

summarise_tracks(tracks)

ggplot(tracks, aes(location_long, location_lat, colour = individual_local_identifier)) +
  geom_point(size = 0.2, alpha = 0.3) +
  coord_quickmap() +
  labs(x = "Longitude", y = "Latitude", colour = "Individual") +
  guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1))) +
  theme_bw()

## Saving the result ----

saveRDS(tracks, file_tracks_clean)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_clean)
