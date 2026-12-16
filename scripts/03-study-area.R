# Script version of the chapter '03-study-area.qmd'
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
# 3 Study area and period (optional) ====
###############################################################################

library(dplyr, warn.conflicts = FALSE)
library(ggplot2)
library(sf)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_clean)   # result of chapter 2
tracks_all <- tracks                   # unchanged copy, for comparisons
filter_log <- log_step(NULL, "Cleaned data (chapter 2)", tracks)

# Study area -----------------------------------------------------------------

## Where are the fixes? ----

if (clip_to_study_area) {   # set in config.R (example: TRUE)
  study_area <- read_study_area(file_study_area)   # set in config.R (example: aoi_hesse_3035.gpkg)
} else {
  study_area <- NULL
}

p <- ggplot() +
  geom_point(data = tracks, aes(location_long, location_lat,
                                colour = individual_local_identifier),
             size = 0.2, alpha = 0.3) +
  labs(x = "Longitude", y = "Latitude", colour = "Individual") +
  guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1))) +
  theme_bw()
if (!is.null(study_area)) {
  p <- p + geom_sf(data = st_transform(study_area, 4326), fill = NA,
                   colour = "black", linewidth = 0.6)
}
p + coord_sf(crs = 4326)

if (!is.null(study_area)) {
  tracks |>
    mutate(is_inside = in_area(tracks, study_area)) |>
    summarise(fixes = n(),
              inside = sum(is_inside),
              percent_inside = round(100 * mean(is_inside), 1),
              .by = individual_local_identifier)
}

## Clipping ----

if (clip_to_study_area) {
  tracks <- clip_to_area(tracks, study_area)
}
filter_log <- log_step(filter_log, "Clip to study area", tracks)

# Study period and season ----------------------------------------------------

# set in config.R (example: all three NULL = no filter)
if (!is.null(period_start) || !is.null(period_end) || !is.null(season_months)) {
  tracks <- filter_period(tracks, start = period_start, end = period_end,
                          months = season_months)
}
filter_log <- log_step(filter_log, "Study period / season", tracks)

tracks |>
  mutate(month = factor(month.abb[as.integer(format(timestamp, "%m"))], levels = month.abb)) |>
  ggplot(aes(month, fill = individual_local_identifier)) +
  geom_bar() +
  labs(x = NULL, y = "Number of fixes", fill = "Individual") +
  theme_bw()

# Daylight only --------------------------------------------------------------

night <- add_sun_times(tracks) |>
  mutate(is_night = timestamp < sunrise | timestamp > sunset)
night_share <- mean(night$is_night, na.rm = TRUE)
night |>
  summarise(fixes = n(),
            at_night = sum(is_night, na.rm = TRUE),
            percent_at_night = round(100 * mean(is_night, na.rm = TRUE), 1),
            .by = individual_local_identifier)

if (daylight_only) {   # set in config.R (example: FALSE = night fixes are kept)
  tracks <- filter_daylight(tracks,
                            buffer_min = daylight_buffer_min)   # set in config.R (example: 0 min)
}
filter_log <- log_step(filter_log, "Daylight only", tracks)

# The bounding box for all downloads -----------------------------------------

bbox <- get_bbox(tracks,
                 area      = study_area,       # NULL if not clipped
                 buffer_km = bbox_buffer_km)   # set in config.R (example: 30 km)
bbox

bbox_without_clipping <- get_bbox(tracks_all, area = NULL, buffer_km = bbox_buffer_km)
size_ratio <- bbox_size_km(bbox_without_clipping)[["area_km2"]] / bbox_size_km(bbox)[["area_km2"]]

p <- ggplot() +
  geom_point(data = tracks, aes(location_long, location_lat), size = 0.1,
             alpha = 0.2, colour = "grey40") +
  geom_sf(data = st_as_sfc(bbox), fill = NA, colour = "red",
          linetype = "dashed", linewidth = 0.8) +
  labs(x = "Longitude", y = "Latitude") +
  theme_bw()
if (!is.null(study_area)) {
  p <- p + geom_sf(data = st_transform(study_area, 4326), fill = NA,
                   colour = "black", linewidth = 0.6)
}
p + coord_sf(crs = 4326)

# Result ---------------------------------------------------------------------

## Summary of all steps ----

filter_log

## Overview per individual ----

summarise_tracks(tracks)

## Saving the result ----

saveRDS(tracks, file_tracks_area)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_area)
save_bbox(bbox, file_bbox)
