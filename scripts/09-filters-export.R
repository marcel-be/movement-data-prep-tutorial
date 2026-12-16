# Script version of the chapter '09-filters-export.qmd'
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
# 9 Study-specific filters and export ====
###############################################################################

library(dplyr, warn.conflicts = FALSE)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_activity)   # result of chapter 8

# Step 1: Information on the individuals -------------------------------------

individuals <- read_individuals(file_individuals)   # set in config.R (example: individuals.csv)
individuals

tracks <- add_individual_info(tracks, individuals)

## Age class in every year ----

tracks <- add_age_class(tracks,
                        years_until_adult = years_until_adult)   # set in config.R (example: 3)
count(tracks, individual_local_identifier, year, age_class)

# Step 2: Phases of the year -------------------------------------------------

year_phases   # set in config.R
tracks <- add_phase(tracks,
                    phases = year_phases,   # set in config.R (see above)
                    tz     = local_tz)      # set in config.R (example: "CET")

phase_activity <- tracks |>
  filter(!is.na(activity)) |>
  summarise(flying = 100 * mean(activity == "flying"), n = n(),
            .by = c(individual_local_identifier, sex, phase))
ggplot(phase_activity, aes(phase, flying, fill = sex)) +
  geom_col() +
  facet_wrap(~ individual_local_identifier) +
  labs(x = NULL, y = "fixes flying (%)") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.margin = margin(5, 5, 5, 30))   # room for the rotated labels

# Step 3: Selecting the fixes for your study ---------------------------------

study_filter   # set in config.R

tracks <- apply_study_filter(tracks, study_filter)

# Step 4: Minimum tracking duration ------------------------------------------

tracking_duration(tracks)

tracks <- filter_min_duration(tracks,
                              min_days = min_tracking_days)   # set in config.R (example: 30 days)

# Step 5: Time series for statistical models ---------------------------------

tracks <- add_series_start(tracks)

# Step 6: Export -------------------------------------------------------------

## What happened to the data? ----

overview <- workflow_overview(c(
  "2 Import & cleaning"     = file_tracks_clean,
  "3 Study area & period"   = file_tracks_area,
  "4 ERA5"                  = file_tracks_era5,
  "5 Derived variables"     = file_tracks_derived,
  "6 Flight height"         = file_tracks_height,
  "7 Land cover"            = file_tracks_landcover,
  "8 Flight activity"       = file_tracks_activity
))
rbind(overview,
      data.frame(step = "9 Study-specific filters", file = "(not saved yet)",
                 fixes = nrow(tracks),
                 individuals = n_distinct(tracks$individual_local_identifier)))

## Writing the files ----

export_tracks(tracks,
              dir        = dir_export,       # set in config.R (example: data/final)
              name       = export_name,      # set in config.R (example: tracks_final)
              columns    = export_columns,   # set in config.R (example: NULL = all columns)
              formats    = export_formats,   # set in config.R (example: rds, csv, move2)
              track_data = individuals)      # information on the animals (step 1)

dictionary <- column_dictionary(tracks)
dictionary[dictionary$chapter == "9", ]

## Optional: a second data set without bursts ----

if (!is.null(export_min_time_lag_s)) {
  tracks_thinned <- thin_bursts(tracks,
                                min_time_lag_s = export_min_time_lag_s)   # set in config.R (example: 58 s)
  export_tracks(tracks_thinned,
                dir        = dir_export,
                name       = paste0(export_name, "_thinned"),
                columns    = export_columns,
                formats    = export_formats,
                track_data = individuals)
}

# Result ---------------------------------------------------------------------
