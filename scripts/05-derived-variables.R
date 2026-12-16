# Script version of the chapter '05-derived-variables.qmd'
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
# 5 Derived weather and time variables ====
###############################################################################

library(dplyr, warn.conflicts = FALSE)
library(tidyr)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_era5)   # result of chapter 4

# Wind -----------------------------------------------------------------------

## Speed and direction ----

## Wind at hub height ----

tracks <- add_wind_variables(tracks,
                             hub_height_m = hub_height_m)   # set in config.R (example: 160 m)

wind_long <- tracks |>
  select(`10 m` = wind_speed_10m, `100 m` = wind_speed_100m, hub = wind_speed_hub) |>
  pivot_longer(everything(), names_to = "height", values_to = "speed") |>
  mutate(height = factor(height, levels = c("10 m", "100 m", "hub"),
                         labels = c("10 m", "100 m", paste0(hub_height_m, " m (hub height)"))))
ggplot(wind_long, aes(speed, colour = height)) +
  geom_density() +
  labs(x = "Wind speed (m/s)", y = "Density", colour = "Height above ground") +
  theme_bw()

# Temperature lapse rate and temperature at sea level ------------------------

tracks <- add_lapse_rate(tracks,
                         fallback = lapse_rate_fallback)   # set in config.R (example: -0.0065 K/m)

ggplot(tracks, aes(factor(as.integer(format(timestamp, "%H", tz = local_tz))),
                   lapse_rate * 100)) +
  geom_boxplot(outlier.size = 0.3, outlier.alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_hline(yintercept = -0.65, colour = "red") +
  labs(x = paste0("Hour of the day (", local_tz, ")"),
       y = "Lapse rate (°C per 100 m)",
       caption = "Red line: standard atmosphere (-0.65 °C per 100 m)") +
  theme_bw()

# Time variables -------------------------------------------------------------

tracks <- add_time_variables(tracks,
                             tz = local_tz)   # set in config.R (example: "CET")

sub <- tracks |>
  filter(format(timestamp, "%m") %in% c("03", "06")) |>
  mutate(month = factor(format(timestamp, "%B"), levels = c("March", "June")))
ggplot(sub, aes(time_since_sunrise_h, colour = month)) +
  geom_freqpoly(binwidth = 0.5, linewidth = 0.8) +
  labs(x = "Time since sunrise (h)", y = "Number of fixes", colour = NULL) +
  theme_bw()

# Result ---------------------------------------------------------------------

saveRDS(tracks, file_tracks_derived)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_derived)
