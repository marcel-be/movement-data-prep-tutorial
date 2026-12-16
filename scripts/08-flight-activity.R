# Script version of the chapter '08-flight-activity.qmd'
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
# 8 Flight activity (hidden Markov model) ====
###############################################################################

# What is a hidden Markov model? ---------------------------------------------

## Other approaches ----

library(dplyr, warn.conflicts = FALSE)
library(tidyr)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_landcover)   # result of chapter 7

# Step 1: Preparing the data -------------------------------------------------

## Acceleration magnitude (optional) ----

# >>> ADJUST:
# Raw acceleration units per g (gravity) of your tags.
# Ornitela: about 1000. Ask your manufacturer for other tags.
acc_scale <- 1000

tracks <- add_acc_magnitude(tracks, scale = acc_scale)

## Regular time intervals ----

# >>> ADJUST:
# Plausible range of each variable for the model (here flight height in m).
# Values outside are set to NA in the model copy only. Choose a wide range for your species.
hmm_value_limits <- list(
  flight_height = c(-500, 3000)
)

hmm_data <- prepare_hmm_data(tracks,
                             min_time_lag_s = hmm_min_time_lag_s,   # set in config.R (example: 240 s)
                             max_gap_s      = hmm_max_gap_s,        # set in config.R (example: NULL = no splitting)
                             value_limits   = hmm_value_limits)

hmm_data |>
  filter(!is.na(hmm_dt_s)) |>
  count(interval = cut(hmm_dt_s / 60, c(0, 4, 6, 15, 60, 360, Inf),
                       labels = c("< 4 min", "4–6 min", "6–15 min", "15–60 min",
                                  "1–6 h", "> 6 h"))) |>
  mutate(percent = round(100 * n / sum(n), 1))

# Step 2: Choosing initial values --------------------------------------------

hmm_limits <- list(ground_speed = c(0, 20), flight_height = c(-50, 300), acc_mag = c(0.5, 2))
plot_hmm_initial(hmm_data, hmm_init_values, limits = hmm_limits)

# Step 3: Fitting the model --------------------------------------------------

# >>> ADJUST:
# Number of individuals fitted at the same time (parallel).
# Each needs its own memory; use at most the number of CPU cores minus 1.
hmm_workers <- 3

hmm <- fit_hmm(hmm_data,
               streams = hmm_init_values,   # set in config.R (example: ground speed, flight height, acc_mag)
               workers = hmm_workers)

mutate(hmm$summary, resting = round(resting, 2), flying = round(flying, 2))

# Step 4: Back to all fixes --------------------------------------------------

tracks <- transfer_states(tracks, hmm$states,
                          max_dt_s = hmm_min_time_lag_s)   # set in config.R (example: 240 s)

# Step 5: Checking the result ------------------------------------------------

plot_hmm_states(tracks, hmm_init_values, limits = hmm_limits)

tracks |>
  filter(!is.na(p_flying)) |>
  count(p_flying = cut(p_flying, c(-0.01, 0.05, 0.5, 0.95, 1),
                       labels = c("< 0.05 (resting, certain)", "0.05–0.5",
                                  "0.5–0.95", "> 0.95 (flying, certain)"))) |>
  mutate(percent = round(100 * n / sum(n), 1))

daily <- tracks |>
  filter(!is.na(activity)) |>
  mutate(hour = as.integer(format(timestamp_local, "%H"))) |>
  summarise(flying = mean(activity == "flying"), n = n(),
            .by = c(individual_local_identifier, hour)) |>
  filter(n >= 50)
ggplot(daily, aes(hour, 100 * flying, colour = individual_local_identifier)) +
  geom_line() + geom_point(size = 1) +
  labs(x = "hour of the day (local time)", y = "fixes flying (%)", colour = NULL) +
  theme_bw()

ind <- tracks$individual_local_identifier[1]
day <- tracks |>
  filter(individual_local_identifier == ind, activity == "flying", activity_source == "hmm") |>
  count(date = as.Date(timestamp_local)) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  pull(date)
one_day_long <- tracks |>
  filter(individual_local_identifier == ind, as.Date(timestamp_local) == day) |>
  select(timestamp_local, activity,
         `ground speed (m/s)` = ground_speed, `flight height (m)` = flight_height) |>
  pivot_longer(c(`ground speed (m/s)`, `flight height (m)`), names_to = "variable") |>
  mutate(variable = factor(variable, levels = c("ground speed (m/s)", "flight height (m)")))
ggplot(one_day_long, aes(timestamp_local, value)) +
  geom_line(colour = "grey70") +
  geom_point(aes(colour = activity), size = 0.8) +
  scale_colour_manual(values = c(resting = "darkorange", flying = "steelblue")) +
  facet_wrap(~ variable, scales = "free_y", ncol = 1) +
  labs(x = paste(ind, day), y = NULL, colour = "state") +
  theme_bw()

# Result ---------------------------------------------------------------------

saveRDS(tracks, file_tracks_activity)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_activity)
