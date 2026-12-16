# Script version of the chapter '06-flight-height.qmd'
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
# 6 Flight height ====
###############################################################################

# Why flight height is hard to measure ---------------------------------------

## Two sensors, two kinds of error ----

## GPS is more accurate in bursts ----

## Correcting barometric height with the weather ----

## Calibrating the remaining sensor bias ----

## From height above sea level to height above ground ----

## What not to do ----

# Setup ----------------------------------------------------------------------

library(dplyr, warn.conflicts = FALSE)
library(tidyr)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_derived)   # result of chapter 5
tags   <- read_tags(file_tags)           # transmitter table
tags

# Step 1: GPS height and height references -----------------------------------

tracks <- add_gps_height(tracks, tags,
                         target_geoid = target_geoid)   # set in config.R (example: "EGM2008")

# Step 2: Correcting barometric height with the weather ----------------------

tracks <- remove_constant_baro(tracks)

tracks <- correct_barometric_height(tracks,
                                    standard = baro_standard)   # set in config.R (example: 1013.25 hPa, 288.15 K, -0.0065 K/m)

daily_long <- tracks |>
  filter(ground_speed > calib_min_speed_ms) |>
  mutate(date = as.Date(timestamp)) |>
  summarise(pressure    = mean(era5_msl) / 100,
            uncorrected = median(height_gps - bar_barometric_height),
            corrected   = median(height_gps - height_baro_corrected),
            n = n(),
            .by = c(tag_local_identifier, date)) |>
  filter(n >= 10) |>
  pivot_longer(c(uncorrected, corrected),
               names_to = "barometric height", values_to = "difference") |>
  mutate(`barometric height` = factor(`barometric height`, levels = c("uncorrected", "corrected")))
ggplot(daily_long, aes(pressure, difference, colour = `barometric height`)) +
  geom_point(alpha = 0.3, size = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  scale_colour_manual(values = c(uncorrected = "grey50", corrected = "steelblue")) +
  labs(x = "Sea-level pressure (hPa, ERA5)", y = "GPS height − barometric height (m)") +
  theme_bw()

# Step 3: Calibrating the barometric sensors ---------------------------------

## Way A: stationary test run (optional) ----

if (use_test_run) {
  test <- read_calibration_test(file_calibration_test)   # set in config.R

  # >>> ADJUST:
  # Tags tested together at the same place form one test session.
  # In the example, tags tag_1 and tag_2 were tested together in 2017 and
  # tag_3 alone in 2019. Without a test_session column, every tag is its
  # own session.
  # If you know the height of the test site (m above the target geoid), add it
  # as a column instead, e.g. test <- mutate(test, reference_height = 356.4)
  test <- mutate(test, test_session = format(timestamp, "%Y"))

  test <- add_lapse_rate(test, fallback = lapse_rate_fallback)   # chapter 5
  test <- add_gps_height(test, tags, target_geoid = target_geoid)
  test <- correct_barometric_height(test, standard = baro_standard)
  calib_A <- calibrate_test_run(test)
  calib_A
} else {
  calib_A <- NULL
}

## Way B: comparison with GPS height ----

tracks <- mark_bursts(tracks, max_lag_s = burst_max_lag_s)   # set in config.R (example: 10 s)

settle <- tracks |>
  filter(!is.na(burst_id)) |>
  mutate(diff = height_gps - height_baro_corrected) |>
  mutate(diff_end = median(diff[burst_time_s >= max(burst_time_s) - 15]), .by = burst_id) |>
  filter(burst_time_s < 60) |>
  mutate(second = 5 * floor(burst_time_s / 5)) |>
  summarise(deviation = median(abs(diff - diff_end)), .by = second)
ggplot(settle, aes(second + 2.5, deviation)) +
  geom_col(fill = "steelblue", width = 4.5) +
  geom_vline(xintercept = burst_skip_s, linetype = "dashed") +
  labs(x = "Seconds since the start of the burst",
       y = "Deviation from the end of the burst (m)",
       caption = "Dashed line: burst_skip_s (fixes before it are not used)") +
  theme_bw()

calib_B <- calibrate_from_gps(tracks,
                              min_speed_ms = calib_min_speed_ms,   # set in config.R (example: 2 m/s)
                              burst_skip_s = burst_skip_s,         # set in config.R (example: 30 s)
                              min_fixes    = calib_min_fixes)      # set in config.R (example: 100)
calib_B

## Choosing the calibration ----

device_errors <- choose_device_error(tags, calib_A, calib_B,
                                     method = calibration_method)   # set in config.R (example: "auto")
select(device_errors, tag_local_identifier, device_error_A, device_error_B, fixes_B,
       device_error, calibration)
tracks <- apply_calibration(tracks, device_errors)

# Step 4: Flight height above ground -----------------------------------------

tracks <- add_ground_height(tracks, dtm_file = file_dtm)   # set in config.R (example: Hengl et al. 2020)
tracks <- add_flight_height(tracks)

ggplot(filter(tracks, !is.na(flight_height)),
       aes(flight_height, fill = ground_speed > calib_min_speed_ms)) +
  geom_histogram(binwidth = 10, position = "identity", alpha = 0.6) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  coord_cartesian(xlim = c(-100, 500)) +
  scale_fill_manual(values = c(`FALSE` = "grey50", `TRUE` = "steelblue"),
                    labels = c(`FALSE` = "up to 2 m/s (mostly resting)", `TRUE` = "above 2 m/s (flying)")) +
  labs(x = "Flight height above ground (m)", y = "Number of fixes", fill = "Ground speed") +
  theme_bw()

## Plausibility check: do the height references fit? ----

height_check <- check_height_reference(tracks, tags, max_speed_ms = 0.3,
                                       target_geoid = target_geoid)   # set in config.R (example: "EGM2008")
height_check

resting_long <- tracks |>
  filter(!is.na(ground_speed), ground_speed < 0.3) |>
  transmute(tag = tag_local_identifier,
            GPS = height_gps - height_ground,
            `barometer (not calibrated)` = height_baro_corrected - height_ground) |>
  pivot_longer(-tag, names_to = "sensor", values_to = "height") |>
  filter(!is.na(height)) |>
  mutate(sensor = factor(sensor, levels = c("GPS", "barometer (not calibrated)"))) |>
  left_join(rename(select(tags, tag_local_identifier, height_reference), tag = tag_local_identifier),
            by = "tag")
N <- median(height_check$geoid_N)
ggplot(resting_long, aes(tag, height, fill = height_reference)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 30, fill = "grey85") +
  geom_hline(yintercept = c(-N, N), linetype = "dashed", colour = "grey40") +
  geom_boxplot(outlier.shape = NA, width = 0.5) +
  coord_cartesian(ylim = c(-80, 100)) +
  facet_wrap(~ sensor) +
  labs(x = "Tag", y = "Height above ground (m)", fill = "height_reference\n(tags.csv)") +
  theme_bw()

# Step 5: How good is the calibration? Comparing way A and way B -------------

err_A <- device_errors$device_error_A[match(tracks$tag_local_identifier, device_errors$tag_local_identifier)]
err_B <- device_errors$device_error_B[match(tracks$tag_local_identifier, device_errors$tag_local_identifier)]
compare <- tracks |>
  transmute(tag_local_identifier, timestamp, ground_speed, sunrise, sunset,
            height_gps, flight_height_gps,
            height_baro_A        = height_baro_corrected + err_A,
            height_baro_B        = height_baro_corrected + err_B,
            flight_height_baro_A = height_baro_corrected + err_A - height_ground,
            flight_height_baro_B = height_baro_corrected + err_B - height_ground)

## Check 1: Is the device error constant over time? ----

drift <- compare |>
  filter(ground_speed > calib_min_speed_ms) |>
  mutate(month = as.Date(format(timestamp, "%Y-%m-01"))) |>
  summarise(`way A` = median(height_gps - height_baro_A),
            `way B` = median(height_gps - height_baro_B),
            n = n(),
            .by = c(tag_local_identifier, month)) |>
  filter(n >= 30) |>
  pivot_longer(c(`way A`, `way B`), names_to = "calibration", values_to = "difference")
ggplot(drift, aes(month, difference, colour = tag_local_identifier)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() + geom_point(size = 1) +
  facet_wrap(~calibration) +
  labs(x = NULL, y = "GPS − calibrated barometric height (m)", colour = "Tag") +
  theme_bw()

## Check 2: Are resting birds at a plausible height? ----

compare |>
  mutate(activity = case_when(
    ground_speed > calib_min_speed_ms ~ "flying",
    ground_speed < 0.3 & (timestamp < sunrise | timestamp > sunset) ~ "resting at night"
  )) |>
  filter(!is.na(activity)) |>
  rename(tag = tag_local_identifier) |>
  summarise(fixes           = n(),
            `barometer (A)` = round(median(flight_height_baro_A, na.rm = TRUE)),
            `barometer (B)` = round(median(flight_height_baro_B, na.rm = TRUE)),
            GPS             = round(median(flight_height_gps, na.rm = TRUE)),
            .by = c(tag, activity)) |>
  arrange(activity, tag)

## What does this mean? ----

## Going further: state-space models ----

# Extreme values -------------------------------------------------------------

# >>> ADJUST:
# Limits (m above ground) for the overview of extreme flight heights.
# Nothing is removed; values outside are only counted.
# Change them here to try other limits.
height_check_limits <- c(-200, 1000)

summarise_extreme_heights(tracks, columns = c("flight_height_baro", "flight_height_gps"),
                          lower = height_check_limits[1], upper = height_check_limits[2])

# Result ---------------------------------------------------------------------

saveRDS(tracks, file_tracks_height)
write.csv(device_errors, file.path(dir_processed, "06_device_errors.csv"), row.names = FALSE)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_height)
