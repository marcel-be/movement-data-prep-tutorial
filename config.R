# =============================================================================
# config.R – the ONE place where you adapt the tutorial to your data
# =============================================================================
# Every chapter starts with source("config.R").
# Lines marked with "# >>> ADJUST:" are the places you may need to change for
# your own species, devices or study area.
# Everything else can usually stay as it is.
#
# All paths are relative to the project folder (the folder that contains this
# file). Open the project via the .Rproj file in RStudio, then they just work.
# =============================================================================

# ---- 1. General switches ----------------------------------------------------

# >>> ADJUST:
# TRUE = use the example data shipped in data/example/ (red kites, Hesse).
# FALSE = use your own data and run all downloads (Movebank, ERA5, land cover,
# terrain), which needs the accounts described in chapter 1.
use_example_data <- TRUE   # default: TRUE

# ---- 2. Folders and files ---------------------------------------------------

# Example data (download from Zenodo, chapter 1)
dir_example <- "data/example"

# >>> ADJUST:
# Where your own raw data live.
dir_raw <- "data/raw"

# Results of each chapter are written here
dir_processed <- "data/processed"

# Zenodo record of the example data (https://doi.org/10.5281/zenodo.25281703),
# used by get_example_data() in chapter 1.
# The newest version of the record is downloaded automatically.
# The number is that of the first version (the Zenodo API needs it, not the DOI).
example_data_record <- "25281704"

# ERA5 files of the example data (chapter 4): Hesse 2018-2020,
# one file per variable and year
example_era5_names <- c(
  "sl_wind_u_10m",
  "sl_wind_v_10m",
  "sl_wind_u_100m",
  "sl_wind_v_100m",
  "sl_surface_temp",
  "sl_surface_pressure",
  "sl_surface_geopot",
  "pl_geopot",
  "pl_temp"
)
example_era5_years <- 2018:2020

# CLCplus Backbone 2023 tiles (100 x 100 km) of the example (chapter 7);
# named after the lower-left corner in the EEA grid (EPSG:3035)
example_clcplus_tiles <- c(
  "E41N28",
  "E41N29",
  "E41N30",
  "E41N31",
  "E41N32",
  "E42N28",
  "E42N29",
  "E42N30",
  "E42N31",
  "E42N32",
  "E43N28",
  "E43N29",
  "E43N30",
  "E43N31",
  "E43N32"
)

# Files the example data set contains
example_data_files <- c(
  "00_RMdata.csv",                  # GPS data of three red kites (Movebank export)
  "aoi_hesse_3035.gpkg",            # study area: Hesse + 2 km buffer
  "dtm_hengl2020_hesse.tif",        # terrain model (chapter 6)
  "calibration_testdata_ERA5.csv",  # stationary test run of the tags (chapter 6)
  # ERA5 weather data (chapter 4): 9 variables x 3 years = 27 files
  file.path("era5", paste0("ERA5_",
                           rep(example_era5_names, times = length(example_era5_years)),
                           "_",
                           rep(example_era5_years, each = length(example_era5_names)),
                           ".nc")),
  # land cover (chapter 7): 15 CLCplus tiles
  file.path("clcplus_2023", paste0("CLMS_CLCPLUS_RAS_S2023_R10m_",
                                   example_clcplus_tiles,
                                   "_03035_V01_R00.tif"))
)

# >>> ADJUST:
# Your own tracking data as CSV.
# Ignored if use_example_data = TRUE or if you download directly from Movebank
# (see section 3).
file_tracks_csv <- if (use_example_data) {
  file.path(dir_example, "00_RMdata.csv")
} else {
  file.path(dir_raw, "my_tracking_data.csv")
}

# >>> ADJUST:
# Table with one row per transmitter (height reference, device error ...).
# Fill in tags.csv for your own devices (see chapter 0).
file_tags <- "tags.csv"

# Output of chapter 2 (cleaned tracks)
file_tracks_clean <- file.path(dir_processed, "02_tracks_clean.rds")

# ---- 3. Data source: Movebank download, CSV file or move2 object -------------

# >>> ADJUST:
# "csv" = read file_tracks_csv.
# "movebank" = download the study directly with move2 (needs a Movebank login,
# see chapter 1).
# "move2" = read a move2 object saved as .rds file (file_tracks_move2), e.g.
# the result of a MoveApps workflow or of your own move2 code.
data_source <- "csv"

# >>> ADJUST:
# move2 object saved with saveRDS(). Only used when data_source = "move2".
file_tracks_move2 <- file.path(dir_raw, "my_tracks_move2.rds")

# >>> ADJUST:
# Movebank study ID (number in the URL of your study page).
# Only used when data_source = "movebank". NA = not set.
movebank_study_id <- 276968983

# >>> ADJUST:
# Which animals to download (names as in Movebank, column
# "individual_local_identifier"), e.g. c("kite_1", "kite_2").
# NULL = all animals of the study (can be several GB!).
movebank_individuals <- NULL

# >>> ADJUST:
# Time window to download (UTC), e.g. "2018-01-01".
# NULL = from the first fix / until the last fix.
movebank_start <- NULL
movebank_end   <- NULL

# >>> ADJUST:
# Columns to download. Only these are transferred, which keeps the download
# much smaller than "all columns".
# Add Movebank names (with underscores) if you need more, or use "all".
# "visible" holds the Movebank outlier flags (see chapter 2).
# Columns your tags do not deliver are skipped with a message, so the same
# list works for Ornitela, Anitra, e-obs, ... (see chapter 2).
movebank_attributes <- c(
  "timestamp",
  "location_long",
  "location_lat",
  "ground_speed",
  "height_above_msl",
  "height_above_ellipsoid",
  "bar_barometric_height",
  "bar_barometric_pressure",
  "acceleration_raw_x",
  "acceleration_raw_y",
  "acceleration_raw_z",
  "gps_hdop",
  "visible"
)

# Downloaded data are saved per animal in this folder and re-used next time,
# so the (large) download runs only once.
movebank_cache_dir <- file.path(dir_raw, paste0("movebank_", movebank_study_id))

# >>> ADJUST:
# TRUE = download again although saved files exist (e.g. new data in Movebank,
# or you changed the animals, the time window or the columns above).
# Set back to FALSE afterwards.
movebank_refresh <- FALSE

# ---- 4. Column names: mapping to the standard schema ------------------------
# All chapters expect the standard column names on the LEFT.
# Write the name of the matching column in YOUR file on the RIGHT (original
# spelling is fine, e.g. "individual-local-identifier").
# For a Movebank export nothing needs to change.
# Optional variables (all but the first five) that are not in your data are
# skipped with a message, so you do not have to delete those lines.

# >>> ADJUST:
# Right-hand side = column names in your data.
column_map <- c(
  individual_local_identifier = "individual-local-identifier",  # animal ID (required)
  tag_local_identifier        = "tag-local-identifier",         # tag ID (required)
  timestamp                   = "timestamp",                    # date + time (required)
  location_long               = "location-long",                # longitude, WGS84 (required)
  location_lat                = "location-lat",                 # latitude, WGS84 (required)
  ground_speed                = "ground-speed",                 # m/s
  height_above_msl            = "height-above-msl",             # GPS height above sea level (m)
  height_above_ellipsoid      = "height-above-ellipsoid",       # GPS height above ellipsoid (m)
  bar_barometric_height       = "bar:barometric-height",        # barometric height (m)
  bar_barometric_pressure     = "bar:barometric-pressure",      # barometric pressure (hPa)
  acceleration_raw_x          = "acceleration-raw-x",           # raw acceleration (optional)
  acceleration_raw_y          = "acceleration-raw-y",
  acceleration_raw_z          = "acceleration-raw-z"
)

# >>> ADJUST:
# Time zone of the timestamps IN YOUR FILE.
# Movebank always delivers UTC. Everything is converted to UTC internally.
timestamp_tz <- "UTC"

# >>> ADJUST:
# Format of the timestamp if it is not "YYYY-mm-dd HH:MM:SS",
# e.g. "%d.%m.%Y %H:%M:%S". NULL = automatic.
timestamp_format <- NULL

# >>> ADJUST:
# Columns you do not need later (saves memory).
# Mainly needed for CSV exports, which contain all columns. A Movebank
# download (route A) only contains the columns in movebank_attributes, so
# little is left to remove there.
# Names that do not exist in your data are ignored.
# Use character(0) to keep all columns.
columns_to_drop <- c(
  "visible",
  "deployment_id",
  "import_marked_outlier",
  "manually_marked_outlier",
  "battery_charge_percent",
  "battery_charging_current",
  "tag_voltage",
  "gps_satellite_count",
  "gps_time_to_fix",
  "gls_light_level",
  "mag_magnetic_field_raw_x",
  "mag_magnetic_field_raw_y",
  "mag_magnetic_field_raw_z",
  "orn_transmission_protocol",
  "sensor_type",
  "individual_taxon_canonical_name",
  "study_name"
)

# ---- 5. Cleaning parameters (chapter 2) -------------------------------------

# >>> ADJUST:
# TRUE = remove fixes that were flagged as outliers in Movebank
# (column "visible" = FALSE).
# FALSE = apply only the filters of this tutorial.
use_movebank_outlier_flags <- TRUE

# >>> ADJUST:
# Maximum plausible speed between two fixes in km/h.
# Depends on the species (red kite: 100 km/h).
# Steps faster than this are treated as GPS errors.
max_speed_kmh <- 100

# >>> ADJUST:
# OPTIONAL burst thinning already in chapter 2.
# FALSE (default) = keep all fixes. Bursts (fixes seconds apart) are valuable
# for calibrating the barometric height (chapter 6); analyses that need
# regular intervals (e.g. the HMM in chapter 8) thin the data themselves.
# TRUE = keep only fixes at least min_time_lag_s apart already here. This
# saves a lot of computing time in later steps (e.g. ERA5 annotation), e.g. if
# your tags have no barometer.
apply_burst_thinning <- FALSE

# >>> ADJUST:
# Minimum time between two kept fixes in seconds.
# Choose it just below your regular sampling interval or a round value.
# The red-kite data use 58 s so that 1-min fixes with small clock jitter are
# kept.
min_time_lag_s <- 58

# ---- 6. Study area and period (chapter 3, all steps optional) ---------------

# >>> ADJUST:
# TRUE = keep only fixes inside the study area polygon.
# FALSE = keep all fixes (all downloads then cover the whole range of your
# animals, e.g. including migration routes).
clip_to_study_area <- TRUE

# >>> ADJUST:
# Your study area as a vector file (GeoPackage, shapefile, ...) in any
# coordinate reference system.
# Only used if clip_to_study_area = TRUE.
file_study_area <- if (use_example_data) {
  file.path(dir_example, "aoi_hesse_3035.gpkg")     # Hesse + 2 km buffer
} else {
  file.path(dir_raw, "my_study_area.gpkg")
}

# >>> ADJUST:
# Study period (first and last day, "YYYY-mm-dd", UTC). NULL = no limit.
period_start <- NULL
period_end   <- NULL

# >>> ADJUST:
# Months to keep, e.g. 3:8 = March to August (breeding season).
# NULL = all months.
season_months <- NULL

# >>> ADJUST:
# TRUE = keep only fixes between sunrise and sunset (e.g. for diurnal species
# when only flight behaviour is of interest).
daylight_only <- FALSE

# >>> ADJUST:
# Minutes added before sunrise and after sunset when daylight_only = TRUE
# (e.g. 30 to include twilight).
daylight_buffer_min <- 0

# >>> ADJUST:
# Buffer (km) around the study area (or around all fixes) for the bounding
# box used by ALL downloads (chapters 4, 6, 7).
# At least ~30 km, so that the ERA5 weather grid (cells of about 25-30 km)
# extends beyond the outermost fix.
bbox_buffer_km <- 30

# Output of chapter 3
file_tracks_area <- file.path(dir_processed, "03_tracks_study_area.rds")
file_bbox        <- file.path(dir_processed, "03_bbox.gpkg")

# ---- 7. ERA5 weather data (chapter 4) --------------------------------------

# >>> ADJUST:
# Folder with the ERA5 files (one file per variable and year, named
# ERA5_<file_name>_<year>.nc, or optionally one file per variable and month,
# named ERA5_<file_name>_<year>_<month>.nc, see chapter 4).
# Files you already have (e.g. from an earlier project) can be put here and
# are re-used.
dir_era5 <- if (use_example_data) {
  file.path(dir_example, "era5")    # Hesse 2018-2020, shipped with the example data
} else {
  file.path(dir_raw, "era5")
}

# >>> ADJUST:
# Years to download. Must cover all years of your fixes.
era5_years <- 2018:2020

# >>> ADJUST:
# ERA5 variables, one line per variable with four entries:
# 1. file_name = short name used in the file name.
# 2. variable = name of the variable in the Climate Data Store.
# 3. pressure_level = NA for "single levels" (surface data), otherwise the
# pressure level in hPa (900 hPa = about 1,000 m a.s.l.).
# 4. column = name of the new column in your data.
# The nine lines below are needed by chapters 5 and 6.
# To add a variable, add a line, e.g. for precipitation:
# "sl_surface_prec", "total_precipitation", NA, "era5_precipitation",
era5_variables <- matrix(ncol = 4, byrow = TRUE, data = c(
  "sl_wind_u_10m",       "10m_u_component_of_wind",  NA,  "era5_u10",
  "sl_wind_v_10m",       "10m_v_component_of_wind",  NA,  "era5_v10",
  "sl_wind_u_100m",      "100m_u_component_of_wind", NA,  "era5_u100",
  "sl_wind_v_100m",      "100m_v_component_of_wind", NA,  "era5_v100",
  "sl_surface_temp",     "2m_temperature",           NA,  "era5_t2m",
  "sl_surface_pressure", "mean_sea_level_pressure",  NA,  "era5_msl",
  "sl_surface_geopot",   "geopotential",             NA,  "era5_z_surface",
  "pl_geopot",           "geopotential",             900, "era5_z_900",
  "pl_temp",             "temperature",              900, "era5_t_900"
))
# (turn the lines above into a table; nothing to change here)
era5_variables <- data.frame(
  file_name      = era5_variables[, 1],
  variable       = era5_variables[, 2],
  pressure_level = as.numeric(era5_variables[, 3]),
  column         = era5_variables[, 4]
)

# >>> ADJUST:
# Number of variables annotated at the same time (parallel processing).
# 1 is fast enough for most data sets; use more only for very large data
# (each worker needs its own memory).
era5_workers <- 1

# >>> ADJUST:
# Number of days read from an ERA5 file at once.
# Memory needed per block: grid points east-west x north-south x hours x 8
# bytes, e.g. Hesse: < 1 MB, whole Europe (about 280 x 150 grid points):
# about 250 MB for 31 days.
# Reduce (e.g. to 7) if R runs out of memory; smaller blocks are a little
# slower.
era5_chunk_days <- 31

# Output of chapter 4
file_tracks_era5 <- file.path(dir_processed, "04_tracks_era5.rds")

# ---- 8. Derived weather and time variables (chapter 5) ----------------------

# >>> ADJUST:
# Height (m above ground) to which the wind speed is extrapolated.
# Any height can be used; the example uses 160 m, the typical hub height of
# modern wind turbines. (The wind at the flight height of each fix can be
# computed the same way once the flight height is known, see chapter 6.)
hub_height_m <- 160

# >>> ADJUST:
# Lapse rate (K/m) used where it cannot be computed from ERA5
# (standard atmosphere: -0.0065 K/m = -0.65 °C per 100 m).
lapse_rate_fallback <- -0.0065

# >>> ADJUST:
# Local time zone of your study area, for local time and day of the year.
# "CET" switches to summer time (CEST) like clocks in Germany; use e.g.
# "Etc/GMT-1" for permanent winter time.
# Sunrise and time since sunrise do not depend on this setting.
local_tz <- "CET"

# Output of chapter 5
file_tracks_derived <- file.path(dir_processed, "05_tracks_derived.rds")

# ---- 9. Flight height (chapter 6) -------------------------------------------

# >>> ADJUST:
# Digital terrain model (ground elevation) of your study area.
# The example uses Hengl et al. (2020), which covers Europe only.
# With your own data: copy your terrain model (a raster file in metres,
# e.g. GeoTIFF, any coordinate system) into the folder data/raw/ and
# replace "dtm.tif" below by its file name (e.g. "my_terrain_model.tif").
# See chapter 6 for suitable terrain models.
file_dtm <- if (use_example_data) {
  file.path(dir_example, "dtm_hengl2020_hesse.tif")
} else {
  file.path(dir_raw, "dtm.tif")
}

# >>> ADJUST:
# Vertical reference (geoid) of the terrain model: "EGM2008" or "EGM96".
# All GPS heights are converted to this reference.
# Our example (Hengl et al. (2020)): EGM2008.
target_geoid <- "EGM2008"

# >>> ADJUST:
# Standard atmosphere the tags use to convert pressure into height
# (P0 in hPa, T0 in K, L in K/m). Ask the manufacturer if unsure.
# Only needed for tags that report barometric HEIGHT.
baro_standard <- c(
  P0 = 1013.25,
  T0 = 288.15,
  L  = -0.0065
)

# >>> ADJUST:
# Calibration way A (stationary test run) is OPTIONAL.
# FALSE = no test run (or you do not want to use it) -> way B.
use_test_run <- TRUE

# >>> ADJUST:
# CSV file of the test run, already annotated with ERA5 and with the same
# column names as the tracking data (see chapter 6).
# Only used if use_test_run is TRUE.
file_calibration_test <- file.path(dir_example, "calibration_testdata_ERA5.csv")

# >>> ADJUST:
# Which calibration to use: "auto" (way A where a test run exists, otherwise
# way B), "A" or "B".
calibration_method <- "auto"

# >>> ADJUST:
# Settings of calibration way B.
# calib_min_speed_ms = ground speed (m/s) above which a fix counts as flight.
# burst_max_lag_s = max. seconds between two fixes of the same burst.
# burst_skip_s = seconds skipped at the start of each burst, while the GPS
# height is still settling.
# calib_min_fixes = min. number of burst fixes in flight per tag; with fewer,
# all flight fixes of the tag are used.
calib_min_speed_ms <- 2
burst_max_lag_s    <- 10
burst_skip_s       <- 30
calib_min_fixes    <- 100

# Output of chapter 6
file_tracks_height <- file.path(dir_processed, "06_tracks_height.rds")

# ---- 10. Land cover (chapter 7) ----------------------------------------------

# >>> ADJUST:
# Reference year of CLCplus Backbone to download (available: 2018, 2021, 2023).
# Default: the newest version (2023, delivered as small tiles).
# 2018 and 2021 are only available as ONE file for the whole of Europe
# (7-9 GB), see chapter 7.
clcplus_year <- 2023

# Folder for the files downloaded from WEkEO (one folder per year).
# Example: the 15 tiles of Hesse that come with the example data.
# Own data: data/raw/clcplus_<year>, where download_clcplus() saves the tiles.
dir_clcplus <- if (use_example_data) {
  file.path(dir_example, "clcplus_2023")
} else {
  file.path(dir_raw, paste0("clcplus_", clcplus_year))
}

# Land-cover map used for the annotation: a FOLDER with tiles or ONE GeoTIFF.
# Normally nothing to change: the map is read from dir_clcplus, the folder
# into which download_clcplus() saves the tiles.
# Change it only to use another map, e.g.
# landcover_source <- file.path(dir_raw, "my_land_cover_map.tif")
# (see chapter 7, "Other maps").
landcover_source <- dir_clcplus

# >>> ADJUST:
# YOUR land-cover groups. This is the place where the CLCplus classes are
# combined into the categories of your analysis.
# LEFT: the CLCplus class (do not change these names).
# RIGHT: your group name (any name you like).
# Classes set to NA get no group.
# The example shows the groups of the red-kite study; for other species and
# questions, define your own.
landcover_groups <- c(
  sealed                      = "sealed",
  needle_leaved_trees         = "forest",
  broadleaved_deciduous_trees = "forest",
  broadleaved_evergreen_trees = "forest",
  low_growing_woody_plants    = "open_land",
  permanent_herbaceous        = "open_land",
  periodically_herbaceous     = "open_land",
  lichens_and_mosses          = "open_land",
  non_and_sparsely_vegetated  = "open_land",
  water                       = "water",
  snow_and_ice                = NA            # does not occur in the example area
)

# >>> ADJUST:
# OPTIONAL share of each land-cover group in a circle around every fix
# (radius in m). More robust than the single map cell against GPS position
# errors. NULL = skip this step.
landcover_share_radius_m <- 100

# Output of chapter 7
file_tracks_landcover <- file.path(dir_processed, "07_tracks_landcover.rds")

# ---- 11. Flight activity: hidden Markov model (chapter 8) --------------------

# >>> ADJUST:
# Minimum time (s) between the fixes used for the HMM. The HMM assumes roughly
# regular intervals, so bursts and other extra fixes are left out of the model.
# Choose a value a little below your regular interval (example: fixes every
# 5 min -> 240 s). The left-out fixes get the state of the nearest model fix.
hmm_min_time_lag_s <- 240

# >>> ADJUST:
# OPTIONAL: split the tracks into separate segments at gaps longer than this
# (in seconds, e.g. 6 * 3600 = 6 h). Useful if your tags often switch off for
# hours. NULL = no splitting (fine if long gaps are rare, as in the example).
hmm_max_gap_s <- NULL

# >>> ADJUST:
# Data streams of the HMM and their initial values. One entry per variable:
# dist = distribution ("gamma" for positive values such as speed, "norm" for
# values that can be negative such as flight height).
# Then one value per state: first resting, then flying.
# mean, sd = rough guesses of the mean and standard deviation in each state;
# choose them from the histograms in chapter 8.
# zeromass = share of exact zeros in each state (only for "gamma" variables
# that contain zeros, e.g. ground speed of resting birds).
# Variables your tags do not deliver (e.g. acc_mag) are skipped automatically.
hmm_init_values <- list(
  ground_speed = list(
    dist     = "gamma",
    mean     = c(0.5, 7),
    sd       = c(1, 4),
    zeromass = c(0.5, 0.01)
  ),
  flight_height = list(
    dist = "norm",
    mean = c(15, 80),
    sd   = c(20, 80)
  ),
  acc_mag = list(
    dist = "norm",
    mean = c(1.04, 1.1),
    sd   = c(0.1, 0.25)
  )
)

# Output of chapter 8
file_tracks_activity <- file.path(dir_processed, "08_tracks_activity.rds")

# ---- 12. Study-specific filters and export (chapter 9) -----------------------

# >>> ADJUST:
# Table with one row per animal (sex, age at tagging, year of tagging ...).
# Fill in individuals.csv for your own animals (see chapter 9).
file_individuals <- "individuals.csv"

# >>> ADJUST:
# Number of calendar years after tagging until an animal tagged as juvenile
# counts as adult (red kite: 3).
years_until_adult <- 3

# >>> ADJUST:
# Phases of the year, each given by its first day ("MM-DD", local time).
# A phase lasts until the next one starts. The last phase continues over
# New Year until the first phase starts again.
# The example shows the breeding phases of the red-kite study in Hesse
# (dates from published red-kite phenology); fixes outside the breeding season
# are "non_breeding".
# Use any names and as many phases as you need.
year_phases <- c(
  territory_occupation = "02-11",
  incubation           = "04-07",
  chick_rearing        = "05-16",
  begging_flight       = "06-26",
  post_breeding        = "08-01",
  non_breeding         = "11-10"
)

# >>> ADJUST:
# Your study-specific selection of fixes, written as an R condition inside
# quote(). Only fixes for which the condition is TRUE are kept.
# Any column can be used, e.g. sex, age_class, phase, activity,
# flight_height, landcover_group.
# Example of the red-kite study: adults only, and no females during
# incubation (they sit on the nest and hardly fly).
# NULL = keep all fixes.
study_filter <- quote(
  age_class == "adult" &
    !(sex == "female" & phase == "incubation")
)

# >>> ADJUST:
# Minimum tracking duration (days between first and last fix) of an animal in
# a calendar year. Animal-years tracked for a shorter time are removed.
# NULL = no minimum.
min_tracking_days <- 30

# >>> ADJUST:
# Folder and name of the final data set.
dir_export  <- "data/final"
export_name <- "tracks_final"

# >>> ADJUST:
# Columns to export. NULL = all columns.
export_columns <- NULL

# >>> ADJUST:
# File formats of the export:
# "rds" = table for R, "csv" = table for other programs,
# "move2" = move2 object (.rds) for the move2 package and MoveApps.
export_formats <- c(
  "rds",
  "csv",
  "move2"
)

# >>> ADJUST:
# OPTIONAL second data set without bursts: minimum time (s) between two
# fixes, as in chapter 2. NULL = do not write it.
export_min_time_lag_s <- 58

# ---- English month and weekday names in plots and tables ----------------------
# Only affects this R session; remove the line if you prefer your own language.
invisible(Sys.setlocale("LC_TIME", "C"))

# ---- create missing folders ---------------------------------------------------
# Runs every time a chapter calls source("config.R"), so you never have to
# create these folders yourself.
# (data/example/ is created by get_example_data() in chapter 1.)
for (d in c(dir_raw, dir_processed)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}
rm(d)
