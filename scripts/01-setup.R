# Script version of the chapter '01-setup.qmd'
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
# 1 Setup ====
###############################################################################

# R, RStudio and the project -------------------------------------------------

# R packages -----------------------------------------------------------------

## Recommended: install the tested versions with renv ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# install.packages("renv")   # only if renv is not installed yet
# renv::restore()

## Alternative: install the current versions yourself ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# packages <- c(
#   "dplyr",
#   "tidyr",
#   "data.table",
#   "sf",
#   "terra",
#   "move2",
#   "ggplot2",
#   "ecmwfr",
#   "ncdf4",
#   "suncalc",
#   "future",
#   "future.apply",
#   "hdar",
#   "httr2",
#   "momentuHMM",
#   "jsonlite",
#   "keyring",
#   "rmarkdown"
# )
#
# # Install only the packages that are not installed yet.
# missing <- setdiff(packages, rownames(installed.packages()))
# if (length(missing) > 0) {
#   install.packages(missing)
# } else {
#   message("All packages are already installed.")
# }

# Accounts and keys for the data services ------------------------------------

## Movebank (tracking data, chapter 2) ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# # >>> ADJUST:
# # Your Movebank user name.
# move2::movebank_store_credentials("your_movebank_username")
# # You will be asked for the password in a pop-up window.

## Copernicus Climate Data Store (ERA5 weather data, chapter 4) ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# ecmwfr::wf_set_key()
# # Paste the token when asked; it is stored in the password store (keyring).

## WEkEO (CLCplus land cover, chapter 7) ----

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# usethis::edit_r_environ(scope = "project")   # needs the package 'usethis'

## OpenTopography (terrain model, optional, chapter 6) ----

# The settings file config.R -------------------------------------------------

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# source("config.R")              # settings
# source("R/utils.R")             # helper functions ...
# load_tutorial_functions()       # ... and all other functions in R/

# Getting the example data ---------------------------------------------------

source("config.R")
source("R/utils.R")
load_tutorial_functions()

get_example_data(record   = example_data_record,  # set in config.R
                 dest_dir = dir_example,          # "data/example"
                 files    = example_data_files)   # set in config.R

check_input_files(file.path(dir_example, example_data_files))
