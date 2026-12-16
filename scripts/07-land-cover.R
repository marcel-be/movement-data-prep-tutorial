# Script version of the chapter '07-land-cover.qmd'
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
# 7 Land cover ====
###############################################################################

# The land-cover map: CLCplus Backbone ---------------------------------------

library(dplyr, warn.conflicts = FALSE)
library(tidyr)
library(ggplot2)

source("config.R")          # settings
source("R/utils.R")         # helper functions ...
load_tutorial_functions()   # ... and all other functions in R/

tracks <- readRDS(file_tracks_height)   # result of chapter 6

clcplus_classes

# Step 1: Downloading CLCplus Backbone (only for your own data) --------------

# NOT RUN in the tutorial (example only, or needs a login or a long download).
# To run it, remove the '# ' at the start of the following lines.
# client <- wekeo_client()   # logs in with WEKEO_USER / WEKEO_PASSWORD from .Renviron
#
# # Once per account: read and accept the licences of the WEkEO data sets.
# client$show_terms()
# client$terms_and_conditions(term_id = "all")
#
# bb <- read_bbox(file_bbox)   # bounding box from chapter 3
# file_status <- download_clcplus(client, bb,
#                                 dir  = dir_clcplus,    # set in config.R (own data: "data/raw/clcplus_2023")
#                                 year = clcplus_year)   # set in config.R (example: 2023)
# file_status

# Step 2: Opening the map ----------------------------------------------------

lc <- read_land_cover(landcover_source)   # set in config.R (example: folder "data/example/clcplus_2023")
lc

# study area only if the data were clipped to it in chapter 3
area <- if (clip_to_study_area) read_study_area(file_study_area) else NULL   # set in config.R (example: Hesse + 2 km buffer)
set.seed(1)
smp <- slice_sample(tracks, n = 5000)
smp_xy <- terra::project(cbind(smp$location_long, smp$location_lat),
                         from = "EPSG:4326", to = terra::crs(lc))
cls <- clcplus_classes[clcplus_classes$code <= 11, ]
ct <- terra::coltab(lc)
if (length(ct) > 0 && !is.null(ct[[1]])) {          # colours stored in the map file
  ct <- ct[[1]]
  cols <- rgb(ct[match(cls$code, ct[, 1]), 2:4], maxColorValue = 255)
} else {
  cols <- hcl.colors(nrow(cls), "Set 3")
}
terra::plot(lc, maxcell = 2e6, legend = FALSE, mar = c(2, 2, 1, 12))
abline(v = seq(terra::xmin(lc), terra::xmax(lc), by = 1e5),   # tile borders
       h = seq(terra::ymin(lc), terra::ymax(lc), by = 1e5), lty = 2, col = "grey40")
if (!is.null(area)) {
  terra::lines(terra::vect(sf::st_transform(area, terra::crs(lc))), col = "black", lwd = 2.5)
}
points(smp_xy, pch = 16, cex = 0.3, col = "navy")
usr <- par("usr")                                   # plot area: x1, x2, y1, y2
legend(x = usr[2] + 0.03 * (usr[2] - usr[1]), y = usr[4],   # just right of the map
       xpd = NA, bty = "n", cex = 0.8, fill = cols, legend = cls$class)

# Step 3: Your own land-cover groups -----------------------------------------

# Step 4: Annotating the fixes -----------------------------------------------

tracks <- add_land_cover(tracks, lc,
                         groups = landcover_groups)   # set in config.R (see step 3)

tracks |>
  count(landcover_group, landcover_class) |>
  arrange(landcover_group, desc(n))

# Step 5: Land cover around the fix (optional) -------------------------------

if (!is.null(landcover_share_radius_m)) {
  tracks <- add_land_cover_share(tracks, lc,
                                 groups   = landcover_groups,           # set in config.R (see step 3)
                                 radius_m = landcover_share_radius_m)   # set in config.R (example: 100 m)
}

if (!is.null(landcover_share_radius_m)) {
  col <- paste0("lc_share_forest_", landcover_share_radius_m, "m")
  ggplot(filter(tracks, landcover_group %in% c("forest", "open_land")),
         aes(.data[[col]], fill = landcover_group)) +
    geom_histogram(binwidth = 0.05, boundary = 0, position = "identity", alpha = 0.6) +
    scale_fill_manual(values = c(forest = "darkgreen", open_land = "goldenrod")) +
    labs(x = paste0("share of forest within ", landcover_share_radius_m, " m"),
         y = "number of fixes", fill = "class of the fix") +
    theme_bw()
}

# Step 6: Checking the result ------------------------------------------------

tracks |>
  count(individual_local_identifier, landcover_group) |>
  mutate(percent = round(100 * n / sum(n), 1), .by = individual_local_identifier) |>
  select(-n) |>
  pivot_wider(names_from = landcover_group, values_from = percent,
              values_fill = 0, names_sort = TRUE)

if (!is.null(area)) {
  available <- land_cover_available(lc, area, groups = landcover_groups)
} else {
  available <- tibble(landcover_group = character(), area_km2 = numeric(), percent = numeric())
  message("No study area (clip_to_study_area = FALSE): 'available' is not calculated.")
}
available

comparison <- bind_rows(
  available |>
    transmute(landcover_group, percent, what = "available (study area)"),
  tracks |>
    filter(!is.na(landcover_group)) |>
    count(landcover_group) |>
    transmute(landcover_group, percent = 100 * n / sum(n), what = "used (fixes)")
)
ggplot(comparison, aes(landcover_group, percent, fill = what)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("grey70", "steelblue")) +
  labs(x = NULL, y = "share (%)", fill = NULL) +
  theme_bw()

## Limitations of land cover at single fixes ----

# Result ---------------------------------------------------------------------

saveRDS(tracks, file_tracks_landcover)
message("Saved ", format(nrow(tracks), big.mark = ","), " fixes to ", file_tracks_landcover)
