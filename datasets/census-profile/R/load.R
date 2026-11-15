# load.R
# ---------------------------------------------------------------------------
# Loads the cleaned "Census profile, 1996 to 2021" dataset into named objects
# for a post or page. One line in the setup chunk gives every user the same
# tables with the same names:
#
#   source(here::here("datasets", "census-profile", "R", "load.R"))
#
# Requires the files in datasets/census-profile/data/, all committed. Rebuild
# them with 01_get_data.R then 02_clean_data.R only to refresh the data or
# roll in a new census (see datasets/census-profile/README.md).
# ---------------------------------------------------------------------------

library(here)
library(tidyverse)
library(sf)

census_profile_dir <- here("datasets", "census-profile", "data")

# Helper so each read below stays one line. `col_types` lets a file say how
# its columns are read; NULL lets readr guess.
read_census_profile <- function(file, col_types = NULL) {
  path <- file.path(census_profile_dir, file)
  if (!file.exists(path)) {
    stop("Missing ", path, ". Run datasets/census-profile/R/01_get_data.R then 02_clean_data.R.")
  }
  if (str_detect(path, "\\.gpkg$")) {
    read_sf(path)
  } else {
    read_csv(path, show_col_types = FALSE, col_types = col_types)
  }
}

# Area codes are read as text so they keep their leading zeros ("01" is
# Canada) and their decimals ("5410001.00" is a tract, not the number 5410001).
code_columns <- cols(geo_uid = col_character(), csd_uid = col_character(),
                     geo_name = col_character(),   # a code, for small areas
                     ct_uid = col_character(),
                     # The 2021 intervals, CV and rating: blank in nearly every
                     # row, so readr, guessing from the first rows, would read
                     # them as TRUE/FALSE and lose the few figures there are
                     percent_lower = col_double(), percent_upper = col_double(),
                     cv = col_double(), quality = col_character(),
                     .default = col_guess())

# ---- Figures ----------------------------------------------------------------
# One row per census year x area x measure: Canada, Ontario, the Region, its
# seven districts, every census tract and every dissemination area (1996:
# enumeration area). `value` is the figure to show (a share in percent, a
# count, a median); `numerator` and `denominator` are the counts a share is
# worked out from; `basis` says whether it is a full count, a sample estimate
# or from tax records. The README's data dictionary lists every column.
# measures_matched.csv adds the same figures for the matched areas of 2006 on
# (levels "matched_ct" and "matched_da": the same areas in every census, see
# 02_clean_data.R), kept in a file of its own for size.
census_measures <- bind_rows(
  read_census_profile("measures.csv", col_types = code_columns),
  read_census_profile("measures_matched.csv", col_types = code_columns)
)

# The yearly Ontario CPI the incomes were restated with, and which year is the
# base ("2020 prices" in a note comes from here).
census_cpi <- read_census_profile("cpi.csv")

# One row per census: its CensusMapper code, the long-form questionnaire, the
# income year. The roll-in switch for a new census.
census_years <- read_csv(here("datasets", "census-profile", "R", "census_years.csv"),
                         show_col_types = FALSE)

# ---- Outlines ---------------------------------------------------------------
# Each census year's outlines, one file per level with a `year` column: areas
# are redrawn between censuses, so a map of a year uses that year's own.
# Projected to cwr_map_crs (R/maps.R) and simplified for the web.
census_boundaries_csd <- read_census_profile("boundaries_csd.gpkg")   # districts
census_boundaries_ct  <- read_census_profile("boundaries_ct.gpkg")    # census tracts
census_boundaries_da  <- read_census_profile("boundaries_da.gpkg")    # dissemination areas
# The matched areas of 2006 on, one outline each, with a `level` column
# ("matched_ct", "matched_da") and `codes`, the latest census's tracts or small
# areas each holds. matched_areas.csv (not loaded) says which of every
# census's areas each one holds.
census_boundaries_matched <- read_census_profile("boundaries_matched.gpkg")

# ---- Data-quality flags -------------------------------------------------------
# Not loaded here: data/quality_flags.csv is what 02_clean_data.R found on the
# Statistics Canada table rows it used. It is for the README's Reliability
# table, not for charts.

# ---- Shared helpers (cp_map_layer() and friends) -----------------------------
source(here("datasets", "census-profile", "R", "helpers.R"))
