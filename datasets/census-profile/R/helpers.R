# helpers.R
# Functions shared by this dataset's pipeline and by the posts and pages that
# use it. Sourced by 02_clean_data.R and by load.R, so users get them for free.
# The functions that use the loaded objects (census_measures and the
# outlines) only run after load.R has read them.

library(tidyverse)
library(sf)

# ---- Which areas a map is drawn with -----------------------------------------
# Every measure is mapped by the smallest area with published figures (Greg,
# 2026-11-12): the dissemination area (in 1996 the enumeration area), which
# covers the whole Region, long-form figures included. A small area's
# long-form share rests on a small sample (a dissemination area holds 400 to
# 700 people, and one household in four or five got the long form), so it is
# rougher than a tract's; Statistics Canada suppresses the ones it judges too
# small or too poorly answered, and those are drawn as not reported.
#
# Census tracts are the fallback, for a census whose small areas carry no
# figure for the measure (1996 median income). Tracts only cover the census
# metropolitan area, so the rural districts outside it (Wellesley always,
# Wilmot in some years) are then drawn whole, with their district figure:
# each district at the smallest area that has figures for it.
#
# (Until 2026-11-12, long-form figures were mapped by census tract, whose
# larger samples give steadier shares, with the untracted districts filled in
# by small area. That is still `cp_map_layer()`'s "ct" level, and the matched
# tracts stay in the dataset.)
#
# Every census is mapped on its own areas (Greg, 2026-11-12), so a map is
# always at the smallest area that census published, and the shapes change
# from one census to the next. From 2026-11-11 to 11-12 the maps from 2006 on
# used the matched areas instead (02_clean_data.R): the same areas in every
# census, added up from each census's own. Where a growing area had been split
# many times, a matched area held a dozen small areas, and one suppressed
# among them (51 people in south Kitchener in 2021) blanked all of them (32,000
# people). The matched figures stay in the dataset; setting cp_use_matched to
# TRUE brings them back on every map. "matched_da" are small areas,
# "matched_ct" tracts; a median income cannot be added up, so it has none.
# Returns "da" or "ct" (the census's own areas), "matched_da" or "matched_ct".
cp_use_matched <- FALSE

cp_map_level <- function(measure_name, census_year) {
  # The level one census would use on its own areas
  own_level <- function(one_year) {
    region_rows <- census_measures |>
      filter(measure == measure_name, year == one_year, level == "region") |>
      nrow()
    if (region_rows == 0) {
      stop("No ", measure_name, " figure for ", one_year)
    }

    # A year may have no dissemination areas in the data (a download that
    # failed, say), and in some years a measure is missing at that level (1996
    # income). The map falls back on tracts then, so a year never turns up
    # blank.
    da_values <- census_measures |>
      filter(measure == measure_name, year == one_year, level == "da", !is.na(value)) |>
      nrow()

    if (da_values > 0) "da" else "ct"
  }

  # The censuses with matched figures for this measure
  matched_years <- census_measures |>
    filter(measure == measure_name, str_starts(level, "matched"), !is.na(value)) |>
    distinct(year) |>
    pull(year)

  if (!cp_use_matched || !census_year %in% matched_years) return(own_level(census_year))
  str_c("matched_", own_level(census_year))
}

# TRUE when a map of this measure and census is drawn on the matched areas,
# for a map's caption and alt text
cp_map_matched <- function(measure_name, census_year) {
  str_starts(cp_map_level(measure_name, census_year), "matched")
}

# One census year's map layer for one measure: outlines joined to figures, one
# row per area, with `area_type` saying what each area is ("Census tract",
# "Dissemination area", "Enumeration area", "District"), for the hover text.
cp_map_layer <- function(measure_name, census_year) {
  level_used <- cp_map_level(measure_name, census_year)

  # Matched areas: their outlines and their figures, worked out in
  # 02_clean_data.R. geo_uid is the latest census's codes of the tracts or
  # small areas each holds, for the hover.
  if (str_starts(level_used, "matched")) {
    return(
      census_boundaries_matched |>
        filter(level == level_used) |>
        left_join(
          census_measures |>
            filter(measure == measure_name, year == census_year, level == level_used) |>
            select(area_id = geo_uid, value, numerator, denominator),
          join_by(area_id)
        ) |>
        mutate(year = census_year) |>
        select(year, geo_uid = codes, area_type, csd_uid, value, numerator, denominator)
    )
  }

  # The figures at one level only, so a code shared by two kinds of area could
  # never pick up the wrong one's figure.
  figures_at <- function(level_name) {
    census_measures |>
      filter(measure == measure_name, year == census_year, level == level_name) |>
      select(geo_uid, value, numerator, denominator)
  }

  das <- census_boundaries_da |> filter(year == census_year)

  if (level_used == "da") {
    return(
      das |>
        left_join(figures_at("da"), join_by(geo_uid)) |>
        select(year, geo_uid, area_type, csd_uid, value, numerator, denominator)
    )
  }

  tracts <- census_boundaries_ct |>
    filter(year == census_year) |>
    left_join(figures_at("ct"), join_by(geo_uid))

  # The part of the Region no tract covers. Where the year has dissemination
  # areas, the ones in none of the mapped tracts fill it. Where it has none, the
  # districts with no tract at all (Wilmot and Wellesley until they were
  # tracted) are drawn whole, with their district figure: coarser, but every
  # district is on the map. (Alternative: leave them blank and say so in a
  # note.)
  # The same fallback covers a year whose dissemination areas carry no figure
  # for this measure (1996 income).
  # An area outside the tracts has a blank ct_uid up to 2016; from 2021 it
  # carries a "provincial census tract" code (9969935.00, say), a tract
  # Statistics Canada draws outside the metropolitan areas, which is not among
  # the tracts mapped here. Either way, its tract is not on the map.
  untracted_das <- das |>
    filter(is.na(ct_uid) | !ct_uid %in% pull(tracts, geo_uid)) |>
    left_join(figures_at("da"), join_by(geo_uid))

  fill_in <- if (any(!is.na(pull(untracted_das, value)))) {
    untracted_das
  } else {
    census_boundaries_csd |>
      filter(year == census_year, !geo_uid %in% pull(tracts, csd_uid)) |>
      mutate(csd_uid = geo_uid) |>
      left_join(figures_at("district"), join_by(geo_uid))
  }

  bind_rows(tracts, fill_in) |>
    select(year, geo_uid, area_type, csd_uid, value, numerator, denominator)
}
