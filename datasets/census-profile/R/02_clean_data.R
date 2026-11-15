# 02_clean_data.R
# Turns data-raw/ into the tidy, complete, general-purpose files in data/ that
# posts and the Census Trends page load through load.R. No story-specific
# filtering here: every census year, every measure and every area is kept.
# Run from the project root: Rscript datasets/census-profile/R/02_clean_data.R
#
# What it writes to data/:
#   - measures.csv: one row per census year, area and measure, with the counts
#     a share is worked out from (numerator, denominator) kept beside it, the
#     2021 interval where Statistics Canada publishes bounds, and the basis of
#     each figure (full count, sample or tax records).
#   - boundaries_csd.gpkg, boundaries_ct.gpkg, boundaries_da.gpkg: each census
#     year's district, census tract and dissemination area outlines, one file
#     per level with a year column (areas are redrawn between censuses, so
#     every year keeps its own).
#   - quality_flags.csv: the quality symbols and footnotes on the Statistics
#     Canada table rows used (R/data_quality.R).
#   - cpi.csv: the yearly Ontario CPI the incomes are restated with.
#
# Rolling in a new census: nothing here names a year. A year whose raw files
# are missing (not fetched yet) is skipped with a message.

library(tidyverse)
library(janitor)
library(here)
library(sf)

source(here("datasets", "census-profile", "R", "helpers.R"))

raw_dir <- here("datasets", "census-profile", "data-raw")
data_dir <- here("datasets", "census-profile", "data")
dir.create(data_dir, showWarnings = FALSE)

# ---- Data-quality flags ----------------------------------------------------
# cwr_quality_flags() reports the quality symbols (E use with caution, F too
# unreliable, x suppressed...) and quality footnotes on the rows this script
# keeps from each Statistics Canada table, records them in
# data/quality_flags.csv, and hands the rows back with every figure this site
# never uses (E, F, x, ..) blanked to NA. The log is started afresh each run.
# CensusMapper's figures carry no symbols: a figure Statistics Canada
# suppressed simply arrives as NA (blank), and stays blank here.
source(here("R", "data_quality.R"))
quality_log <- file.path(data_dir, "quality_flags.csv")
unlink(quality_log)

# ---- Confidence intervals for shares ---------------------------------------
# R/census_ci.R turns the published 95% bounds of two long-form counts into an
# interval for the share one is of the other, by Statistics Canada's own
# method, and rates and blanks unreliable shares (see "2021 intervals" below).
source(here("R", "census_ci.R"))

# ---- Lookups ---------------------------------------------------------------
# census_years.csv: one row per census. measures.csv: which CensusMapper
# variables ("vectors") make up each measure in each year, and in what role -
# a numerator (the people or homes counted), a denominator (everyone they are
# a share of), or a value used as it is (population, a median, an average).
# Several numerator rows in one year are added together (before 2011 the age
# groups come split by sex, for one).
census_years <- read_csv(here("datasets", "census-profile", "R", "census_years.csv"),
                         col_types = cols(.default = col_character(),
                                          year = col_integer(),
                                          income_year = col_integer())) |>
  clean_names()

measures_lookup <- read_csv(here("datasets", "census-profile", "R", "measures.csv"),
                            col_types = cols(.default = col_character(), year = col_integer())) |>
  clean_names() |>
  # clean_names() below turns each column name such as v_CA1996_5 into
  # v_ca1996_5, so the lookup's vectors are lower-cased to match.
  mutate(vector = str_to_lower(vector))

# Each measure's basis in each year (full count, sample or tax records) - the
# same on every row of a measure-year, so the first is taken.
measure_basis <- measures_lookup |>
  distinct(measure, year, basis) |>
  slice_head(n = 1, by = c(measure, year))

# ---- Read every year and level ---------------------------------------------
# 01_get_data.R saved one file per census year and geography level:
#   regions (Canada, Ontario) and cd (the Region) as CSV; csd (districts), ct
#   (census tracts) and da (dissemination areas) as GeoPackage, with outlines.
# read_level() reads one, keeps the identifying columns, and turns the vector
# columns into rows (vector, raw) so they can be matched to measures.csv.
read_level <- function(year, level) {
  stem <- str_c("values_", level, "_", year)
  csv <- file.path(raw_dir, str_c(stem, ".csv"))
  gpkg <- file.path(raw_dir, str_c(stem, ".gpkg"))

  raw <- if (file.exists(csv)) {
    # GeoUID is read as text so codes keep their leading zeros ("01", "35").
    read_csv(csv, col_types = cols(GeoUID = col_character(), Type = col_character(),
                                   `Region Name` = col_character(), .default = col_guess()))
  } else if (file.exists(gpkg)) {
    # The outlines are written separately (see "Boundaries" below), so only
    # the figures are kept here.
    read_sf(gpkg) |> st_drop_geometry()
  } else {
    message("Skipping ", stem, ": not fetched yet (run 01_get_data.R)")
    return(NULL)
  }

  raw <- raw |> clean_names()

  # 2011 only: CensusMapper's "NHS Non Return Rate" column, the National
  # Household Survey's non-response rate for each area. The small-area
  # GeoPackages carry it twice (nhs_non_return_rate and nhs_non_return_rate_1),
  # the same rates except that the first copy has a few blanks the second
  # fills. So every copy is read as a number and merged into one column,
  # nhs_non_return_rate: coalesce() takes the first copy that is not blank.
  non_return_cols <- str_subset(names(raw), "non_return_rate")
  if (length(non_return_cols) > 0) {
    raw <- raw |>
      mutate(across(all_of(non_return_cols), as.numeric)) |>
      mutate(nhs_non_return_rate = coalesce(!!!syms(non_return_cols))) |>
      select(-any_of(setdiff(non_return_cols, "nhs_non_return_rate")))
  }

  raw |>
    # The tract and district a small area lies in, where the level has them,
    # and the non-return rate where the year has it: any_of() takes a column
    # only if it is there.
    select(geo_uid, type, region_name, area_sq_km, any_of(c("ct_uid", "csd_uid")),
           any_of("nhs_non_return_rate"), starts_with("v_")) |>
    mutate(across(any_of(c("ct_uid", "csd_uid")), as.character),
           across(c(area_sq_km, any_of("nhs_non_return_rate"), starts_with("v_")), as.numeric),
           year = year)
}

levels_read <- c("regions", "cd", "csd", "ct", "da")

census_raw <- census_years |>
  select(year) |>
  cross_join(tibble(level = levels_read)) |>
  pmap(read_level) |>
  list_rbind() |>
  # Every vector column becomes a row: one row per area, year and vector.
  pivot_longer(starts_with("v_"), names_to = "vector", values_to = "raw") |>
  # A year's file holds only that year's vectors, so the other years' columns
  # (filled in as blanks by list_rbind()) are dropped by keeping only the
  # year-vector pairs measures.csv names.
  semi_join(measures_lookup, join_by(year, vector))

years_read <- sort(unique(census_raw$year))
message("Census years read: ", str_flatten_comma(years_read))

# ---- Matched areas, 2006 on -------------------------------------------------
# Statistics Canada redraws its small areas every census and splits a census
# tract when its population grows (Kitchener had 42 tracts in 2006 and 52 in
# 2021), so a map drawn on each census's own areas shows different areas every
# year. This section finds, for the censuses from 2006 on, one set of areas
# that every one of them adds up to, at two levels:
#   - matched_da: dissemination areas, which the Census Trends maps use
#     (all but median income) from 2026-11-12;
#   - matched_ct: census tracts, which its long-form maps used until then
#     and a post may still want for steadier shares, with the parts of the
#     Region outside the tracts (Wellesley, and Wilmot before 2016) made of
#     dissemination areas.
# Their figures are added up from the areas they hold, as new rows of
# census_raw (types "MDA" and "MCT"), so every measure below is worked out for
# them exactly as for any other area, median age included.
#
# Why 2006 on: matching 2001 as well, whose small areas were drawn very
# differently, merged Wellesley into one area and Wilmot into two; 2006 to
# 2021 keep them in 19 and 24. 1996 (enumeration areas) cannot be matched
# without the same loss, so maps of 1996 and 2001 use those censuses' own areas
# (Greg, 2026-11-11, after a version matched from 1996 drew each township as
# one big area).
#
# The matching is done by tongfen (Jens von Bergmann, CensusMapper's author).
# estimate_tongfen_correspondence() overlays every year's areas and groups
# them into the smallest areas whose outlines agree in every year, so no area
# is ever divided and every count adds up with no estimating.
#   - One district at a time: every area lies in one district, and matching
#     the whole Region at once let small disagreements between years' files
#     chain areas across district lines.
#   - `tolerance` is how far, in metres, two years' outlines may disagree and
#     still count as the same line. Boundary files differ a little from census
#     to census, so too small a tolerance chains everything into one blob; at
#     200 m the areas come out close to the number each census has.
#   - The raw, unsimplified outlines are matched, not the simplified ones
#     written at the end.
# One exception, for the tracts: a district with no tracts in some census
# (Wilmot in 2006 and 2011) is matched exactly over the censuses where it has
# tracts, and each small area of the other censuses goes to the matched area
# holding most of its land. Matched exactly, two 2006 small areas that cross a
# 2016 tract line (one has 81% of its land in one tract) would join Wilmot's
# tracts into one area. `approximate` marks those small areas.
# (Alternatives: match from 1996, at the cost of one area per township; or
# spread each census's figures onto the 2021 areas by land area, which keeps
# every area but estimates every figure.)
#
# Writes data/matched_areas.csv: which matched area each census's tracts and
# small areas belong to, at each level. The outlines are written with the
# other boundary files at the end.
source(here("R", "maps.R"))   # cwr_map_crs, the projection the maps use

matched_years <- years_read[years_read >= 2006]

read_outlines <- function(level, year) {
  read_sf(file.path(raw_dir, str_c("values_", level, "_", year, ".gpkg"))) |>
    clean_names() |>
    st_transform(cwr_map_crs) |>
    mutate(across(any_of(c("csd_uid", "ct_uid")), as.character)) |>
    select(geo_uid, csd_uid, any_of("ct_uid")) |>
    st_set_geometry("geometry") |>
    st_make_valid()
}

# Each census's tracts, and its small areas with `in_tract` saying whether the
# tract they lie in is mapped (from 2021, a small area outside the tracts
# carries a "provincial census tract" code, such as 9969935.00, that is not)
census_tracts <- map(matched_years, \(year) read_outlines("ct", year))
census_small_areas <- map2(matched_years, census_tracts, \(year, tracts) {
  read_outlines("da", year) |>
    mutate(in_tract = coalesce(ct_uid %in% pull(tracts, geo_uid), FALSE))
})
districts <- unique(pull(census_small_areas[[1]], csd_uid))

# tongfen on one district's units (a list of sf, one per census, each with a
# `unit` code); returns one row per census and unit with its matched area's id
# (tongfen names each matched area after one of its units)
match_units <- function(units, years) {
  units |>
    map2(years, \(unit_sf, year) {
      unit_sf |>
        select("unit_{year}" := unit) |>
        st_set_geometry("geometry")   # tongfen looks for this name
    }) |>
    tongfen::estimate_tongfen_correspondence(str_c("unit_", years), tolerance = 200) |>
    pivot_longer(starts_with("unit_"), names_to = "year", values_to = "unit",
                 names_prefix = "unit_", names_transform = as.integer) |>
    distinct(year, unit, area_id = TongfenID)
}

# Matched small areas
matched_da <- map(districts, \(district) {
  census_small_areas |>
    map(\(small_areas) small_areas |> filter(csd_uid == district) |> rename(unit = geo_uid)) |>
    match_units(matched_years) |>
    mutate(csd_uid = district, unit_type = "DA", approximate = FALSE)
}) |>
  list_rbind() |>
  mutate(level = "matched_da")

# Matched tracts: each census's tracts plus its small areas outside them
tract_units <- map2(census_tracts, census_small_areas, \(tracts, small_areas) {
  bind_rows(
    tracts |> transmute(unit = geo_uid, csd_uid, unit_type = "CT"),
    small_areas |> filter(!in_tract) |> transmute(unit = geo_uid, csd_uid, unit_type = "DA")
  )
})

matched_ct <- map(districts, \(district) {
  units <- map(tract_units, \(u) filter(u, csd_uid == district))
  has_tracts <- map_lgl(units, \(u) any(pull(u, unit_type) == "CT"))
  # Exactly over the censuses with tracts here (all of them, if it never has)
  exact_years <- if (any(has_tracts)) matched_years[has_tracts] else matched_years
  exact <- match_units(units[matched_years %in% exact_years], exact_years)

  # Each small area of another census goes to the matched area (as drawn in
  # the latest exactly matched census) that holds most of its land
  latest <- which(matched_years == max(exact_years))
  matched_outlines <- units[[latest]] |>
    left_join(filter(exact, year == max(exact_years)) |> select(unit, area_id), join_by(unit)) |>
    group_by(area_id) |>
    summarise(.groups = "drop")
  by_overlap <- which(!matched_years %in% exact_years) |>
    map(\(i) {
      st_intersection(select(units[[i]], unit), matched_outlines) |>
        mutate(land = as.numeric(st_area(geometry))) |>
        st_drop_geometry() |>
        slice_max(land, n = 1, by = unit, with_ties = FALSE) |>
        transmute(year = matched_years[i], unit, area_id)
    }) |>
    list_rbind()

  bind_rows(exact |> mutate(approximate = FALSE),
            by_overlap |> mutate(approximate = TRUE)) |>
    mutate(csd_uid = district)
}) |>
  list_rbind() |>
  # each unit's type (tract or small area), from its census's units
  left_join(map2(tract_units, matched_years, \(u, year) st_drop_geometry(u) |> mutate(year = year)) |>
              list_rbind() |> select(year, unit, unit_type),
            join_by(year, unit)) |>
  mutate(level = "matched_ct")

matched_areas <- bind_rows(matched_da, matched_ct) |>
  select(level, year, unit, unit_type, area_id, csd_uid, approximate) |>
  arrange(level, year, unit)

# Every unit of every census must have found a matched area
all_units <- bind_rows(
  map2(census_small_areas, matched_years, \(d, year) tibble(level = "matched_da", year = year, unit = pull(d, geo_uid))),
  map2(tract_units, matched_years, \(u, year) tibble(level = "matched_ct", year = year, unit = pull(u, unit)))
)
unmatched <- anti_join(all_units, matched_areas, join_by(level, year, unit))
if (nrow(unmatched) > 0 || anyNA(pull(matched_areas, area_id))) {
  print(unmatched)
  stop("Some areas found no matched area")
}
write_csv(matched_areas, file.path(data_dir, "matched_areas.csv"))
message("Matched areas: ",
        str_flatten_comma(map_chr(c("matched_da", "matched_ct"), \(lvl) {
          str_c(lvl, " ", n_distinct(filter(matched_areas, level == lvl) |> pull(area_id)))
        })))

# The matched areas' figures: each vector added up over the units an area
# holds in each census. sum() without na.rm, so an area with any suppressed
# part is blank, never filled in from the rest. A vector used as it is (a
# median or average income or age) cannot be added up and is left out, except
# population. An area's land is the sum of its units', and its 2011 survey
# non-return rate the highest of its units', so the 50% rule below blanks it
# if any part would be blanked.
not_additive <- measures_lookup |>
  filter(role == "value", measure != "population") |>
  distinct(year, vector)

matched_unit_rows <- census_raw |>
  filter(type %in% c("CT", "DA"), year %in% matched_years) |>
  select(-any_of(c("csd_uid", "ct_uid"))) |>
  inner_join(matched_areas |> select(level, year, unit, unit_type, area_id, csd_uid),
             join_by(year, geo_uid == unit, type == unit_type),
             relationship = "many-to-many")

matched_info <- matched_unit_rows |>
  distinct(level, year, area_id, csd_uid, geo_uid, area_sq_km, nhs_non_return_rate) |>
  summarise(area_sq_km = sum(area_sq_km),
            nhs_non_return_rate = if (all(is.na(nhs_non_return_rate))) NA_real_ else
              max(nhs_non_return_rate, na.rm = TRUE),
            .by = c(level, year, area_id, csd_uid))

matched_raw <- matched_unit_rows |>
  anti_join(not_additive, join_by(year, vector)) |>
  summarise(raw = sum(raw), .by = c(level, year, area_id, vector)) |>
  left_join(matched_info, join_by(level, year, area_id)) |>
  transmute(year, geo_uid = area_id,
            type = if_else(level == "matched_ct", "MCT", "MDA"),
            region_name = area_id, area_sq_km, csd_uid, nhs_non_return_rate, vector, raw)

census_raw <- bind_rows(census_raw, matched_raw)

# ---- Measures ---------------------------------------------------------------
# Match each raw figure to the measure it belongs to. One vector can serve two
# measures, or be both a numerator and part of a denominator (renters in 1996
# are counted in the renter numerator and in the owned + rented + band
# denominator), so the join is many-to-many on purpose.
#
# sum() without na.rm: if any part of a numerator or denominator was
# suppressed (blank), the total is blank too, rather than a quietly short one.
census_long <- census_raw |>
  inner_join(measures_lookup |> select(measure, year, role, vector),
             join_by(year, vector), relationship = "many-to-many") |>
  # Median age is estimated from its age groups below, not added up here
  filter(measure != "median_age") |>
  summarise(figure = sum(raw),
            .by = c(year, geo_uid, type, region_name, area_sq_km,
                    any_of(c("ct_uid", "csd_uid", "nhs_non_return_rate")),
                    measure, role)) |>
  pivot_wider(names_from = role, values_from = figure)

# A share is the numerator as a percentage of the denominator, rounded once
# here to one decimal, so every chart, map, hover and alt text that shows it
# shows the same number. A measure with a single "value" vector (population, a
# median income, average household size) is used as it is: coalesce() takes
# the value where there is one and the worked-out share otherwise.
census_measures <- census_long |>
  # An area with no one in the denominator (a dissemination area with no
  # households, say) has no share at all, rather than an infinite one.
  mutate(value = coalesce(value, if_else(denominator > 0,
                                         round(numerator / denominator * 100, 1),
                                         NA_real_)),
         # Average household size is people in private households per private
         # household, not a share, and is kept to two decimals: Statistics
         # Canada publishes it to one, at which the Region and Ontario have
         # been equal in every census since 2006. (Alternative: the published
         # one-decimal average, which this measure used until 2026-11-10.)
         value = if_else(measure == "avg_household_size" & denominator > 0,
                         round(numerator / denominator, 2), value),
         # CensusMapper codes Canada "C" in most years and "CA" in 2001
         type = if_else(type == "CA", "C", type))

# ---- Small counts published as zero: households spending 30% or more ---------
# In the small areas, the count of households spending 30% or more of income
# on shelter is never 5 in 2016 or 2021 (and 10 only once in 2021), though
# counts rounded to multiples of 5 should often be 5 or 10 - while 15 to 92
# areas a year show 0, areas of about 155 households where 0 is implausible
# (checked 2026-11-13). So a very small count is published as zero, and a zero
# here means "a few", not none: up to a rounded 10, since 2021 publishes
# almost no 10s either (one area, against 49 in 2016).
#
# What a zero can still tell: in an area of 100 households or more, even the
# largest count it can hide (10) leaves the share at 10% or under. So there
# the zero is kept, and a post shows it as "under 10%", never as 0% (the
# Census Trends maps: their lowest class, with a hover saying the count was
# published as zero). In a smaller area the share could be anything up to 20%
# or more, so the zero is treated as not reported. (Greg, 2026-11-13: blanking
# every zero lost 92 areas from the 2021 map; this keeps 83 of them.) The
# districts, the Region and above have no zeros. (Alternative: keep every
# zero, which would shade small areas that may have 10 to 20% as under 10%.)
census_measures <- census_measures |>
  mutate(
    small_zero = str_starts(measure, "shelter_30") &
      type %in% c("CT", "DA", "EA", "MCT", "MDA") & coalesce(numerator == 0, FALSE) &
      coalesce(denominator < 100, TRUE),
    across(c(value, numerator), \(x) if_else(small_zero, NA_real_, x))
  ) |>
  select(-small_zero)

# ---- Dwellings not occupied by usual residents -------------------------------
# The census counts every private dwelling and those occupied by usual
# residents; the rest are empty or occupied only by temporary or foreign
# residents. measures.csv lists the occupied count as the numerator, since
# CensusMapper has no vector for the rest, so it is turned into the rest here:
# all private dwellings less the occupied ones, as a share of all.
#
# CensusMapper carries the total of private dwellings only from 2011, so 2006
# comes from R/dwellings_2006.csv, typed in by hand (2026-11-12) from
# Statistics Canada's 2006 Census pages: Canada, Ontario and the Region from
# the Community Profiles (catalogue 92-591-XWE), the districts from
# "Population and dwelling counts ... census subdivisions, 2006 and 2001
# censuses - 100% data" (catalogue 97-550-XWE2006002). The districts add up
# exactly to the Region's figures, which the district check below confirms.
# 2006 has it for those ten areas only, not for tracts or small areas. The
# 1996 profiles publish only occupied dwellings, so 1996 has no figure.
# (Alternative: download the 2006 profile files, which Statistics Canada's
# website will not serve to a script.)
dwellings_2006 <- read_csv(here("datasets", "census-profile", "R", "dwellings_2006.csv"),
                           col_types = cols(year = col_integer(), geo_uid = col_character(),
                                            name = col_character(), .default = col_double())) |>
  clean_names()

# Each area's identifying columns, as CensusMapper gives them for that year
# (taken from its population row), so the rows bind with the others
dwellings_2006_rows <- census_measures |>
  filter(measure == "population") |>
  select(year, geo_uid, type, region_name, area_sq_km) |>
  inner_join(dwellings_2006, join_by(year, geo_uid)) |>
  transmute(year, geo_uid, type, region_name, area_sq_km,
            measure = "unoccupied_dwellings",
            numerator = occupied_by_usual_residents,
            denominator = total_private_dwellings,
            value = NA_real_)
stopifnot(nrow(dwellings_2006_rows) == nrow(dwellings_2006))

census_measures <- census_measures |>
  bind_rows(dwellings_2006_rows) |>
  mutate(
    numerator = if_else(measure == "unoccupied_dwellings", denominator - numerator, numerator),
    value = if_else(measure == "unoccupied_dwellings",
                    if_else(denominator > 0, round(numerator / denominator * 100, 1), NA_real_),
                    value)
  )

# Their basis, which measures.csv gives for the CensusMapper years: the
# dwelling counts are a full count
measure_basis <- measure_basis |>
  bind_rows(dwellings_2006 |> distinct(year) |>
              mutate(measure = "unoccupied_dwellings", basis = "full count"))

# ---- People aged 15 to 64 ---------------------------------------------------
# Everyone not under 15 and not 65 or over. The two measures share their
# denominator (the whole population by age), so the 15 to 64 count is that
# total less the other two counts. (Alternative: adding up the ten five-year
# groups from 15 to 64, which gives the same count from many more vectors.)
working_age <- census_measures |>
  filter(measure %in% c("age_0_14", "age_65_plus")) |>
  summarise(numerator = first(denominator) - sum(numerator),
            denominator = first(denominator),
            # the two denominators must be the same figure
            same_total = n_distinct(denominator) == 1,
            .by = c(year, geo_uid, type, region_name, area_sq_km,
                    any_of(c("ct_uid", "csd_uid", "nhs_non_return_rate")))) |>
  mutate(measure = "age_15_64",
         value = if_else(denominator > 0, round(numerator / denominator * 100, 1), NA_real_))
if (!all(working_age$same_total, na.rm = TRUE)) {
  stop("age_0_14 and age_65_plus have different denominators")
}
working_age <- working_age |> select(-same_total)

# ---- Median age, estimated from five-year age groups -------------------------
# CensusMapper carries Statistics Canada's own median age for 2011 and 2021
# only, so every year's median is estimated here, the same way for every
# year and every area, from the counts in five-year age groups (0 to 4, 5 to
# 9, ... 85 and over; split by sex before 2011, so the sexes are added up).
#
# The method is the usual one for grouped data: find the age group in which
# the person halfway up the age order falls, and assume the people in that
# group are spread evenly across its five years. So if half the population is
# 9,000 people, 8,000 are under 35, and 2,000 are 35 to 39, the median is
# 35 + (9,000 - 8,000) / 2,000 x 5 = 37.5.
#
# Checked against the published 2021 medians (2026-11-10): within 0.2 years
# for every district, and 0.18 years on average (0.7 at most) across the
# census tracts. Single years of age, published for 2016 and 2021, did no
# better (0.18 on average, 1.1 at most for tracts), because every small count
# is randomly rounded to a multiple of 5 and many single-year counts add up
# more rounding than a few five-year ones. (Alternative: Statistics Canada's
# average age, published for 2016 and 2021 only, which is 2 years from the
# median on average for tracts, and 16 at most.) The check is repeated below,
# for every year and area that has a published figure.
age_groups <- measures_lookup |>
  filter(measure == "median_age") |>
  distinct(year, vector, label) |>
  mutate(
    # each group's first year of age and its width in years: "35 to 39 years"
    # or "35-39" starts at 35 and is 5 wide. The open top group ("85+",
    # "85 years and over") never holds the median, so its width is a stand-in.
    lower = as.numeric(str_extract(label, "[0-9]+")),
    width = if_else(str_detect(label, "\\+|over"), 15, 5)
  )

median_age <- census_raw |>
  inner_join(age_groups, join_by(year, vector)) |>
  # the sexes added together, one row per area and age group
  summarise(count = sum(raw),
            .by = c(year, geo_uid, type, region_name, area_sq_km,
                    any_of(c("ct_uid", "csd_uid", "nhs_non_return_rate")), lower, width)) |>
  arrange(lower) |>
  summarise(
    # every age group the lookup lists for the year must be there, or the
    # halfway point would be found in an incomplete population
    groups = n(),
    denominator = sum(count),
    # people in the groups below each group, and the group the halfway
    # person falls in
    value = {
      below <- cumsum(count) - count
      i <- which(below + count >= denominator / 2)[1]
      round(lower[i] + (denominator / 2 - below[i]) / count[i] * width[i], 1)
    },
    .by = c(year, geo_uid, type, region_name, area_sq_km,
            any_of(c("ct_uid", "csd_uid", "nhs_non_return_rate")))
  ) |>
  # an area with a suppressed or missing age group, or no people, has no median
  left_join(age_groups |> distinct(year, lower) |> count(year, name = "groups_listed"),
            join_by(year)) |>
  mutate(value = if_else(is.na(denominator) | denominator == 0 | groups < groups_listed,
                         NA_real_, value),
         measure = "median_age",
         type = if_else(type == "CA", "C", type)) |>
  select(-groups, -groups_listed)

# The check against Statistics Canada's own medians (2011, 2021): stops if a
# district or larger is off by more than half a year, and reports the gaps
# for tracts and small areas, whose counts are rounded.
median_check <- median_age |>
  inner_join(census_measures |>
               filter(measure == "median_age_published", !is.na(value)) |>
               select(year, geo_uid, published = value),
             join_by(year, geo_uid)) |>
  mutate(gap = abs(value - published))
median_check |>
  summarise(mean_gap = round(mean(gap, na.rm = TRUE), 2),
            max_gap = max(gap, na.rm = TRUE), areas = n(), .by = c(year, type)) |>
  print()
if (any(median_check |> filter(type %in% c("C", "PR", "CD", "CSD")) |> pull(gap) > 0.5)) {
  stop("An estimated median age is more than half a year from the published one")
}

# ---- People per hectare -----------------------------------------------------
# Population density, worked out from each area's population and land area.
# CensusMapper's area is in square kilometres; one square kilometre is 100
# hectares, and people per hectare reads better for small areas.
density <- census_measures |>
  filter(measure == "population") |>
  mutate(measure = "people_per_hectare",
         numerator = value,
         denominator = area_sq_km * 100,
         value = round(numerator / denominator, 1))

# ---- Population growth since the previous census ---------------------------
# For Canada, Ontario, the Region and the districts only: their codes are the
# same in every census since 1996, so one year's population can be compared
# with the last. Tracts and dissemination areas are redrawn, so theirs cannot.
# (Where a district's boundary moved between two censuses, Statistics Canada's
# own growth figure uses the adjusted previous count; this one does not, and
# the README says so.)
growth <- census_measures |>
  filter(measure == "population", type %in% c("C", "PR", "CD", "CSD")) |>
  arrange(geo_uid, year) |>
  mutate(measure = "population_growth",
         numerator = value - lag(value),
         denominator = lag(value),
         value = round(numerator / denominator * 100, 1),
         .by = geo_uid) |>
  filter(!is.na(value))

# ---- Median household income in constant dollars ---------------------------
# Census income is for the calendar year before each census (1995 for 1996).
# Each median is restated in dollars of the latest income year in the data by
# the Ontario CPI, all-items (table 18-10-0004-01): the yearly index is the
# average of that year's twelve months, which is how Statistics Canada works
# out its own annual averages. The base year comes from the data, so rolling
# in 2026 moves the whole series to 2025 dollars without any change here.
income_years <- census_measures |>
  filter(measure == "median_household_income", !is.na(value)) |>
  distinct(year) |>
  inner_join(census_years |> select(year, income_year), join_by(year))
base_year <- max(income_years$income_year)

cpi_monthly <- read_csv(
  file.path(raw_dir, "table_18100004.csv"),
  col_select = c(REF_DATE, GEO, `Products and product groups`, VALUE, STATUS, SYMBOL),
  col_types = cols(.default = col_character(), VALUE = col_double())
) |>
  clean_names() |>
  # REF_DATE is "2026-08", so the first four characters are the year
  mutate(year = as.integer(str_sub(ref_date, 1, 4))) |>
  # Only the months of the income years used feed the figures, and of the
  # census years themselves, for the shelter costs below
  filter(year %in% c(income_years$income_year, census_years$year)) |>
  cwr_quality_flags("18-10-0004-01", notes = cwr_table_notes("table_18100004"), log = quality_log)

cpi <- cpi_monthly |>
  summarise(cpi = mean(value), months = n(), .by = year) |>
  rename(income_year = year)

# A year without all twelve months would give a misleading average, so stop.
incomplete <- cpi |> filter(months != 12)
if (nrow(incomplete) > 0) {
  stop("A CPI year is incomplete: ", str_flatten_comma(incomplete$income_year))
}

# The base year's index, which every year's median is scaled to:
# median in base-year dollars = median x (base-year CPI / that year's CPI)
cpi_base <- cpi |> filter(income_year == base_year) |> pull(cpi)

income_constant <- census_measures |>
  filter(measure == "median_household_income") |>
  left_join(census_years |> select(year, income_year), join_by(year)) |>
  left_join(cpi |> select(income_year, cpi), join_by(income_year)) |>
  # Rounded to whole dollars, as the published medians are.
  mutate(measure = "median_household_income_constant",
         value = round(value * cpi_base / cpi)) |>
  select(-income_year, -cpi)

# ---- Average shelter costs in constant dollars ------------------------------
# Unlike income, a shelter cost is the monthly cost at the time of the census
# (May of the census year), so each census's average is restated by that
# census year's CPI, in dollars of the latest census year in the data (2021).
# All-items CPI, as for income, so the figures say what the costs would buy
# in other things; how far shelter outran prices in general is the point.
# (Alternative: the CPI's own shelter or rent index, which would show only how
# costs moved against other shelter costs.)
shelter_base_year <- census_measures |>
  filter(str_starts(measure, "shelter_cost"), !is.na(value)) |>
  pull(year) |>
  max()
shelter_cpi_base <- cpi |> filter(income_year == shelter_base_year) |> pull(cpi)

shelter_constant <- census_measures |>
  filter(measure %in% c("shelter_cost_owner", "shelter_cost_renter")) |>
  # cpi's year column is named income_year; here it is matched to the census year
  left_join(cpi |> select(year = income_year, cpi), join_by(year)) |>
  # Whole dollars, as the published averages are
  mutate(measure = str_c(measure, "_constant"),
         value = round(value * shelter_cpi_base / cpi)) |>
  select(-cpi)

# Saved for the README and the page's note ("2020 prices"): the index used for
# each income year (and census year, for shelter costs), and which year is
# the income base.
cpi |>
  select(income_year, cpi) |>
  mutate(cpi = round(cpi, 2), base = income_year == base_year) |>
  write_csv(file.path(data_dir, "cpi.csv"))

# ---- Everything together ----------------------------------------------------
# The basis of each measure (from measures.csv) and the long-form
# questionnaire of each year (from census_years.csv) are joined on, so a post
# can tell a full count from a sample estimate without looking anything up.
# The derived measures take their parent's basis.
derived_basis <- tribble(
  ~measure,                             ~parent,
  "people_per_hectare",                 "population",
  "population_growth",                  "population",
  "median_household_income_constant",   "median_household_income",
  "shelter_cost_owner_constant",        "shelter_cost_owner",
  "shelter_cost_renter_constant",       "shelter_cost_renter",
  "age_15_64",                          "age_0_14"
)
basis_all <- bind_rows(
  measure_basis,
  derived_basis |>
    # one row per derived measure and year: population is the parent of two
    inner_join(measure_basis, join_by(parent == measure), relationship = "many-to-many") |>
    select(-parent)
)

# Area level, in words, from CensusMapper's type code. 1996's small areas are
# enumeration areas (EA), the forerunner of dissemination areas; they sit in
# the same "da" level so every year has one small-area layer, and area_type
# keeps the right name for hovers and notes.
level_names <- tribble(
  ~type, ~level,     ~area_type,
  "C",   "canada",   "Country",
  "PR",  "ontario",  "Province",
  "CD",  "region",   "Region",
  "CSD", "district", "District",
  "CT",  "ct",       "Census tract",
  "DA",  "da",       "Dissemination area",
  "EA",  "da",       "Enumeration area",
  "MCT", "matched_ct", "Matched census tracts",
  "MDA", "matched_da", "Matched dissemination areas"
)

# The empty tibble first makes sure the columns that only some years or levels
# have (the 2011 non-return rate, a small area's tract and district) are
# always there, blank where they do not apply.
census_all <- bind_rows(tibble(nhs_non_return_rate = numeric(), csd_uid = character(),
                               ct_uid = character()),
                        census_measures, density, growth, income_constant,
                        shelter_constant, working_age, median_age) |>
  left_join(basis_all, join_by(measure, year)) |>
  left_join(census_years |> select(year, questionnaire = long_form), join_by(year)) |>
  left_join(level_names, join_by(type)) |>
  mutate(
    # Names: the Region gets its full name; districts lose CensusMapper's
    # status suffix ("Cambridge (C)" becomes "Cambridge"); tracts and small
    # areas are named by their codes, which is what their hovers show.
    geo_name = case_when(
      level == "region" ~ "Waterloo Region",
      level == "district" ~ str_remove(region_name, " \\([A-Z]+\\)$"),
      level %in% c("ct", "da", "matched_ct", "matched_da") ~ geo_uid,
      .default = region_name
    ),
    # The questionnaire matters only for sample figures
    questionnaire = if_else(basis == "sample", questionnaire, NA_character_)
  )

# ---- 2011 National Household Survey: the 50% non-response rule --------------
# An area where half or more of the households did not return the voluntary
# 2011 survey is not used for any sample figure (the house rule for long-form
# data). Its full-count figures, from the census itself, are kept.
nhs_dropped <- census_all |>
  filter(basis == "sample", nhs_non_return_rate >= 50, !is.na(value))
message("2011 NHS areas at or above 50% non-return, sample figures blanked: ",
        n_distinct(nhs_dropped$geo_uid))

census_all <- census_all |>
  mutate(across(c(value, numerator, denominator),
                \(x) if_else(basis == "sample" & coalesce(nhs_non_return_rate >= 50, FALSE),
                             NA_real_, x)))

# ---- 2021 intervals ---------------------------------------------------------
# CensusMapper gives one estimate per area. Statistics Canada's 2021 tables
# give each long-form count a 95% interval too, at Canada, Ontario, Region and
# district level (not for tracts or dissemination areas, so the maps carry no
# interval). The share's interval comes from the two counts' intervals by
# Statistics Canada's own method (R/census_ci.R):
#   1. each count's standard error, from its published bounds
#      (cwr_var_from_bounds());
#   2. the share's standard error, from both counts' (cwr_share_se());
#   3. the interval, CV and E/F rating (cwr_add_share_ci()), which blanks a
#      share rated E or F.
# The share is worked out from the table's own counts and checked against
# CensusMapper's (they are the same estimates, so they should agree).

# Reads one saved table and keeps the rows where every dimension other than
# the ones named in `keep` is at its total, so each geography has one row per
# category of the dimension of interest and statistic.
read_bounds_table <- function(file_stem, table, keep) {
  read_csv(file.path(raw_dir, str_c(file_stem, ".csv")),
           col_types = cols(.default = col_character(), VALUE = col_double())) |>
    cwr_quality_flags(table, notes = cwr_table_notes(file_stem), log = quality_log) |>
    clean_names() |>
    # The dimension columns are named after their category ("tenure_4"); all
    # of them other than the geography, the statistic and the one of interest
    # must be at their "Total" row.
    # The census tables leave out some of the usual table-service columns
    # (unit, scale, vector), so those are named in any_of(), which skips a
    # column that is not there.
    filter(if_all(-c(ref_date, geo, dguid, geo_uid, value,
                     any_of(c("uom", "uom_id", "scalar_factor", "scalar_id", "vector",
                              "coordinate", "status", "symbol", "terminated", "decimals",
                              "hierarchy_for_geo")),
                     starts_with("statistics"), starts_with("hierarchy"),
                     starts_with("classification"), matches(keep)),
                  \(x) str_starts(x, "Total"))) |>
    mutate(
      # Canada is 11124 in these tables and "01" in CensusMapper's
      geo_uid = if_else(geo == "Canada", "01", geo_uid),
      statistic = case_when(
        str_detect(across(starts_with("statistics"))[[1]], "lower bound") ~ "lower",
        str_detect(across(starts_with("statistics"))[[1]], "upper bound") ~ "upper",
        .default = "estimate"
      )
    )
}

# Turns the counts and bounds of one category (`num_label`) and its total
# (`den_label`) into a share with its interval, one row per geography.
share_with_ci <- function(bounds, dimension, num_label, den_label) {
  wide <- bounds |>
    rename(category = matches(dimension)) |>
    filter(category %in% c(num_label, den_label)) |>
    mutate(role = if_else(category == num_label, "x", "y")) |>
    pivot_wider(id_cols = geo_uid, names_from = c(role, statistic), values_from = value)

  wide |>
    mutate(
      se_x = sqrt(cwr_var_from_bounds(x_estimate, x_lower, x_upper)),
      se_y = sqrt(cwr_var_from_bounds(y_estimate, y_lower, y_upper)),
      se_p = cwr_share_se(x_estimate, se_x, y_estimate, se_y),
      percent = round(x_estimate / y_estimate * 100, 1),
      count = x_estimate
    ) |>
    cwr_add_share_ci(count) |>
    # The table's own denominator too, for the size of the match check below
    select(geo_uid, table_percent = percent, table_denominator = y_estimate,
           percent_lower, percent_upper, cv, quality)
}

latest_year <- max(years_read)
interval_tables <- list()

# Renter share: households by tenure, 98-10-0232.
if (2021 %in% years_read && file.exists(file.path(raw_dir, "table_98100232.csv"))) {
  tenure_bounds <- read_bounds_table("table_98100232", "98-10-0232", "^tenure")
  interval_tables$renter <- tenure_bounds |>
    share_with_ci("^tenure", "Renter", "Total - Tenure") |>
    mutate(measure = "renter", year = 2021L)
  # Owner share: the same table's Owner category
  interval_tables$owner <- tenure_bounds |>
    share_with_ci("^tenure", "Owner", "Total - Tenure") |>
    mutate(measure = "owner", year = 2021L)
}
# Highest certificate, diploma or degree, people aged 15 and over: 98-10-0400
# (added 2026-11-13). The other dimensions - gender, age, labour force status -
# are kept at their totals, so the base is everyone aged 15 and over, as in
# CensusMapper's. Each category is checked against CensusMapper's share below.
if (2021 %in% years_read && file.exists(file.path(raw_dir, "table_98100400.csv"))) {
  education_bounds <- read_bounds_table("table_98100400", "98-10-0400", "^highest_certificate")
  education_categories <- c(
    no_credential_15_plus = "No certificate, diploma or degree",
    high_school_15_plus = "High (secondary) school diploma or equivalency certificate",
    trades_15_plus = "Apprenticeship or trades certificate or diploma",
    college_15_plus = "College, CEGEP or other non-university certificate or diploma",
    # The table writes this one with a curly apostrophe
    degree_15_plus = "Bachelor’s degree or higher"
  )
  interval_tables <- c(
    interval_tables,
    imap(education_categories, \(category, measure_name) education_bounds |>
      share_with_ci("^highest_certificate", category,
                    "Total - Highest certificate, diploma or degree") |>
      mutate(measure = measure_name, year = 2021L))
  )
}

# Households spending 30% or more of income on shelter: 98-10-0255 (added
# 2026-11-13), for all households, owners and renters (its tenure dimension),
# household type and residence on or off reserve at their totals.
#
# The share is of the households the ratio applies to - those spending under
# 30% plus those spending 30% or more - as Statistics Canada's own percentages
# (CensusMapper's) are. The table's total also holds a "Not applicable" group,
# households with income of zero or less, about 1% of renters, so a share of
# the total came out 0.2 to 0.7 points low. That denominator has no published
# bounds of its own, so its standard error is taken from the table's total,
# which differs from it only by those few households. (Alternative: the share
# of the total, whose interval is exact but whose share is not the published
# one.)
shelter_share_with_ci <- function(bounds) {
  bounds |>
    rename(category = matches("^shelter_cost")) |>
    mutate(role = case_when(
      category == "Spending 30% or more of income on shelter costs" ~ "x",
      category == "Spending less than 30% of income on shelter costs" ~ "under",
      category == "Total - Shelter-cost-to-income ratio" ~ "total"
    )) |>
    filter(!is.na(role)) |>
    pivot_wider(id_cols = geo_uid, names_from = c(role, statistic), values_from = value) |>
    mutate(
      y_estimate = under_estimate + x_estimate,
      se_x = sqrt(cwr_var_from_bounds(x_estimate, x_lower, x_upper)),
      # the stand-in: the table total's standard error (above)
      se_y = sqrt(cwr_var_from_bounds(total_estimate, total_lower, total_upper)),
      se_p = cwr_share_se(x_estimate, se_x, y_estimate, se_y),
      percent = round(x_estimate / y_estimate * 100, 1),
      count = x_estimate
    ) |>
    cwr_add_share_ci(count) |>
    select(geo_uid, table_percent = percent, table_denominator = y_estimate,
           percent_lower, percent_upper, cv, quality)
}

if (2021 %in% years_read && file.exists(file.path(raw_dir, "table_98100255.csv"))) {
  shelter_bounds <- read_bounds_table("table_98100255", "98-10-0255", "^shelter_cost|^tenure")
  shelter_tenures <- c(
    shelter_30_all = "Total - Tenure including presence of mortgage payments and subsidized housing",
    shelter_30_owner = "Owner",
    shelter_30_renter = "Renter"
  )
  interval_tables <- c(
    interval_tables,
    imap(shelter_tenures, \(tenure_label, measure_name) shelter_bounds |>
      filter(if_any(starts_with("tenure"), \(x) x == tenure_label)) |>
      shelter_share_with_ci() |>
      mutate(measure = measure_name, year = 2021L))
  )
}

# Main mode of commuting, commuters with a usual place of work or no fixed
# workplace address: 98-10-0464 (added 2026-11-13), gender, industry and
# occupation at their totals. (98-10-0462 leaves out commuters with no fixed
# workplace address, so its shares do not match CensusMapper's.)
if (2021 %in% years_read && file.exists(file.path(raw_dir, "table_98100464.csv"))) {
  commuting_bounds <- read_bounds_table("table_98100464", "98-10-0464", "^main_mode")
  commuting_categories <- c(commute_transit = "Public transit",
                            commute_car = "Car, truck or van")
  interval_tables <- c(
    interval_tables,
    imap(commuting_categories, \(category, measure_name) commuting_bounds |>
      share_with_ci("^main_mode", category, "Total - Main mode of commuting") |>
      mutate(measure = measure_name, year = 2021L))
  )
}

intervals <- list_rbind(interval_tables)

if (nrow(intervals) > 0) {
  census_all <- census_all |>
    left_join(intervals, join_by(year, measure, geo_uid))

  # The table's share and CensusMapper's are the same estimate: stop if any
  # differ by more than rounding, which would mean the categories do not match.
  # Each table rounds its counts to a multiple of 5 on its own, so in a small
  # district two tables' shares can differ by up to about 10 people's worth
  # (0.25 points among North Dumfries's 4,000 commuters); the allowance is
  # that, or 0.15 points, whichever is larger. A real category mismatch is
  # larger: 98-10-0462 was 0.3 to 2 points off, in big places as well. A
  # share CensusMapper gives as a published percentage has no denominator of
  # its own, so the table's is used.
  mismatch <- census_all |>
    filter(abs(table_percent - value) >
             pmax(0.15, 100 * 10 / coalesce(denominator, table_denominator)))
  if (nrow(mismatch) > 0) {
    print(mismatch |> select(year, geo_name, measure, value, table_percent))
    stop("Interval table and CensusMapper disagree on the shares above")
  }

  # A share rated E or F is never used: blank it and its counts.
  census_all <- census_all |>
    mutate(across(c(value, numerator, denominator),
                  \(x) if_else(is.na(quality), x, NA_real_))) |>
    select(-table_percent, -table_denominator)
} else {
  census_all <- census_all |>
    mutate(percent_lower = NA_real_, percent_upper = NA_real_, cv = NA_real_,
           quality = NA_character_)
}

# ---- Checks -----------------------------------------------------------------
# 1. The Region's population matches the published census totals.
published_population <- tribble(
  ~year, ~population,
  1996L, 405435,
  2001L, 438515,
  2006L, 478121,
  2011L, 507096,
  2016L, 535154,
  2021L, 587165
)
population_check <- census_all |>
  filter(level == "region", measure == "population") |>
  inner_join(published_population, join_by(year)) |>
  filter(value != population)
if (nrow(population_check) > 0) {
  print(population_check |> select(year, value, population))
  stop("The Region's population does not match the published census total")
}

# 2. The seven districts add up to the Region, for every count. Counts from a
# sample are rounded area by area, so they can differ by a few; full counts
# must agree exactly. A sample count more than 0.5% off is a wrong vector.
district_check <- census_all |>
  filter(level %in% c("region", "district"),
         !measure %in% c("people_per_hectare", "population_growth", "avg_household_size",
                         "average_age") &
           !str_starts(measure, "median") &
           # averages, and shares published as percentages (owners and renters
           # spending 30% or more, 2011 on), do not add up either
           !str_starts(measure, "shelter_cost"),
         !(str_starts(measure, "shelter_30") & is.na(numerator))) |>
  mutate(figure = coalesce(numerator, value)) |>
  summarise(region = sum(figure[level == "region"]),
            districts = sum(figure[level == "district"]),
            basis = first(basis),
            .by = c(year, measure)) |>
  mutate(gap = abs(districts - region) / region) |>
  filter((basis == "full count" & gap > 0.0005) | gap > 0.005)
if (nrow(district_check) > 0) {
  print(district_check)
  stop("The districts do not add up to the Region for the measures above")
}

# 3. No share over 100%: a numerator larger than its denominator means the
# two vectors do not belong together. Tiny areas can tip over by rounding
# (each sample count is rounded to a multiple of 5), so those are reported,
# not stopped on.
over_100 <- census_all |>
  filter(!is.na(denominator), measure != "people_per_hectare",
         measure != "population_growth", value > 100)
if (nrow(over_100) > 0) {
  message("Shares over 100% (small areas, rounding):")
  print(over_100 |> count(year, level, measure))
  if (any(over_100$level %in% c("canada", "ontario", "region", "district"))) {
    stop("A share over 100% at district level or above")
  }
}

# Cap the small-area ones at 100%. Statistics Canada rounds each count up or
# down to a multiple of 5 at random, area by area, to protect privacy, so in a
# tract or small area of a few dozen households the part can come out a little
# bigger than the whole (15 renters of "10" households). The true share is at
# most 100%, so 100% is the closest figure we can give; the counts themselves
# are left as published. (Alternative: blank them, losing a real near-100%
# area from the map.) Only shares worked out from a numerator and denominator
# are capped; density and growth are not shares. The README's Reliability
# table discloses it.
census_all <- census_all |>
  mutate(value = if_else(!is.na(denominator) &
                           !measure %in% c("people_per_hectare", "population_growth") &
                           level %in% c("ct", "da", "matched_ct", "matched_da") & value > 100,
                         100, value))
message("Small-area shares capped at 100%: ", nrow(over_100))

# ---- Write measures.csv and measures_matched.csv ----------------------------
# The matched areas' figures go in a file of their own: together the two would
# come close to the 25 MB a file may be in git. load.R reads both into one
# table.
measures_out <- census_all |>
  select(year, level, area_type, geo_uid, geo_name, csd_uid, ct_uid, measure,
         value, numerator, denominator, percent_lower, percent_upper, cv, quality,
         basis, questionnaire, nhs_non_return_rate) |>
  mutate(across(c(percent_lower, percent_upper), \(x) round(x, 1)),
         cv = round(cv, 3)) |>
  arrange(measure, year, factor(level, levels = unique(level_names$level)), geo_uid)

measures_out |>
  filter(!str_starts(level, "matched")) |>
  write_csv(file.path(data_dir, "measures.csv"), na = "")
measures_out |>
  filter(str_starts(level, "matched")) |>
  write_csv(file.path(data_dir, "measures_matched.csv"), na = "")

message("measures.csv and measures_matched.csv: ", nrow(census_all), " rows, ",
        n_distinct(census_all$measure), " measures, years ", str_flatten_comma(years_read))

# ---- Boundaries -------------------------------------------------------------
# One GeoPackage per level (districts, tracts, small areas), holding every
# year's outlines with a year column, so a map draws each year on its own
# boundaries as CensusMapper does.
#   - st_transform() reprojects to cwr_map_crs (R/maps.R), the projection the
#     site's maps are drawn in.
#   - rmapshaper::ms_simplify() thins the outlines to keep the page light.
#     Unlike sf's own st_simplify(), it simplifies shared edges once, so
#     neighbouring areas still meet without slivers or gaps. keep = 0.25 keeps
#     a quarter of the points, plenty for a street-map overlay;
#     keep_shapes = TRUE stops a tiny area from vanishing altogether.
source(here("R", "maps.R"))

boundary_level <- function(level) {
  census_years |>
    filter(year %in% years_read) |>
    pull(year) |>
    map(\(year) {
      path <- file.path(raw_dir, str_c("values_", level, "_", year, ".gpkg"))
      if (!file.exists(path)) return(NULL)
      read_sf(path) |>
        clean_names() |>
        select(geo_uid, type, any_of(c("csd_uid", "ct_uid"))) |>
        mutate(year = year, across(any_of(c("csd_uid", "ct_uid")), as.character))
    }) |>
    compact() |>
    bind_rows() |>
    st_transform(cwr_map_crs) |>
    rmapshaper::ms_simplify(keep = 0.25, keep_shapes = TRUE) |>
    left_join(level_names |> select(type, area_type), join_by(type)) |>
    select(-type)
}

walk(c("csd", "ct", "da"), \(level) {
  path <- file.path(data_dir, str_c("boundaries_", level, ".gpkg"))
  boundary_level(level) |> write_sf(path, delete_dsn = TRUE)
  message(basename(path), ": ", round(file.size(path) / 1e6, 1), " MB")
})

# The matched areas' outlines (see "Matched areas, 2006 on"): each one the
# union of the latest census's raw units it holds, thinned once the joining is
# done (thinning first leaves hairline seams where joined edges no longer meet).
# Each also gets its district, what kind of area it is, and for the map hovers
# the latest census's codes of the tracts or small areas it holds, which a
# reader can look up today.
latest_matched <- max(matched_years)
latest_units <- bind_rows(
  last(census_small_areas) |> transmute(level = "matched_da", unit = geo_uid, unit_type = "DA"),
  last(tract_units) |> transmute(level = "matched_ct", unit, unit_type)
)
matched_outlines <- latest_units |>
  left_join(matched_areas |> filter(year == latest_matched) |> select(level, unit, area_id, csd_uid),
            join_by(level, unit)) |>
  group_by(level, area_id) |>
  summarise(
    csd_uid = first(csd_uid),
    area_type = case_when(
      all(unit_type == "CT") & n() == 1 ~ "Census tract",
      all(unit_type == "CT") ~ "Census tracts",
      n() == 1 ~ "Dissemination area",
      .default = "Dissemination areas"
    ),
    codes = str_flatten_comma(sort(unit)),
    .groups = "drop"
  ) |>
  rmapshaper::ms_simplify(keep = 0.25, keep_shapes = TRUE)

path <- file.path(data_dir, "boundaries_matched.gpkg")
write_sf(matched_outlines, path, delete_dsn = TRUE)
message(basename(path), ": ", round(file.size(path) / 1e6, 1), " MB")
