# 01_get_data.R
# Fetches every raw input for the "Census profile, 1996 to 2021" dataset into data-raw/.
# data-raw/ is gitignored; this script is how anyone recreates it.
# Run from the project root: Rscript datasets/census-profile/R/01_get_data.R
#
# What it fetches, for every census year listed in R/census_years.csv:
#   1. The census figures in R/measures.csv, from CensusMapper (the cancensus
#      package), for Canada, Ontario, the Region, its seven districts, and
#      every census tract (CT) and dissemination area (DA) in the Region - the
#      small areas with their boundaries, ready for the maps.
#   2. The Ontario Consumer Price Index, to restate incomes in constant dollars.
#   3. Statistics Canada's 2021 98-10 tables (cansim package), cut to the
#      Region's rows: the long-form estimates with their published lower and
#      upper bounds, which 02_clean_data.R turns into 95% intervals, and each
#      table's footnotes. A table whose download will not read as Parquet is
#      read again as SQLite (see section 3).
#
# Rolling in a new census (2026): add its row to census_years.csv and its
# vectors to measures.csv (R/find_vectors.R helps), then re-run this script.
# Nothing below names a year.

library(tidyverse)
library(here)
library(cancensus)
library(cansim)
library(sf)

raw_dir <- here("datasets", "census-profile", "data-raw")
dir.create(raw_dir, showWarnings = FALSE)

# CensusMapper needs a free API key, read from ~/.Renviron (never typed here).
# Its downloads are cached between runs, so a re-run is quick and polite.
if (Sys.getenv("CM_API_KEY") == "") stop("Set CM_API_KEY in ~/.Renviron first.")

# The two lookup tables that drive everything. census_years.csv has one row per
# census (its CensusMapper dataset code, such as "CA21"); measures.csv says
# which CensusMapper variables ("vectors") make up each measure in each year.
census_years <- read_csv(here("datasets", "census-profile", "R", "census_years.csv"),
                         show_col_types = FALSE) |>
  janitor::clean_names()
measures <- read_csv(here("datasets", "census-profile", "R", "measures.csv"),
                     show_col_types = FALSE) |>
  janitor::clean_names()

# ---- 1. Census figures, by year and geography level -----------------------
# CensusMapper serves each census as a "dataset" (CA1996 ... CA21). One request
# per year and level asks for that year's vectors only.
#
# The levels:
#   - "Regions": Canada (C 01) and Ontario (PR 35) themselves, as comparators.
#   - "CD": the Region itself (census division 3530).
#   - "CSD": its seven districts (census subdivisions).
#   - "CT" and "DA": the small areas for the maps, with their boundaries
#     (geo_format = "sf" returns each area's outline with its figures, in the
#     boundaries of that census year - areas are redrawn between censuses).
#
# Census tracts cover only the census metropolitan area, so some of the Region
# has no tracts in some years (Wellesley township, for one). 02_clean_data.R
# fills those parts from the DAs, using each DA's CT_UID column: a DA with no
# tract number lies outside the tracts.
#
# labels = "short" names each column by its vector code (v_CA21_1 ...) rather
# than its long description, so 02_clean_data.R can match them to measures.csv.
#
# 2011 note: CensusMapper also returns an "NHS Non Return Rate" column for 2011,
# the National Household Survey's non-response rate for each area. It comes in
# with the figures below and 02_clean_data.R uses it for the 50% rule. No other
# year carries one (see the 2016 and 2021 response-rate note at the end).
pwalk(census_years, \(year, dataset, ...) {

  # This year's vectors, each listed once.
  year_vectors <- measures |>
    filter(year == .env$year) |>
    distinct(vector) |>
    pull(vector)

  # Canada, Ontario and the Region: plain tables.
  get_census(dataset, regions = list(C = "01", PR = "35"), level = "Regions",
             vectors = year_vectors, labels = "short", quiet = TRUE) |>
    write_csv(file.path(raw_dir, str_c("values_regions_", year, ".csv")))

  get_census(dataset, regions = list(CD = "3530"), level = "CD",
             vectors = year_vectors, labels = "short", quiet = TRUE) |>
    write_csv(file.path(raw_dir, str_c("values_cd_", year, ".csv")))

  # Districts, tracts and dissemination areas: with their boundaries, saved as
  # GeoPackage files (one file holds both the shapes and the figures).
  walk(c("CSD", "CT", "DA"), \(level) {
    get_census(dataset, regions = list(CD = "3530"), level = level,
               vectors = year_vectors, labels = "short",
               geo_format = "sf", quiet = TRUE) |>
      write_sf(file.path(raw_dir, str_c("values_", str_to_lower(level), "_", year, ".gpkg")),
               delete_dsn = TRUE)
  })

  message(year, ": fetched ", length(year_vectors), " vectors at every level")
})

# ---- 2. Consumer Price Index ----------------------------------------------
# Table 18-10-0004-01, the monthly CPI, used by 02_clean_data.R to restate every
# census median income in dollars of the latest income year in the data. This
# is the same series and method posts/households-and-income uses.
#
# All-items for Ontario: the CPI is not published for Kitchener-Cambridge-
# Waterloo (in Ontario only Toronto, Ottawa and Thunder Bay get their own), so
# Ontario's is the closest. Monthly rather than the annual averages in
# 18-10-0005-01, because the current year has no annual average yet; averaging
# a year's months is exactly how Statistics Canada computes it. Filtered on the
# way in, since the whole table is over a million rows.
get_cansim("18-10-0004-01") |>
  filter(GEO == "Ontario", `Products and product groups` == "All-items") |>
  write_csv(file.path(raw_dir, "table_18100004.csv"))

# The table's footnotes, saved beside it so 02_clean_data.R can report the ones
# that apply (cwr_quality_flags() in R/data_quality.R) without going back
# online. Wrapped in tryCatch() so a withdrawn table warns instead of stopping.
tryCatch(
  get_cansim_table_notes("18-10-0004-01") |>
    write_csv(file.path(raw_dir, "table_18100004_notes.csv")),
  error = \(e) warning("No footnotes for 18-10-0004-01: ", conditionMessage(e))
)

# ---- 3. 2021 confidence bounds and data quality indicators ----------------
# CensusMapper gives one estimate per area. Statistics Canada's own 2021 tables
# also publish a 95% confidence interval for each long-form count, which
# 02_clean_data.R turns into an interval for each share (cwr_add_share_ci() in
# R/census_ci.R). Searched for every long-form measure on the page
# (2026-11-08):
#   - 98-10-0232, households by tenure (renter share)
#   - 98-10-0400, highest certificate, diploma or degree by age (degree share)
#   - 98-10-0255, shelter-cost-to-income ratio by tenure (shares of all,
#     owner and renter households spending 30% or more on shelter; added
#     2026-11-13)
#   - 98-10-0464, main mode of commuting (transit and car shares), by
#     industry and occupation, kept at their totals. Its base, like
#     CensusMapper's, is commuters with a usual place of work or no fixed
#     workplace address. (98-10-0462, used until 2026-11-13, leaves out those
#     with no fixed address - its shares were up to 2 points off CensusMapper's.)
# No immigration table at census division or subdivision level carries bounds
# (98-10-0307 and 98-10-0348 were checked), so immigration gets no interval and
# its charts the stock "no intervals" note. Median household income has none
# either, and needs none in 2016 and 2021: it comes from tax records, not a
# sample. No 2016 table in the table service carries bounds at all, so 2016 and
# earlier years get no interval.
#
# Statistics Canada also publishes, for each long-form topic, the share of
# households that did not answer each question and the share whose answer was
# filled in ("imputed") - the per-question non-response and imputation rates
# the house rules ask for:
#   - 98-10-0560 housing, 98-10-0562 immigration, 98-10-0568 education,
#     98-10-0572 commuting, 98-10-0168 income, and 98-10-0166 for the short form.
#
# These tables cover every census subdivision in Canada, and the bounds tables
# run to tens of millions of rows, more than a 16 GB laptop holds comfortably.
# get_cansim_connection() saves the table to disk as a Parquet file and lets
# filter() run there, so only the kept rows are read into memory by
# collect_and_normalize(). (get_cansim() reads the whole table first; it is
# fine for small tables like the CPI.) Kept: Canada, Ontario, the Region (3530)
# and its districts (3530xxx). Canada's code in these tables is 11124, so it is
# matched by name.
census_tables <- c("98-10-0232", "98-10-0255", "98-10-0400", "98-10-0464",
                   "98-10-0560", "98-10-0562", "98-10-0568", "98-10-0572",
                   "98-10-0168", "98-10-0166")

#
# Some tables (98-10-0400 for one) have text cells that run over several lines,
# which the Parquet converter cannot read ("CSV parser got out of sync"). For
# those, the same call with format = "sqlite" is used instead: a slower
# converter that copes with them. Either way the result is the same table.
keep_region_rows <- \(connection) {
  connection |>
    # fixed(): "3530" is plain text, not a pattern - the SQLite reader only
    # accepts plain text here
    filter(GEO == "Canada" | GeoUID == "35" | str_starts(GeoUID, fixed("3530"))) |>
    collect_and_normalize()
}

walk(census_tables, \(table) {
  stem <- str_c("table_", str_remove_all(table, "-"))

  kept <- tryCatch(
    keep_region_rows(get_cansim_connection(table, format = "parquet")),
    error = \(e) {
      message(table, ": Parquet conversion failed, using SQLite instead")
      keep_region_rows(get_cansim_connection(table, format = "sqlite"))
    }
  )
  write_csv(kept, file.path(raw_dir, str_c(stem, ".csv")))

  # Footnotes, for cwr_quality_flags(), as for the CPI above.
  tryCatch(
    get_cansim_table_notes(table) |>
      write_csv(file.path(raw_dir, str_c(stem, "_notes.csv"))),
    error = \(e) warning("No footnotes for ", table, ": ", conditionMessage(e))
  )
  message(table, ": saved")
})

# ---- Response rates for 2016 and 2021: not fetched ------------------------
# The house rule is to fetch each area's long-form total non-response rate and
# leave out any area at 50% or more. For 2016 and 2021 those rates are on
# Statistics Canada's census profile pages and in its profile download files
# (www12.statcan.gc.ca), and since November 2026 that site answers scripts with
# a "Security Check" page (HTTP 403), so neither cwr_census_tnr() nor a
# download from here can reach them. CensusMapper does not carry them for those
# years. The dataset README says so; 02_clean_data.R keeps those areas, and the
# Reliability table discloses that their response rates were not checked.
