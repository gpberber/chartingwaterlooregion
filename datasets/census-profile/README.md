# Census profile, 1996 to 2021

Shared dataset used by several posts. Load it in a post with:

```r
source(here::here("datasets", "census-profile", "R", "load.R"))
```

## Pipeline

| Script | What it does | Run when |
|---|---|---|
| `R/01_get_data.R` | Downloads raw inputs into `data-raw/` (or fetches them from a GitHub Release) | when the source updates |
| `R/02_clean_data.R` | Turns `data-raw/` into the tidy files in `data/` | after `01_get_data.R` |
| `R/helpers.R` | Functions and definitions shared by the pipeline and by posts | sourced by the others |
| `R/load.R` | Reads `data/` into named objects for a post | in every post that uses this dataset |

## Sources

| Data | Source | Table / URL | Licence |
|---|---|---|---|
| | | | |

## Files in `data/`

| File | Contents | In git? |
|---|---|---|
| | | Yes / No: GitHub Release `data-dataset-census-profile-v1` |

## Caveats

- **`degree_15_plus` in 2001 covers ages 20 and over, not 15 and over.** The 2001 census profile
  counts highest level of schooling only for the population 20 years and over (`v_CA01_1384`,
  `v_CA01_1397`), and CensusMapper has no 15-and-over version. Leaving out 15- to 19-year-olds,
  few of whom hold a degree, makes the 2001 share higher than a 15-and-over share would be, so it
  is not comparable with the other years. Census Trends leaves 2001 out, so it is unaffected; a
  post that uses 2001 must say so or drop it.
- **`no_credential_15_plus`, `high_school_15_plus`, `trades_15_plus` and `college_15_plus` start
  in 2006.** They are shares of the population 15 and over by highest certificate, diploma or
  degree, which the census profiles report from 2006. The 1996 and 2001 profiles report highest
  level of schooling, whose groups do not match, so those years have no figure. `trades_15_plus`
  is apprenticeship and other trades certificates together; apprenticeship alone is published
  only from 2016 (`v_CA16_5069`, `v_CA21_5838`) and is not in the dataset.
- **`owner`** is the share of private households that own their home, with the same denominators
  as `renter` (owned + rented + band housing in 1996 and 2001).
- **`unoccupied_dwellings` starts in 2006, and 2006 covers only ten areas.** It is the share of
  all private dwellings not occupied by usual residents (empty, or lived in only by temporary or
  foreign residents): `02_clean_data.R` takes the published count of dwellings occupied by usual
  residents from all private dwellings, and the numerator is that difference. CensusMapper
  carries the count of all private dwellings only from 2011 (`v_CA11F_2`, `v_CA16_404`,
  `v_CA21_4`; fetched 2026-11-12 and added to the existing `data-raw/` files). The 2006 figures
  for Canada, Ontario, the Region and the seven districts are typed in `R/dwellings_2006.csv`,
  read on 2026-11-12 from Statistics Canada's 2006 Community Profiles (92-591-XWE) and its 2006
  population and dwelling counts table for census subdivisions (97-550-XWE2006002); there are
  none for tracts or small areas. The 1996 profiles publish only occupied dwellings, so 1996
  and 2001 have no figure.
- **Matched areas, 2006 on** (`matched_areas.csv`, `measures_matched.csv`,
  `boundaries_matched.gpkg`). Statistics Canada redraws its areas every census, so
  `02_clean_data.R` matches the censuses from 2006 on, one district at a time, with
  `tongfen::estimate_tongfen_correspondence()` (200 m tolerance), into areas every one of them
  adds up to: 669 small areas (`matched_da`) and 115 tracts (`matched_ct`, with Wellesley's
  small areas where it has no tracts). Each matched area's figures are added up from the raw
  counts of the areas it holds and run through the same steps as every other area, median age
  included; `cp_map_layer()` maps them. Medians and averages published as they are (median
  income, average age) cannot be added up and are left out. Wilmot had no tracts in 2006 or
  2011, so those years' small areas are put in the matched tract holding most of their land
  (`approximate` in `matched_areas.csv`). 2001 is not matched: its small areas, drawn very
  differently, would merge Wellesley into one area. The matched figures are in their own file
  so `measures.csv` stays well under 25 MB; `load.R` reads both into `census_measures`.
- **A refused download, since filled in.** CensusMapper twice refused part of a download when
  the API key's quota ran out (2026-11-10 and 11), leaving 13 vectors out of the 2006 small-area
  file and 5 out of every 2011 file (ownership and education). They were fetched on 2026-11-12
  and added to the existing `data-raw/` files. If `01_get_data.R` stops partway with "request
  exceeds API limit", wait for the quota to reset and run it again: CensusMapper's cache keeps
  what already came down.

## Reproduce

```r
source("R/packages.R"); install_missing()
source("datasets/census-profile/R/01_get_data.R")
source("datasets/census-profile/R/02_clean_data.R")
```

## Versions

| Tag | Date | Change |
|---|---|---|
| `data-dataset-census-profile-v1` | 2026-11-08 | First release |
