# data_quality.R
# ---------------------------------------------------------------------------
# Finds the data-quality flags and footnotes that apply to the data a post
# actually uses, prints them, and records them in the post's
# data/quality_flags.csv so they are still on record when the post is reviewed.
#
# Statistics Canada marks individual figures with symbols: E "use with caution",
# F "too unreliable to be published", x "suppressed", A to D quality grades, p
# "preliminary" and so on. A full table carries thousands of them, almost all on
# rows a post throws away, so the check runs on the rows the cleaning script
# KEEPS: filter to your places, years and categories first, then call
# cwr_quality_flags() before dropping the flag columns or the missing values.
#
# It also REMOVES what this site never uses. Every figure whose flag is level
# "unusable" below - including E, "use with caution" - comes back as missing
# (NA), so it cannot reach a chart. Greg never uses figures flagged E
# (2026-09-18), and F, x and .. have no figure to use anyway. The function
# returns the data with those figures blanked, so the script must carry on
# with what it returns:
#   kept <- kept |> cwr_quality_flags(...)
# Blanking rather than dropping rows is deliberate: a total built from a
# blanked part comes out NA, which is loud, where a dropped row would quietly
# make the total too small.
#
# Where the flags are in a Statistics Canada download:
#   - Regular tables (get_cansim()): a STATUS column holds "..", "x", "E", "F",
#     "A" to "D"; a SYMBOL column holds "p", "r"; TERMINATED holds "t". cansim
#     turns "F" into a missing status; the function puts it back (see below).
#   - Census tables (98-10-xxxx): one Symbol column holds all of them. A wide
#     census table has one Symbol column after each value column (Symbol,
#     Symbol_1, Symbol_2 ...), each belonging to the column just before it.
#   - Footnotes: cansim::get_cansim_table_notes() lists the table's notes, each
#     tied either to the whole table or to one member of one dimension
#     ("Men+", "Kitchener"). R/01_get_data.R saves them to data-raw/ next to the
#     table so the cleaning script can read them without going online.
#
# Usage, in a post's R/02_clean_data.R:
#
#   source(here("R", "data_quality.R"))
#   kept <- raw |>
#     filter(geo %in% places, ref_date >= 2016) |>
#     cwr_quality_flags(
#       "35-10-0177-01",
#       notes = read_csv(file.path(raw_dir, "table_35100177_notes.csv")),
#       log   = file.path(data_dir, "quality_flags.csv")
#     )
#
# Other sources: pass `flag_cols` (the column holding the flag) and `legend`
# (a tibble of flag, meaning, level) built from that source's documentation.
# A source with caveats but no flag column gets a row in the README's
# Reliability table instead; there is nothing here to run.
# ---------------------------------------------------------------------------

library(tidyverse)
library(janitor)

# Statistics Canada's standard symbol legend. `level` sorts what needs a
# decision from what is only worth knowing:
#   unusable - no publishable figure (F, x, ..), or one this site never uses
#              (E); cwr_quality_flags() blanks every one of them
#   caution  - a figure exists but carries a warning from its publisher, or a
#              symbol this legend does not know; the reader should be told
#   note     - worth knowing, rarely changes a chart. Statistics Canada's
#              quality ratings A to D all sit here: D, "acceptable", is its
#              lowest published rating but is not a caution - "use with
#              caution" is E, which this site never uses at all. A D figure is
#              charted as it is and disclosed in the README's Reliability
#              table, with no note on the chart (Greg's rule, 2026-09-20).
# A symbol not listed here is reported as "caution" with a prompt to look it up
# in that table's own legend, which is printed under the table on the web page.
cwr_quality_legend <- tribble(
  ~flag, ~meaning,                                                        ~level,
  "F",   "too unreliable to be published",                                "unusable",
  "x",   "suppressed to meet the confidentiality requirements of the Statistics Act", "unusable",
  ".",   "not available for any reference period",                        "unusable",
  "..",  "not available for a specific reference period",                 "unusable",
  "E",   "use with caution (never used on this site)",                    "unusable",
  "D",   "data quality: acceptable",                                      "note",
  "C",   "data quality: good",                                            "note",
  "B",   "data quality: very good",                                       "note",
  "A",   "data quality: excellent",                                       "note",
  "p",   "preliminary (will be revised)",                                 "note",
  "r",   "revised",                                                       "note",
  "0s",  "rounded to zero (the true value is not zero)",                  "note",
  "*",   "significantly different from the reference category (p < 0.05)", "note",
  "...", "not applicable",                                                "note",
  "t",   "terminated (the series is no longer updated)",                  "note"
)

# Footnotes are mostly definitions ("Age refers to..."). These words mark the
# ones about the quality or comparability of the figures, which are the ones
# reported. The rest are counted, so it is clear something was skipped. The
# list is deliberately narrow: broad words such as "estimate", "exclude" or
# "imputed" matched definitions ("imputed rent" is an income concept) and
# buried the notes that matter.
cwr_quality_words <- regex(
  str_c(
    "caution", "reliab", "data quality", "suppress", "confidential",
    "rounding", "revis", "preliminar", "break in", "not comparable",
    "comparability", "sampl", "coefficient of variation", "standard error",
    "confidence interval", "imputed using", "imputation", "undercoverage",
    "incomplete",
    sep = "|"
  ),
  ignore_case = TRUE
)

cwr_quality_flags <- function(data, table, notes = NULL, log = NULL,
                              values = NULL, flag_cols = NULL, value_cols = NULL,
                              legend = cwr_quality_legend) {
  # The data is returned with its own column names, so the caller's code works
  # unchanged; the checks below work on a clean_names() copy. clean_names()
  # keeps the columns in order, so a column's position is the same in both.
  original <- data
  data <- clean_names(data)
  cols <- names(data)

  # ---- Which columns hold flags --------------------------------------------
  # clean_names() has turned STATUS / Symbol / Symbol_1 into status / symbol /
  # symbol_1, so one pattern finds them in either kind of table.
  if (is.null(flag_cols)) {
    flag_cols <- cols[str_detect(cols, "^(status|symbol|terminated)(_\\d+)?$")]
  } else {
    flag_cols <- make_clean_names(flag_cols)
  }

  # A wide census table: each symbol column belongs to the value column just
  # before it. Given `values` (the value columns the post keeps), only their
  # symbol columns are checked, so flags on columns the post drops are ignored.
  if (!is.null(values)) {
    values <- make_clean_names(values)
    owner <- set_names(cols[match(flag_cols, cols) - 1], flag_cols)
    flag_cols <- flag_cols[owner %in% values | str_detect(flag_cols, "^(status|terminated)")]
  }

  # ---- Put back the F that cansim drops --------------------------------------
  # cansim (0.5.0) reads Statistics Canada's CSVs with "F" in its list of
  # missing-value strings, so a figure flagged F ("too unreliable to be
  # published") arrives with no value AND no status - the flag is lost before
  # this function sees it. In a regular table (STATUS and VALUE columns), a
  # missing figure with no status is what an F becomes and nothing else: "..",
  # "x" and "E" all survive the download. So the F is put back, in the data
  # checked here and in the data handed back, where a post may read the status
  # to say why a figure is missing. Confirmed 2026-09-18 against Statistics
  # Canada's own CSV for table 32-10-0372-01 (Wilmot, Ontario, Total pigs,
  # 2021), which shows "F" on a cell cansim returns empty.
  #
  # Census tables (98-10-xxxx) are left alone: they carry a Symbol column, not
  # STATUS, and in every census table the site has downloaded no blank figure
  # lacks a symbol, so there is no lost F to restore and no evidence of what a
  # bare blank would mean there.
  #
  # The rows must also still be straight from get_cansim(), which the
  # COORDINATE column marks. A table that has been pivoted and had its flags
  # joined back on (the crime dataset, in the globe-csi post) has blanks for
  # combinations that were never published at all, and calling those F would be
  # wrong. The crime dataset's raw files had no lost F when checked (2026-09-18).
  if (all(c("status", "value", "coordinate") %in% cols) && !str_starts(table, "98-10")) {
    lost_f <- is.na(data[["value"]]) & is.na(data[["status"]])
    data[["status"]][lost_f] <- "F"
    original[[match("status", cols)]][lost_f] <- "F"
  }

  # A few readable columns to say where a flag sits: the period, the place and
  # the category columns, leaving out codes and machinery.
  id_cols <- cols[
    map_lgl(data, is.character) &
      !str_detect(cols, "hierarchy|classification|dguid|geo_uid|coordinate|uom|scalar|vector|decimals|^value$|val_norm") &
      !cols %in% flag_cols
  ] |> head(4)

  # ---- Flags on the kept rows ----------------------------------------------
  symbols <- flag_cols |>
    map(\(col) {
      data |>
        # "0" is not a symbol: Statistics Canada's cell-by-cell service
        # (get_cansim_data_for_table_coord_periods()) returns 0 for "no symbol"
        filter(!is.na(.data[[col]]), !str_trim(.data[[col]]) %in% c("", "0")) |>
        mutate(flag = str_trim(.data[[col]]), column = col) |>
        select(flag, column, all_of(id_cols))
    }) |>
    list_rbind()

  found <- if (nrow(symbols) == 0) {
    tibble()
  } else {
    symbols |>
      unite("location", all_of(id_cols), sep = " / ", na.rm = TRUE) |>
      group_by(flag) |>
      summarise(
        rows = n(),
        columns = str_c(unique(column), collapse = ", "),
        examples = str_c(head(unique(location), 3), collapse = "; "),
        .groups = "drop"
      ) |>
      left_join(legend, by = "flag") |>
      mutate(
        kind = "symbol",
        meaning = coalesce(meaning, "not in the standard legend - look it up in this table's symbol legend"),
        level = coalesce(level, "caution")
      )
  }

  # ---- Footnotes that apply --------------------------------------------------
  # A note applies when it covers the whole table (no dimension named) or when
  # its member appears somewhere in the kept rows. Members that exist only as
  # column names in a wide table are not matched; their notes are caught only
  # if they are table-wide, so read the table's footnotes too when it is wide.
  skipped_notes <- 0
  if (!is.null(notes)) {
    notes <- clean_names(notes)
    kept_values <- data |> select(where(is.character)) |> unlist(use.names = FALSE) |> unique()
    applicable <- notes |>
      filter(is.na(member_name) | member_name %in% kept_values)
    # One note can be tied to several kept members ("Ontario", "All-items"),
    # so it is kept once
    applicable <- applicable |> distinct(note_id, .keep_all = TRUE)
    quality <- applicable |> filter(str_detect(note, cwr_quality_words))
    skipped_notes <- nrow(applicable) - nrow(quality)
    if (nrow(quality) > 0) {
      found <- bind_rows(
        found,
        quality |>
          cwr_note_rows()
      )
    }
  }

  # ---- Report ----------------------------------------------------------------
  level_order <- c("unusable", "caution", "note")
  if (nrow(found) > 0) {
    found <- found |>
      mutate(table = table, .before = 1) |>
      arrange(factor(level, level_order), kind, flag) |>
      select(table, kind, level, flag, meaning, rows, columns, examples)
  }

  if (nrow(found) == 0) {
    message("Data quality, ", table, ": no flags or quality footnotes on the rows kept.")
  } else {
    lines <- found |>
      pmap_chr(\(kind, level, flag, meaning, rows, examples, ...) {
        if (kind == "symbol") {
          str_glue("  [{level}] {flag}: {meaning} - {rows} row(s), e.g. {examples}")
        } else {
          str_glue("  [{level}] footnote {flag}: {meaning}")
        }
      })
    message(
      "Data quality, ", table, ": ", nrow(found), " flag(s) apply to the rows kept.\n",
      str_c(lines, collapse = "\n"),
      "\nDecide how each is handled before charting it (WORKFLOW.md section 3.2)."
    )
  }
  if (skipped_notes > 0) {
    message("  (", skipped_notes, " other footnote(s) apply but are definitions, not quality notes.)")
  }

  # ---- Record ----------------------------------------------------------------
  # One file per post; each table's rows are replaced every time the script
  # runs, so it always matches the current data and never piles up duplicates.
  # lazy = FALSE reads the whole file at once: readr otherwise reads lazily and
  # can keep it open on Windows, so writing it back fails with "Cannot open
  # file for writing".
  if (!is.null(log)) {
    old <- if (file.exists(log)) {
      read_csv(log, col_types = cols(.default = col_character()), lazy = FALSE) |> filter(table != !!table)
    } else {
      tibble()
    }
    new <- if (nrow(found) > 0) mutate(found, across(everything(), as.character)) else tibble()
    # The log is rewritten once per table, and OneDrive can hold the file for a
    # moment while it syncs the last write; insistently() tries again, half a
    # second apart, up to ten times, before giving up.
    write_log <- insistently(write_csv, rate = rate_delay(0.5, max_times = 10), quiet = TRUE)
    bind_rows(old, new) |>
      arrange(table) |>
      write_log(log, na = "")
  }

  # ---- Remove what is never used ---------------------------------------------
  # Which column holds the figure a flag belongs to. In a wide census table it
  # is the column just before the symbol column; in a long table it is the
  # value column (and cansim's val_norm copy of it). `value_cols` names it for
  # a source that calls it something else.
  never_use <- legend |> filter(level == "unusable") |> pull(flag)
  # val_norm only ever comes as a copy of value: without a value column there
  # is nothing reliable to blank, and the function stops rather than guess.
  long_values <- if (!is.null(value_cols)) {
    make_clean_names(value_cols)
  } else if ("value" %in% cols) {
    intersect(c("value", "val_norm"), cols)
  } else {
    character()
  }
  removed <- 0
  removed_flags <- character()   # the flags that actually took a figure away

  for (col in flag_cols) {
    hit <- !is.na(data[[col]]) & str_trim(data[[col]]) %in% never_use
    if (!any(hit)) next

    targets <- if (!is.null(values) && str_starts(col, "symbol")) cols[match(col, cols) - 1] else long_values
    if (length(targets) == 0) {
      stop("Data quality, ", table, ": figures flagged ", str_c(unique(str_trim(data[[col]][hit])), collapse = ", "),
           " in column '", col, "' must be removed, but there is no value column to blank. ",
           "Pass value_cols = (long table) or values = (wide census table).", call. = FALSE)
    }
    # Counted on the first target only: val_norm is a copy of the same figure
    first <- match(targets[1], cols)
    had_figure <- hit & !is.na(original[[first]]) & original[[first]] != ""
    removed <- removed + sum(had_figure)
    removed_flags <- union(removed_flags, str_trim(data[[col]][had_figure]))
    for (target in targets) {
      original[[match(target, cols)]][hit] <- NA
    }
  }

  if (removed > 0) {
    # Only the flags that had a figure to remove. It used to name every
    # unusable flag found, so "x" and ".." - which never come with a figure -
    # were listed beside the E that did the removing.
    message("  Removed ", removed, " figure(s) flagged ", str_c(intersect(never_use, removed_flags), collapse = ", "),
            ": they are now missing (NA) and cannot reach a chart. Give them a row in the README's Reliability table.")
  }

  invisible(original)
}

# Reads back the footnotes a post's 01_get_data.R saved for one table, ready to
# hand to cwr_quality_flags(notes = ). `01_get_data.R` writes them next to the
# raw table it downloaded, as "<file stem>_notes.csv":
#
#   get_cansim_table_notes("35-10-0177-01") |>
#     write_csv(file.path(raw_dir, "table_35100177_notes.csv"))
#
# so a cleaning script reads them back with
#
#   notes = cwr_table_notes("table_35100177", raw_dir)
#
# Every column is read as text on purpose. A note number is an identifier, not
# a quantity, and read_csv() would otherwise guess a type per file - so the
# same note could arrive as "36" from one table and 36 from another, and the
# join to the README's hidden flag codes would silently miss.
#
# `dir` defaults to `raw_dir`, which every cleaning script sets near the top.
# Four posts had this same three-line reader copied into them before it moved
# here (2026-09-26).
cwr_table_notes <- function(file_stem, dir = get0("raw_dir", envir = parent.frame())) {
  if (is.null(dir)) {
    stop("cwr_table_notes(): no raw_dir in this script, so say where the notes are: ",
         "cwr_table_notes(\"", file_stem, "\", dir = here(...))", call. = FALSE)
  }
  read_csv(file.path(dir, str_c(file_stem, "_notes.csv")),
           col_types = cols(.default = col_character()))
}

# Footnote rows in the same shape as symbol rows. `flag` is the note number,
# `meaning` the note text, and `columns` says what the note is attached to.
cwr_note_rows <- function(notes) {
  notes |>
    mutate(
      kind = "footnote",
      level = if_else(
        str_detect(note, regex("caution|unreliable|suppress|not comparable|break in", ignore_case = TRUE)),
        "caution", "note"
      ),
      flag = as.character(note_id),
      # Notes arrive with HTML links in them; keep the words
      meaning = str_squish(str_remove_all(note, "<[^>]+>")),
      rows = NA_integer_,
      columns = if_else(is.na(member_name), "whole table", str_c(dimension_name, ": ", member_name)),
      examples = NA_character_
    ) |>
    select(kind, level, flag, meaning, rows, columns, examples)
}

# ---- Census response rates -------------------------------------------------
# The long-form census's own quality indicators, which every post using
# long-form data checks (cwr-charts rule 9b). Two kinds:
#
#   - The total non-response (TNR) rate: the share of households that sent
#     back nothing usable. Statistics Canada gives one for each area and each
#     questionnaire, and says data for an area whose rate is 50% or more should
#     be "used with caution" - the same words as its E flag, so this site does
#     not use long-form figures for such an area. The rates are printed on each
#     area's Census Profile "More information" page and in no table the cansim
#     package can fetch, so cwr_census_tnr() reads them from that page.
#   - Non-response and imputation rates per question: the share of answers to
#     one question that were missing, and that Statistics Canada filled in.
#     These are ordinary tables, one per topic ("Long-form data quality
#     indicators for commuting", 98-10-0572-01, and so on), fetched with
#     get_cansim() like any other.
#
# Neither is a flag on a figure, so neither goes through cwr_quality_flags().
# The post's README records both in its Reliability table.

# Short-form and long-form TNR rates, in percent, for a set of 2021 census
# DGUIDs ("2021A00053530013" is Kitchener; "2021A00033530" Waterloo Region).
# Run in 01_get_data.R, which saves the result to data-raw/.
cwr_census_tnr <- function(dguids) {
  purrr::map(dguids, \(dguid) {
    page <- httr2::request(str_c(
      "https://www12.statcan.gc.ca/census-recensement/2021/dp-pd/prof/details/",
      "moreinfo-plusinfo.cfm?Lang=E&cdguid=", dguid, "&DGUIDlist=", dguid
    )) |>
      httr2::req_perform() |>
      httr2::resp_body_string()
    # "Total non-response (TNR) rate, long-form census questionnaire: 2.9%"
    rates <- str_match_all(
      page,
      r"(Total non-response \(TNR\) rate, (short|long)-form census questionnaire: ([0-9.]+)%)"
    )[[1]]
    if (nrow(rates) == 0) stop("No TNR rates found on the Census Profile page for ", dguid, call. = FALSE)
    tibble(
      dguid = dguid,
      # The page title names the area: "... More information: Kitchener, City (CY) [...]"
      geo = str_squish(str_match(page, r"(More information: ([^<\[]+))")[, 2]),
      questionnaire = rates[, 2],
      tnr_rate = as.numeric(rates[, 3])
    )
  }) |>
    purrr::list_rbind()
}
