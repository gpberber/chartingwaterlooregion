# packages.R
# ---------------------------------------------------------------------------
# Every R package used on the site, in one place, so a reader can install them
# all with two lines:
#
#   source("R/packages.R")
#   install_missing()
#
# When a post adds a new library() call, add the package here too (the
# /review-post skill checks this). Exact versions used for each post are
# printed in that post's Reproducibility section.
#
# A package no post or shared script uses any more comes out again, so a reader
# is never asked to install something for nothing: readxl, openxlsx, pdftools,
# changepoint, segmented and prophet went that way on 2026-09-26, with the
# phone-queues post they belonged to. Tools only this repository's author runs
# are not listed either. (rmapshaper used to be the one example, when only
# _dev/logo/make_logo.R used it; the census-profile dataset, which is public,
# now needs it too, so it is in the list.)
# ---------------------------------------------------------------------------

cwr_packages <- c(
  # House stack, loaded by R/theme_cwr.R
  "tidyverse", "scales", "ggtext", "shadowtext", "ggrepel", "patchwork", "gt", "gtExtras", "here",
  "janitor", "conflicted", "prismatic", "systemfonts", "ragg", "png",
  "ggiraph", "gdtools", "htmltools",   # interactive charts, cwr_interactive()
  "ggh4x",   # facets with an axis on every panel and panels sized to their rows (nd-population-forecast; once kwc-da-pop-changes)
  "gtable", "rlang",   # called by name in R/figures.R and R/maps.R (both arrive with ggplot2, listed so the list is complete)

  # Rendering and publishing
  "quarto", "rmarkdown", "knitr", "sessioninfo", "gh", "httr2",
  "zip",   # R/data_bundle.R builds each post's download zip with it
  "xml2", "jsonlite", "yaml", "magick",   # R/seo_post_render.R, run after every render

  # Data sources and file formats
  "cansim", "arrow", "writexl",
  "cmhc",   # CMHC's Housing Market Information Portal (Vital Statistics page)
  "pdftools",   # posts/wrhn-fsa/R/extract_helpers.R, for checking a transcribed statement against its PDF; datasets/water-permits/R/02_clean_data.R, the Region's flow tables
  "readxl",   # datasets/nd-population-forecast: the Ministry of Finance projection workbooks; datasets/crea-hpi: CREA's MLS HPI workbooks
  "cancensus",   # datasets/nd-population-forecast (census ages 1996-2011), datasets/population-since-1971; CensusMapper (free API key in ~/.Renviron)

  # Spatial and maps
  "sf", "units", "farver",   # farver: cwr_text_on_fill() in R/maps.R
  "tongfen",   # datasets/census-profile: matched areas from 2006 on (tried and dropped for population-since-1971)
  "leaflet", "commonmark", "htmlwidgets",   # street maps a reader can pan and hover, cwr_leaflet() in R/maps.R
  "rmapshaper",   # datasets/census-profile/R/02_clean_data.R thins the map outlines with it

  # Time series and text
  "broom", "slider", "tidytext",

  # Used by the crime dataset's 00_setup.R
  "pacman"

  # Not listed until something uses them, by the rule above: shiny and
  # rsconnect (no post has an app yet; /shiny-post adds them with the first
  # one) and lobstr (named only in a comment in the crime dataset's
  # 02_clean_data.R, as a memory check to run by hand). Taken out 2026-11-15.
)

# Install any package in the list that is not already installed.
install_missing <- function(packages = cwr_packages) {
  installed <- rownames(installed.packages())
  to_install <- setdiff(packages, installed)
  if (length(to_install) == 0) {
    message("All ", length(packages), " packages are already installed.")
    return(invisible(NULL))
  }
  message("Installing: ", paste(to_install, collapse = ", "))
  install.packages(to_install, repos = "https://cloud.r-project.org")
  invisible(to_install)
}
