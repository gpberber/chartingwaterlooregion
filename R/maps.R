# maps.R
# ---------------------------------------------------------------------------
# House map style for Charting Waterloo Region: the few pieces every map of
# the Region needs, so no post works them out again.
#
# Posts get this file for free - theme_cwr.R sources it - and a cleaning
# script that needs cwr_label_point() sources it on its own:
#
#   source(here::here("R", "maps.R"))
#
# It holds:
#   cwr_map_crs     the projection every map is drawn in
#   cwr_label_point()   the roomiest point inside each shape, for its label
#   cwr_map_nudges  the three district labels that need moving off that point
#   cwr_map_theme() the theme every map adds (no axes, no gridlines)
#   cwr_text_on_fill()  white or black label text, whichever the fill needs
#   cwr_leaflet()   a leaflet street map set out like a house chart
#   cwr_hover_box() a leaflet map's hover text shown in a corner box, not
#                   by the pointer
#   cwr_refit_on_resize()  a leaflet map fitted to its area again whenever
#                   it changes size, until the reader moves it
#   cwr_grow_with_zoom()  a leaflet map's circle markers grown as the reader
#                   zooms in, in proportion
#   cwr_fit_to_outlines()  small areas made to meet the district lines exactly
#   cwr_district_shapes()  the seven districts, named, borders only (no lakes)
#   cwr_map_labels()  labels placed and sized well inside their shapes on
#                   each version, by cwr_figure() (cwr_fit_map_labels())
#
# sf is not loaded here: a post or script that draws a map loads it itself
# (library(sf)), and these functions call sf:: explicitly so they work either
# way.
# ---------------------------------------------------------------------------

# EPSG:3161 is "NAD83 / Ontario MNR Lambert", a projection made for Ontario:
# shapes this size keep their true proportions on it, and its coordinates are
# metres, so distances on a map can be given in metres. Boundary data is
# stored in plain latitude and longitude (EPSG:4326) and projected at drawing
# time, never the other way round.
cwr_map_crs <- 3161

# Where a label sits inside a shape.
#
# A centroid is the obvious choice and the wrong one: for a crescent or an
# L-shaped district it can fall outside the shape altogether.
# st_point_on_surface() is guaranteed to land inside but only promises
# "inside", not "roomy", and it happily returns a point in a narrow arm where
# no label would fit. st_inscribed_circle() answers the question actually
# being asked - what is the largest circle that fits inside this shape? - and
# its centre is the point furthest from any edge.
#
# Returns one row per shape: the point as longitude and latitude (so it can be
# written to a plain csv), and the circle's radius in kilometres, which says
# how much room the label has there.
#
# Two details. The work is done in metres, because "largest circle" is a
# question about a flat plane. And GEOS is asked one shape at a time, because
# given several at once it returns all their circles in one unlabelled bag
# with no way to tell which belongs to which.
cwr_label_point <- function(shapes, dTolerance = 10) {
  shapes |>
    sf::st_transform(cwr_map_crs) |>
    sf::st_geometry() |>
    purrr::map(\(shape) {
      circle <- sf::st_inscribed_circle(
        sf::st_sfc(shape, crs = cwr_map_crs), dTolerance = dTolerance
      )
      circle <- circle[!sf::st_is_empty(circle)]
      # The circle comes back as a polygon, so its centre is the middle of its
      # bounding box and its radius half that box's width
      box <- sf::st_bbox(circle)
      tibble::tibble(
        x = unname((box[["xmin"]] + box[["xmax"]]) / 2),
        y = unname((box[["ymin"]] + box[["ymax"]]) / 2),
        label_room_km = unname((box[["xmax"]] - box[["xmin"]]) / 2 / 1000)
      )
    }) |>
    purrr::list_rbind() |>
    sf::st_as_sf(coords = c("x", "y"), crs = cwr_map_crs) |>
    sf::st_transform(4326) |>
    (\(points) dplyr::bind_cols(
      sf::st_drop_geometry(points),
      sf::st_coordinates(points) |>
        tibble::as_tibble() |>
        rlang::set_names(c("lon", "lat"))
    ))()
}

# Where a label of a given size sits inside a shape.
#
# cwr_label_point() above answers "where is there most room for a point"; this
# answers "where is there most room for these words", which is what a map label
# actually needs. The two differ whenever the label is wide or deep next to its
# shape - on a map of the Region with a few lines of caption, "Waterloo" over
# its figure is about 8 km wide, which is most of the width of Waterloo.
#
# `width` is the label's width in metres and `height` its total height (measure
# the text, do not guess it). **Give `width` one entry per line, top line
# first**, and each line is treated at its own width: a name over a share is a
# wide line above a narrow one, not a rectangle as wide as the name, and the
# corners under the short line are room the label does not need. Modelling it
# as one rectangle keeps a label higher in a shape that narrows downwards than
# it has to be.
#
# The shape is covered in a grid of candidate positions; at each, the label's
# lines are sampled and the distance from every sample to the nearest border
# measured, counting as negative where a sample falls outside. The position
# whose worst sample is best wins - the widest gap between borders that holds
# the whole label. Kept for the maps drawn with it (commuting); a new map
# labels its shapes with cwr_map_labels() below, which keeps every word well
# inside (Greg, 2026-12-14; rule 12a in the cwr-charts skill).
cwr_label_spot <- function(shape, width, height, cellsize = 250) {
  shape <- sf::st_geometry(shape)
  border <- sf::st_cast(shape, "MULTILINESTRING")

  candidates <- sf::st_make_grid(shape, cellsize = cellsize, what = "centers")
  candidates <- candidates[sf::st_within(candidates, shape, sparse = FALSE)[, 1]]
  xy <- sf::st_coordinates(candidates)

  # Each line as a row of sample points at its own width, stacked from the top
  # down, relative to the middle of the whole label
  line_height <- height / length(width)
  offsets <- purrr::imap(width, \(line_width, line) {
    middle <- height / 2 - (line - 0.5) * line_height
    tidyr::expand_grid(
      dx = seq(-line_width / 2, line_width / 2, length.out = 7),
      dy = middle + c(-line_height / 2, 0, line_height / 2)
    )
  }) |>
    purrr::list_rbind()

  # Every candidate's samples in one table, so sf is asked once rather than
  # once per candidate
  samples <- tidyr::expand_grid(
    candidate = seq_len(nrow(xy)),
    offsets
  ) |>
    dplyr::mutate(x = xy[candidate, 1] + dx, y = xy[candidate, 2] + dy)

  sample_points <- sf::st_as_sf(samples, coords = c("x", "y"), crs = cwr_map_crs)
  distance <- as.numeric(sf::st_distance(sample_points, border))
  inside <- sf::st_within(sample_points, shape, sparse = FALSE)[, 1]

  best <- samples |>
    dplyr::mutate(clearance = dplyr::if_else(inside, distance, -distance)) |>
    dplyr::summarise(clearance = min(clearance), .by = candidate) |>
    dplyr::slice_max(clearance, n = 1, with_ties = FALSE)

  tibble::tibble(
    x = xy[best$candidate, 1],
    y = xy[best$candidate, 2],
    clearance = best$clearance
  )
}

# The roomiest point is not always where a label looks centred once the words
# are drawn, so three of the seven are moved, in metres east and north. These
# came from rendering the welcome post's map and looking at it, the phone
# version especially, where the words are largest against the shapes.
# Waterloo's was measured rather than judged: its name is shifted until the
# nearest border point on its left is as far away as the nearest on its right,
# which on its slanting north-west edge is further east than it looks.
#
# Kept for the welcome map, which uses it. A new map never nudges a label by
# hand: cwr_map_labels() below places and sizes them (rule 12a).
cwr_map_nudges <- tibble::tribble(
  ~name,             ~dx,    ~dy,
  "Waterloo",        2000,   1200,
  "Cambridge",        350,  -2200,
  "North Dumfries", -1000,   -300
)

# theme_cwr() is built for charts with axes; a map wants none of them. Each
# element is named individually because the theme sets them individually, and
# a blanket axis.text would not override the more specific setting.
cwr_map_theme <- function() {
  ggplot2::theme(
    axis.text.x = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
    axis.ticks.x = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
    axis.line.x = ggplot2::element_blank(), axis.line.y = ggplot2::element_blank(),
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank()
  )
}

# Label text on a shaded shape: white where the fill is dark, black where it is
# light. The fill colour is worked out the way scale_fill_gradient() works it
# out, and its lightness read off in the Lab colour space, where 0 is black and
# 100 white. Below `switch_at`, white text reads better.
cwr_text_on_fill <- function(values, low, high, limits, switch_at = 55) {
  fills <- scales::pal_seq_gradient(low, high)(scales::rescale(values, from = limits))
  lightness <- farver::decode_colour(fills, to = "lab")[, "l"]
  dplyr::if_else(lightness < switch_at, "white", "black")
}

# A leaflet map - shapes over OpenStreetMap's streets, which a reader can pan,
# zoom and hover - set out like a house chart: the title and subtitle above,
# the notes and source line below, in the chart's sizes and colours. A
# ggplot map is a picture; this one is a web page, so cwr_figure() cannot draw
# it, and the words are written around it in HTML instead.
#
# `map` is the finished leaflet() widget. `title` and `subtitle` are strings
# like a chart's labs(), and `caption` is cwr_caption()'s output, written in
# the chunk as for any chart; its markdown (*italics*, <sup>, <br>) is turned
# into HTML here. `alt` describes the map for screen readers, which announce
# it as a figure. `subtitle = NULL` draws no subtitle line, for a map whose
# title and tab already say it all (the Census Trends maps, Greg, 2026-11-12).
#
# Use it in a chunk WITHOUT `output: asis`. `id` ("fig-...") numbers the map
# like any chart (Greg, 2026-10-14): it goes in a Quarto figure div, so
# "Figure 2" appears under it and @fig-... works in the prose, and its sources
# go into the "Detailed table sources" table. `number` and `part_of` work as
# in cwr_figure(). Without an id the map is drawn bare and unnumbered, as maps
# were before, and is left out of that table. `legend` takes a key from
# cwr_map_key() (below), set out between the subtitle and the map.
cwr_leaflet <- function(map, title, subtitle, caption, alt, id = NULL,
                        number = NULL, part_of = NULL, legend = NULL) {
  # cwr_caption() writes markdown, the way ggtext reads it; commonmark turns
  # it into HTML. Its <p> wrapper is dropped so the margins below decide the
  # spacing.
  caption_html <- commonmark::markdown_html(caption) |>
    stringr::str_remove_all("</?p>") |>
    stringr::str_trim()

  # theme_cwr(): title bold at base size, subtitle bold at 0.7, caption grey
  # at 0.6, with Inter (the site's face) everywhere. Under the site's 767px
  # breakpoint, where the PNG charts switch to their phone versions, the text
  # steps down to match theirs and the map gets shorter, since a narrow map
  # zoomed out to fit its width would otherwise leave empty country above and
  # below. singleton() writes these rules once however many maps a post has.
  css <- stringr::str_c(
    # Left-aligned like a chart's text, also inside a numbered figure, whose
    # Quarto div centres everything in it
    ".cwr-leaflet { margin: 1.5rem 0; text-align: left; }",
    ".cwr-leaflet-title { font-weight: 700; font-size: 1.15rem; line-height: 1.25; margin-bottom: 0.3rem; }",
    ".cwr-leaflet-subtitle { font-weight: 700; font-size: 0.85rem; line-height: 1.25; margin-bottom: 0.6rem; }",
    ".cwr-leaflet-caption { color: ", cowboysilver, "; font-size: 0.75rem; line-height: 1.4; margin-top: 0.5rem; }",
    # cwr_hover_box()'s corner box: the legend's own look (leaflet's "info"
    # class), with a width range so it does not jump about as the text changes
    ".cwr-leaflet .cwr-hover-box { font-size: 13px; line-height: 1.35; min-width: 150px; max-width: 260px; }",
    # ...and the tooltips whose text it shows stay hidden
    ".cwr-leaflet .cwr-hover-boxed .leaflet-tooltip { display: none; }",
    # A small table in a hover (a measure's two years and their change): no
    # lines, the numbers right-aligned under their years, the row names left,
    # and a note under it a little smaller and greyer. Its text is the box's
    # own size (font-size: inherit), the same as the lines above and below
    # it - Quarto's site-wide `table` rule would otherwise make it larger
    # (Greg, 2026-11-03)
    ".cwr-leaflet .cwr-hover-table { border-collapse: collapse; margin-top: 2px; font-size: inherit; }",
    ".cwr-leaflet .cwr-hover-table th, .cwr-leaflet .cwr-hover-table td { padding: 0 0 0 8px; text-align: right; white-space: nowrap; }",
    ".cwr-leaflet .cwr-hover-table th:first-child, .cwr-leaflet .cwr-hover-table td:first-child { padding-left: 0; text-align: left; }",
    ".cwr-leaflet .cwr-hover-table th { font-weight: 700; }",
    ".cwr-leaflet .cwr-hover-note { font-size: 0.85em; color: #666; margin-top: 2px; }",
    # A table and its note in one wrapper (.cwr-hover-figures) as wide as the
    # table: the note takes no width of its own (width 0) and then fills the
    # wrapper (min-width 100%), so it wraps at the table's right edge instead
    # of running past it
    ".cwr-leaflet .cwr-hover-figures { width: fit-content; }",
    ".cwr-leaflet .cwr-hover-figures .cwr-hover-note { width: 0; min-width: 100%; }",
    # cwr_map_key()'s key above a map (Greg, 2026-11-03): centred, its title
    # bold, a row of wide swatches with their labels under them and group
    # headings over them. Every group has a heading line (blank where it has
    # no heading), so the swatches line up across the groups; a group's width
    # is set in its own style, in proportion to its swatches
    ".cwr-map-key { max-width: 720px; margin: 0 auto 0.6rem; text-align: center; font-size: 0.75rem; line-height: 1.2; }",
    ".cwr-map-key-title { font-weight: 700; font-size: 0.85rem; margin-bottom: 0.35rem; }",
    # A map with no subtitle: the key keeps the subtitle's gap below the title
    # (0.6rem; the title's own 0.3rem margin collapses into this one)
    ".cwr-leaflet-title + .cwr-map-key { margin-top: 0.6rem; }",
    ".cwr-map-key-row { display: flex; flex-wrap: wrap; align-items: flex-start; gap: 2px; }",
    ".cwr-map-key-group { display: flex; flex-direction: column; min-width: 0; }",
    ".cwr-map-key-heading { margin-bottom: 3px; }",
    ".cwr-map-key-items { display: flex; gap: 2px; }",
    ".cwr-map-key-item { flex: 1 1 0; min-width: 0; display: flex; flex-direction: column; }",
    ".cwr-map-key-swatch { display: block; height: 14px; }",
    ".cwr-map-key-label { margin-top: 3px; }",
    # The class set apart (not built up), a swatch's width further along
    ".cwr-map-key-apart { margin-left: 16px; }",
    "@media (max-width: 767px) {",
    ".cwr-leaflet-title { font-size: 0.95rem; }",
    ".cwr-leaflet-subtitle { font-size: 0.75rem; }",
    ".cwr-leaflet-caption { font-size: 0.7rem; }",
    ".cwr-leaflet .leaflet { height: 440px !important; }",
    ".cwr-leaflet .legend { font-size: 11px; line-height: 15px; padding: 4px 6px; }",
    ".cwr-leaflet .legend i { width: 15px; height: 15px; }",
    ".cwr-leaflet .cwr-hover-box { font-size: 11px; line-height: 15px; padding: 4px 6px; min-width: 0; max-width: 210px; }",
    # The key's text steps down like the chart text; the class set apart moves
    # to a line of its own under the row, its label beside its swatch
    ".cwr-map-key { font-size: 0.65rem; }",
    ".cwr-map-key-title { font-size: 0.75rem; }",
    ".cwr-map-key-swatch { height: 12px; }",
    ".cwr-map-key-apart { flex: 0 0 100% !important; margin: 6px 0 0 0; }",
    ".cwr-map-key-apart .cwr-map-key-heading { display: none; }",
    ".cwr-map-key-apart .cwr-map-key-item { flex-direction: row; align-items: center; justify-content: center; }",
    ".cwr-map-key-apart .cwr-map-key-swatch { width: 40px; flex: none; }",
    ".cwr-map-key-apart .cwr-map-key-label { margin: 0 0 0 6px; }",
    "}",
    sep = "\n"
  )

  page <- htmltools::tagList(
    htmltools::singleton(htmltools::tags$style(htmltools::HTML(css))),
    htmltools::tags$div(
      class = "cwr-leaflet",
      role = "figure",
      `aria-label` = alt,
      htmltools::tags$div(class = "cwr-leaflet-title", htmltools::HTML(title)),
      if (!is.null(subtitle)) htmltools::tags$div(class = "cwr-leaflet-subtitle", htmltools::HTML(subtitle)),
      legend,
      map,
      htmltools::tags$div(class = "cwr-leaflet-caption", htmltools::HTML(caption_html))
    )
  )

  # Numbered: posts are, standing pages are not (cwr_numbered(), figures.R),
  # and a map with no id cannot be. Run in RStudio rather than rendered, the
  # map is returned as it is so the Viewer pane shows it (the same test as
  # cwr_figure()'s).
  drafting <- !isTRUE(getOption("knitr.in.progress")) ||
    isTRUE(getOption("rstudio.notebook.executing"))
  number <- !is.null(id) && (number %||% cwr_numbered())
  if (!number || drafting) return(page)

  # Its sources, for the "Detailed table sources" table (chart_helpers.R)
  cwr_log_caption(caption, id, part_of)

  # The same figure div as cwr_interactive(): renderTags() turns the map into
  # one HTML string plus the JavaScript files it needs; the HTML goes in a
  # ```{=html} block inside the #fig- div, and the files go to knitr through
  # `meta`, so leaflet's scripts still reach the page.
  rendered <- htmltools::renderTags(page)
  knitr::asis_output(
    paste0("::: {#", id, "}\n```{=html}\n", rendered$html, "\n```\n:::\n"),
    meta = rendered$dependencies
  )
}

# A map's key set out above it in one row, like a chart's legend, instead of
# leaflet's legend box in a corner of the map, where on a phone it covered the
# hover box (Greg, 2026-11-03). Pass it to cwr_leaflet()'s `legend`, which
# sets it between the subtitle and the map; cwr_leaflet()'s styles lay it out.
#
# `labels` are written under the swatches and `colours` fill them (hex codes,
# with the shading's opacity built in as two more digits, as adjustcolor()
# gives them, so a swatch looks as the shade does over a pale street).
# `groups` heads runs of swatches side by side ("Loss" over the reds); NA
# leaves a swatch with no heading. `apart` marks the classes that stand to one
# side, after a gap (a grey "Not built up"); on a phone they take a line of
# their own. Alternative: leaflet's addLegend(), a box in a map corner.
cwr_map_key <- function(title, labels, colours, groups = NA, apart = FALSE) {
  key <- tibble::tibble(label = labels, colour = colours, group = groups, apart = apart) |>
    # One block per run of the same heading (side-by-side NAs make one block)
    dplyr::mutate(block = dplyr::consecutive_id(.data$group, .data$apart))
  headed <- any(!is.na(groups))

  blocks <- key |>
    dplyr::group_split(.data$block) |>
    purrr::map(\(block) {
      htmltools::tags$div(
        class = paste("cwr-map-key-group", if (block$apart[1]) "cwr-map-key-apart"),
        # As wide as its share of the swatches
        style = stringr::str_glue("flex: {nrow(block)} 1 0;"),
        # A blank heading (a non-breaking space) holds the line where a group
        # has none, so every group's swatches start at the same height
        if (headed) htmltools::tags$div(class = "cwr-map-key-heading", dplyr::coalesce(block$group[1], " ")),
        htmltools::tags$div(
          class = "cwr-map-key-items",
          purrr::map2(block$label, block$colour, \(label, colour) {
            htmltools::tags$div(
              class = "cwr-map-key-item",
              htmltools::tags$span(class = "cwr-map-key-swatch", style = paste0("background: ", colour, ";")),
              htmltools::tags$span(class = "cwr-map-key-label", label)
            )
          })
        )
      )
    })

  htmltools::tags$div(
    class = "cwr-map-key",
    htmltools::tags$div(class = "cwr-map-key-title", title),
    htmltools::tags$div(class = "cwr-map-key-row", blocks)
  )
}

# A leaflet map's hover text, shown in a fixed box in one corner of the map
# instead of in a tooltip beside the pointer, which covers part of the very
# area being looked at. Add it as the last step of the map:
#
#   leaflet(...) |> addPolygons(label = ~hover, ...) |> cwr_hover_box()
#
# The shapes keep their `label =` as usual, and Leaflet still opens each
# label's tooltip when the pointer is over the shape (or a finger taps it, on
# a phone). A few lines of JavaScript listen for the map's "tooltip opened"
# and "tooltip closed" events, copy the tooltip's text into the box, and
# cwr_leaflet()'s styles hide the tooltip itself (the map's container gets
# the class "cwr-hover-boxed"). Listening on the map rather than on each
# shape matters: leaflet can add its shapes after this code runs, so shapes
# looked for at that moment may not be there yet. With nothing under the
# pointer the box shows `prompt`. `position` is the corner: "topleft" (the
# default) sets the box under the zoom buttons; keep it out of the legend's
# corner. `beside_zoom = TRUE` sets it beside the zoom buttons instead, on the
# same line (Leaflet stacks a corner's controls by giving each `clear: both`;
# the box drops that). Use cwr_leaflet() around the result as usual - it
# styles the box and hides the tooltips.
cwr_hover_box <- function(map, position = "topleft",
                          prompt = "Hover over or tap an area to see its figures",
                          beside_zoom = FALSE) {
  htmlwidgets::onRender(
    map,
    "function(el, x, data) {
      var map = this;
      L.DomUtil.addClass(map.getContainer(), 'cwr-hover-boxed');
      // The box: a Leaflet control in the chosen corner. Clicks and scrolls on
      // it stay in the box rather than reaching the map underneath
      var box = L.control({position: data.position});
      box.onAdd = function() {
        var div = L.DomUtil.create('div', 'info cwr-hover-box');
        div.innerHTML = data.prompt;
        // Beside the zoom buttons: float up next to them, not under them
        if (data.beside) { div.style.clear = 'none'; }
        L.DomEvent.disableClickPropagation(div);
        L.DomEvent.disableScrollPropagation(div);
        return div;
      };
      box.addTo(map);
      var div = box.getContainer();
      // A tooltip opening puts its text in the box; closing puts the prompt back
      map.on('tooltipopen', function(e) { div.innerHTML = e.tooltip.getContent(); });
      map.on('tooltipclose', function() { div.innerHTML = data.prompt; });
    }",
    data = list(position = position, prompt = prompt, beside = beside_zoom)
  )
}

# A leaflet map fitted to its area again whenever the map changes size, until
# the reader drags or zooms it (Greg, 2026-12-08). fitBounds() fits the area
# once, when the map is first drawn; a map drawn at a phone's width and then
# widened (a window made bigger, a phone turned on its side, a narrow window
# that crosses the site's 767 px breakpoint, where the map's height changes)
# keeps that first, smaller zoom, and the area ends up small in the middle of
# a large map. Add it as a step of the map, after fitBounds():
#
#   leaflet(...) |> ... |> fitBounds(...) |> cwr_refit_on_resize(frame)
#
# `bounds` is the same c(west, south, east, north) given to fitBounds(), in
# degrees, and `padding` the margin in pixels left between the area and the
# map's edges (give fitBounds() the same, options = list(padding = c(10, 10))).
# Leaflet fires a "resize" event each time the map's box changes size; the few
# lines of JavaScript below fit the bounds again then, with the map's own zoom
# steps (zoomSnap). Once the reader has dragged the map or zoomed it with the
# buttons, it stays where they put it.
cwr_refit_on_resize <- function(map, bounds, padding = 10) {
  htmlwidgets::onRender(
    map,
    "function(el, x, data) {
      var map = this;
      var area = L.latLngBounds([[data.s, data.w], [data.n, data.e]]);
      // moved: the reader has dragged or zoomed. fitting: the zoom under way
      // is this code's own, so it does not count as the reader's
      var moved = false, fitting = false;
      map.on('dragstart', function() { moved = true; });
      map.on('zoomstart', function() { if (!fitting) { moved = true; } });
      // A map in a tab that is not open yet has no size. Fitting the area
      // into no room (less, after the padding) gives an impossible zoom that
      // breaks the map for good, so until it has room it is given a plain
      // view on the area's centre instead (water-usage-aggregates, Figure 2b,
      // 2026-12-14)
      function tooSmall() {
        var size = map.getSize();
        return size.x <= 2 * data.padding || size.y <= 2 * data.padding;
      }
      function refit() {
        if (moved) { return; }
        fitting = true;
        if (tooSmall()) {
          map.setView(area.getCenter(), 10, {animate: false, reset: true});
        } else {
          map.fitBounds(area, {animate: false, padding: [data.padding, data.padding]});
        }
        fitting = false;
        // Tells cwr_grow_with_zoom(), if the map uses it, that this is the
        // new starting zoom
        map.fire('cwrfit');
      }
      map.on('resize', refit);
      // Leaflet checks its size when the window changes size, not when its
      // own box does - which is what happens when its tab is opened - so the
      // box is watched too, and the map told to check its size when it changes
      if (window.ResizeObserver) {
        new ResizeObserver(function() { map.invalidateSize({pan: false}); }).observe(el);
      }
      refit();
    }",
    data = list(w = bounds[1], s = bounds[2], e = bounds[3], n = bounds[4], padding = padding)
  )
}

# A leaflet map's circle markers (addCircleMarkers()) grown as the reader zooms
# in (Greg, 2026-12-08). Circle markers are sized in screen pixels, so without
# this a 3 px dot stays 3 px at every zoom and zooming in never makes it
# easier to see. Add it as a step of the map, after cwr_refit_on_resize() if
# the map uses that:
#
#   leaflet(...) |> addCircleMarkers(radius = ~radius, ...) |> cwr_grow_with_zoom()
#
# Every marker's radius is multiplied by the same factor, so their sizes stay
# in proportion: 2 ^ (rate x zoom levels in from the starting zoom). The
# default rate of 0.5 grows a radius by about 1.4 times a level, doubling it
# every two levels - slower than the ground, which doubles every level, so
# the large bubbles do not swamp the map close in. Zoomed out past the
# starting zoom, markers keep their starting size. The starting zoom is the
# zoom the map opens at, and again each time cwr_refit_on_resize() fits it.
# Alternative: addCircles(), sized in metres, which grow with the ground
# itself but vanish when zoomed out.
cwr_grow_with_zoom <- function(map, rate = 0.5) {
  htmlwidgets::onRender(
    map,
    "function(el, x, data) {
      var map = this;
      var start = map.getZoom();
      // Each circle marker's own radius is noted the first time it is
      // resized, so the factor always applies to the size it was drawn at.
      // (L.Circle, sized in metres, is a kind of CircleMarker and is skipped)
      function resize(factor) {
        map.eachLayer(function(layer) {
          if (layer instanceof L.CircleMarker && !(layer instanceof L.Circle)) {
            if (layer._cwrRadius === undefined) { layer._cwrRadius = layer.getRadius(); }
            layer.setRadius(layer._cwrRadius * factor);
          }
        });
      }
      map.on('zoomend', function() {
        resize(Math.pow(2, Math.max(0, map.getZoom() - start) * data.rate));
      });
      map.on('cwrfit', function() {
        start = map.getZoom();
        resize(1);
      });
    }",
    data = list(rate = rate)
  )
}

# Small areas that meet the district lines exactly (Greg, 2026-11-10, a stock
# method for every street map of small areas under district outlines).
#
# The census's small areas (dissemination areas, census tracts) and its
# districts come from separate boundary files, each thinned on its own, and a
# map often draws one census's areas under another census's district lines. So
# along a district line the areas' edges wander a few metres to a hundred
# either side of it: shading spills over the line here and stops short of it
# there, and a white area edge runs beside the grey district line. This makes
# the areas meet every district line exactly, in three steps:
#
#   1. Cut. Each area is cut along the district lines (st_intersection()), so
#      nothing reaches past a line, and nothing past the Region's outer edge -
#      the cut the population-since-1971 maps make at the cities' edge
#      (datasets/population-since-1971/R/02_clean_data.R).
#   2. Drop the spill. A piece that is only a thin strip of an area lying over
#      a line in the next district is dropped: thin means narrower on average
#      than `tolerance`, its area divided by half its perimeter (a strip w
#      wide and L long has area wL and a perimeter of about 2L). A census
#      tract that truly crosses a district line keeps its piece on the other
#      side, which is wide.
#   3. Fill the gaps. Inside each district, any thin strip that no area covers
#      - where an area stopped short of the line, or two neighbours' thinned
#      edges part - is added to the area it borders most (the one with most
#      ground within 2 m of it). Its outer edge is the district line itself,
#      so the area now ends exactly on the line.
#
# Each area's pieces are then joined again, one row per area as given.
#
#   areas       the small areas, an sf object in metres (cwr_map_crs)
#   outlines    the districts drawn over them, in the same projection
#   tolerance   the widest strip, in metres, treated as a boundary mismatch
#               rather than real ground: 50 is wider than the wandering
#               measured on the census-profile maps (most within 30 m), and
#               narrower than any real small area
#
# (Alternatives: sf::st_snap(), pulling the areas' corners onto the lines,
# which left about 40% of the census-profile maps' district lines without an
# area edge on them, since an edge between two corners still cuts across the
# line's bends; or drawing the district lines from the areas themselves,
# which fails where a census tract crosses a district line.)
cwr_fit_to_outlines <- function(areas, outlines, tolerance = 50) {
  # How wide a shape is on average: its area over half its perimeter
  mean_width <- \(shape) {
    as.numeric(sf::st_area(shape)) /
      (as.numeric(sf::st_length(sf::st_cast(sf::st_boundary(shape), "MULTILINESTRING"))) / 2)
  }
  # Polygon parts only, one row per polygon (a cut can leave a stray line or
  # point where two edges touch)
  polygons_of <- \(shapes) {
    shapes |>
      sf::st_collection_extract("POLYGON") |>
      sf::st_cast("MULTIPOLYGON") |>
      sf::st_cast("POLYGON") |>
      suppressWarnings()
  }

  districts <- outlines |>
    sf::st_geometry() |>
    sf::st_sf(.district = seq_along(sf::st_geometry(outlines)), geometry = _)
  areas <- dplyr::mutate(areas, .fit_id = dplyr::row_number())
  # One name for every shape column below ("geom" in a GeoPackage, "geometry"
  # elsewhere), so the strips bound to the pieces in step 3 land in the same
  # column rather than one of their own
  sf::st_geometry(areas) <- "geometry"

  # 1 and 2: cut along the district lines, then drop thin spill
  lines <- districts |> sf::st_geometry() |> sf::st_boundary() |> sf::st_union()
  pieces <- areas |>
    dplyr::select(".fit_id") |>
    sf::st_snap(lines, tolerance = tolerance) |>
    sf::st_make_valid() |>
    sf::st_intersection(districts) |>
    suppressWarnings() |>
    polygons_of()
  pieces$.width <- mean_width(sf::st_geometry(pieces))
  pieces <- pieces |>
    dplyr::filter(.width >= tolerance | dplyr::n() == 1, .by = ".fit_id") |>
    dplyr::select(".fit_id", ".district")

  # 3: the thin strips each district has left uncovered, each given to the
  # area it borders most within the same district
  gaps <- districts |>
    split(districts$.district) |>
    purrr::map(\(district) {
      covered <- pieces |> dplyr::filter(.district == district$.district) |> sf::st_union()
      uncovered <- sf::st_difference(sf::st_geometry(district), covered)
      # A district drawn whole, or covered without a gap, leaves nothing
      if (length(uncovered) == 0) return(NULL)
      sf::st_sf(.district = district$.district, geometry = uncovered)
    }) |>
    dplyr::bind_rows() |>
    polygons_of()
  gaps <- gaps[mean_width(sf::st_geometry(gaps)) < tolerance, ] |>
    dplyr::mutate(.gap = dplyr::row_number())
  if (nrow(gaps) > 0) {
    touching <- gaps |>
      sf::st_buffer(2) |>
      sf::st_intersection(dplyr::rename(pieces, .piece_district = ".district")) |>
      suppressWarnings() |>
      dplyr::filter(.district == .piece_district)
    touching$.shared <- as.numeric(sf::st_area(touching))
    owners <- touching |>
      sf::st_drop_geometry() |>
      dplyr::summarise(.shared = sum(.shared), .by = c(".gap", ".fit_id")) |>
      dplyr::slice_max(.shared, n = 1, by = ".gap", with_ties = FALSE)
    pieces <- dplyr::bind_rows(
      pieces,
      gaps |>
        dplyr::inner_join(owners, by = ".gap") |>
        dplyr::select(".fit_id", ".district")
    )
  }

  # One row per area again, its pieces joined
  shapes <- pieces |>
    dplyr::group_by(.fit_id) |>
    dplyr::summarise(.groups = "drop") |>
    sf::st_make_valid()
  areas |>
    sf::st_drop_geometry() |>
    dplyr::inner_join(shapes, by = ".fit_id") |>
    sf::st_as_sf() |>
    dplyr::select(-".fit_id")
}

# ---- Labels that sit well inside their shapes (cwr-charts rule 12a) ------------
# A map's labels - a district's name over a line or two of figures - placed by
# the house rule (Greg, 2026-12-14: "Words sufficient distance from borders and
# features, all text fits comfortable inside borders, line spacing
# consistent"):
#   - every line of every label lies wholly inside its own shape, clear of
#     every border and of anything else drawn with geom_sf() - an enclave, a
#     lake, a road, a point - by at least cwr_map_label_clearance times the
#     text size, measured from the letters' own ink on each version as drawn;
#   - the lines are a fixed distance apart, baseline to baseline
#     (cwr_map_line_pitch times the text size), whatever letters they hold;
#   - each label goes where it has the most room: the spot whose nearest border
#     or feature is furthest from its words;
#   - all the labels of a map are one size on each version: the largest of
#     cwr_map_text_scales at which every one of them fits. That is how the
#     welcome and commuting maps were sized by hand (0.55 and 0.72 of the
#     desktop size on the phone, where the three cities are narrow), which
#     Greg pointed to as the house map (2026-12-14). One label is never made
#     smaller than the others;
#   - the phone is placed first, since its words are largest against the map,
#     and the desktop keeps the phone's spot when it passes there too, so a
#     label is in the same place on both;
#   - a label that does not fit even at the smallest size still draws, at its
#     roomiest spot, and the render prints a WARNING naming it. That is a bug
#     to fix before handing over: the fixes, in order, are a bigger map (a
#     tighter frame, a taller phone version when the map is taller than wide),
#     shorter wording, then fewer lines.
# The words are never tilted and never nudged by hand. cwr_figure() and
# cwr_interactive() do the placing (cwr_fit_map_labels() below), so a chart
# only calls cwr_map_labels() and adds what it returns.

# Clear space between a label's letters and any border or feature, as a share
# of the text size (0.5: half the size, 1.75 mm at the desktop's 3.5 mm),
# every version. Change it here and nowhere else.
cwr_map_label_clearance <- 0.5
# The sizes tried for a map's labels, as shares of the size the chart gives,
# largest first: the desktop's, and the phone's from the house 0.8 down to the
# welcome map's 0.55. Below that the words are too small to read on a phone.
cwr_map_text_scales <- list(
  desktop = c(1, 0.9, 0.8),
  phone = c(0.8, 0.72, 0.64, 0.6, 0.55)
)

# The Region's seven districts, named, ready to map: one census's outlines
# (`boundaries`, a census_boundaries_csd table from the census-profile
# dataset, or any table with geo_uid and year), in cwr_map_crs, each a single
# outline with its lakes filled in. A simple border map shows borders and
# nothing else - no lakes, rivers or other features (Greg, 2026-12-14) - and
# the 2021 boundary files cut the larger reservoirs out of the land as holes
# (Laurel Creek in Waterloo, one in Woolwich), which draw as stray rings and
# leave no room for a label. The welcome and commuting maps never had them.
cwr_district_names <- tibble::tribble(
  ~geo_uid,  ~name,
  "3530004", "North Dumfries",
  "3530010", "Cambridge",
  "3530013", "Kitchener",
  "3530016", "Waterloo",
  "3530020", "Wilmot",
  "3530027", "Wellesley",
  "3530035", "Woolwich"
)
cwr_district_shapes <- function(boundaries, census_year = 2021) {
  # Each polygon's outer ring only: the holes inside it are lakes
  outer_ring <- function(geometry) {
    polygons <- if (inherits(geometry, "MULTIPOLYGON")) unclass(geometry) else list(unclass(geometry))
    sf::st_multipolygon(purrr::map(polygons, \(polygon) polygon[1]))
  }
  shapes <- boundaries |>
    dplyr::filter(year == census_year) |>
    sf::st_transform(cwr_map_crs) |>
    dplyr::inner_join(cwr_district_names, dplyr::join_by(geo_uid))
  sf::st_geometry(shapes) <- sf::st_sfc(purrr::map(sf::st_geometry(shapes), outer_ring), crs = cwr_map_crs)
  shapes |> dplyr::select(geo_uid, name)
}

# Baseline to baseline, as a multiple of the text size (ggplot2 sizes are mm)
cwr_map_line_pitch <- 1.3

# The layers for a map's labels: one text layer per line position, so each
# line can have its own colour (a name in blue over figures in silver).
#   shapes   an sf table of the shapes the labels go in, one row per label
#   labels   one per shape, its lines separated by "\n"; "" or NA for none
#   colours  one per line, top first; the last is used for any further lines
#   shape_colours  instead, one per shape, for every line of its label: the
#            white or black a shaded map's fill needs (cwr_text_on_fill());
#            add scale_colour_identity() to the plot with it
#   size     the text size, the same for every line so the spacing is even
#   halo     TRUE on an unfilled map (cwr_label()); FALSE on a shaded one,
#            where the fill is the words' background (geom_text(), rule 3e)
# Add the result to the plot with `+`, like a layer. The map must be drawn in
# cwr_map_crs. The x and y it starts with are only a first guess (each shape's
# point on surface): the real places are worked out as each version is drawn.
cwr_map_labels <- function(shapes, labels, colours = "grey30", shape_colours = NULL,
                           size = label_size, halo = TRUE) {
  shapes <- sf::st_transform(shapes, cwr_map_crs)
  geometry <- sf::st_geometry(shapes)
  guess <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(geometry)))
  rows <- purrr::imap(labels, \(label, i) {
    if (is.na(label) || label == "") return(NULL)
    lines <- stringr::str_split_1(label, "\n")
    tibble::tibble(
      cwr_map_id = i,
      line = seq_along(lines),
      text = lines,
      x = guess[i, 1],
      y = guess[i, 2],
      # Each row carries its whole label and its shape, so a layer drawing
      # only some of the lines can still place them with the others
      cwr_map_place = list(list(shape = geometry[i], lines = lines, size = size)),
      colour = if (is.null(shape_colours)) NA_character_ else shape_colours[i]
    )
  }) |>
    purrr::list_rbind()
  colour_of_line <- \(k) colours[pmin(k, length(colours))]
  text_layer <- if (halo) cwr_label else ggplot2::geom_text
  purrr::map(sort(unique(rows$line)), \(k) {
    # The baseline on y (vjust = 0), so lines are spaced baseline to baseline
    if (is.null(shape_colours)) {
      text_layer(data = dplyr::filter(rows, line == k), ggplot2::aes(x, y, label = text),
                 colour = colour_of_line(k), size = size, hjust = 0.5, vjust = 0, inherit.aes = FALSE)
    } else {
      text_layer(data = dplyr::filter(rows, line == k), ggplot2::aes(x, y, label = text, colour = colour),
                 size = size, hjust = 0.5, vjust = 0, inherit.aes = FALSE)
    }
  })
}

# TRUE for a plot with labels from cwr_map_labels()
cwr_has_map_labels <- function(plot) {
  purrr::some(plot$layers, \(layer) is.data.frame(layer$data) && "cwr_map_place" %in% names(layer$data))
}

# The size of each line of text as drawn, in mm: its width and how far its ink
# reaches above (ascent) and below (descent) the baseline. Measured with grid
# in a throwaway ragg device, as cwr_text_mm() (chart_helpers.R) measures
# widths, in the font cwr_label() draws (theme_cwr.R sets it).
cwr_text_box_mm <- function(text, size) {
  family <- shadowtext::GeomShadowText$default_aes$family %||% ""
  previous_device <- grDevices::dev.cur()
  file <- tempfile(fileext = ".png")
  ragg::agg_png(file, width = 1, height = 1, units = "in", res = 72)
  on.exit({
    grDevices::dev.off()
    if (previous_device > 1) grDevices::dev.set(previous_device)
    unlink(file)
  })
  purrr::map(text, \(line) {
    grob <- grid::textGrob(line, gp = grid::gpar(fontfamily = family, fontsize = size * ggplot2::.pt))
    tibble::tibble(
      width = grid::convertWidth(grid::grobWidth(grob), "mm", valueOnly = TRUE),
      ascent = grid::convertHeight(grid::grobAscent(grob), "mm", valueOnly = TRUE),
      descent = grid::convertHeight(grid::grobDescent(grob), "mm", valueOnly = TRUE)
    )
  }) |>
    purrr::list_rbind()
}

# How many metres of the map one mm of page holds on one drawing: the panel is
# drawn at the version's real size, as cwr_measure_panel() (figures.R) does,
# and its width compared with the stretch of map it shows (coord_sf() keeps
# the two directions in step, so one number serves both).
cwr_map_metres_per_mm <- function(plot, width, height, dpi) {
  built <- ggplot2::ggplot_build(plot)
  x_range <- built$layout$panel_params[[1]]$x_range
  previous_device <- grDevices::dev.cur()
  file <- tempfile(fileext = ".png")
  ragg::agg_png(file, width = width, height = height, units = "in", res = dpi)
  on.exit({
    grDevices::dev.off()
    if (previous_device > 1) grDevices::dev.set(previous_device)
    unlink(file)
  })
  table <- ggplot2::ggplotGrob(plot)
  grid::grid.newpage()
  grid::grid.draw(table)
  cell <- table$layout |> dplyr::filter(stringr::str_starts(name, "panel")) |> dplyr::slice(1)
  grid::downViewport("layout")
  grid::pushViewport(grid::viewport(layout.pos.row = cell$t, layout.pos.col = cell$l))
  width_mm <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  grid::upViewport(0)
  diff(x_range) / width_mm
}

# Everything a label must keep clear of: every shape's border and every line
# and point drawn with geom_sf(), in metres (cwr_map_crs).
cwr_map_obstacles <- function(plot) {
  pieces <- purrr::map(plot$layers, \(layer) {
    if (!inherits(layer$geom, "GeomSf")) return(NULL)
    data <- if (inherits(layer$data, "sf")) layer$data else if (inherits(plot$data, "sf")) plot$data else NULL
    if (is.null(data)) return(NULL)
    geometry <- sf::st_geometry(sf::st_transform(data, cwr_map_crs))
    polygons <- sf::st_is(geometry, c("POLYGON", "MULTIPOLYGON"))
    c(
      sf::st_cast(sf::st_boundary(geometry[polygons]), "MULTILINESTRING"),
      geometry[!polygons]
    )
  }) |>
    purrr::compact()
  if (length(pieces) == 0) return(NULL)
  sf::st_union(do.call(c, pieces))
}

# One label's best spot on one drawing, `metres_per_mm` and `size` (the text
# size drawn there) from that drawing. Returns the label's centre, its
# clearance in mm (from its letters to the nearest border or feature;
# negative if a letter is outside its shape) and each line's baseline offset
# in metres from the centre. `try`, a spot from another version, is measured
# instead of searched for.
cwr_map_label_spot <- function(place, obstacles, metres_per_mm, size, try = NULL) {
  boxes <- cwr_text_box_mm(place$lines, size)
  n <- nrow(boxes)
  baseline <- -(seq_len(n) - 1) * cwr_map_line_pitch * size
  top <- baseline[1] + boxes$ascent[1]
  bottom <- baseline[n] - boxes$descent[n]
  # Each line's baseline from the label's centre, in metres
  baseline_m <- (baseline - (top + bottom) / 2) * metres_per_mm
  line_box <- \(k, cx, cy) {
    x0 <- cx - boxes$width[k] / 2 * metres_per_mm
    x1 <- cx + boxes$width[k] / 2 * metres_per_mm
    y0 <- cy + baseline_m[k] - boxes$descent[k] * metres_per_mm
    y1 <- cy + baseline_m[k] + boxes$ascent[k] * metres_per_mm
    sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
  }
  measure <- function(xy) {
    words <- sf::st_sfc(
      purrr::map(seq_len(nrow(xy)), \(i) sf::st_multipolygon(purrr::map(seq_len(n), \(k) list(line_box(k, xy[i, 1], xy[i, 2])[[1]])))),
      crs = cwr_map_crs
    )
    distance <- as.numeric(sf::st_distance(words, obstacles))
    inside <- sf::st_within(words, place$shape, sparse = FALSE)[, 1]
    dplyr::if_else(inside, distance, -distance) / metres_per_mm
  }
  if (!is.null(try)) {
    return(list(x = try$x, y = try$y, clearance = measure(cbind(try$x, try$y)), baseline_m = baseline_m))
  }

  # Candidate centres every half mm of page across the shape. A centre nearer
  # a border than half the label's height plus the clearance cannot hold it,
  # so only the others are measured in full - or, if none is that far in, the
  # roomiest few hundred, to find the least bad spot.
  candidates <- sf::st_make_grid(place$shape, cellsize = 0.5 * metres_per_mm, what = "centers")
  candidates <- candidates[lengths(sf::st_intersects(candidates, place$shape)) > 0]
  centre_room <- as.numeric(sf::st_distance(candidates, obstacles)) / metres_per_mm
  keep <- which(centre_room >= (top - bottom) / 2 + cwr_map_label_clearance * size)
  if (length(keep) == 0) keep <- order(centre_room, decreasing = TRUE)[seq_len(min(300, length(candidates)))]
  xy <- sf::st_coordinates(candidates[keep])
  clearance <- measure(xy)
  # Where every spot touches a border, the one whose centre is furthest in
  best <- if (max(clearance) > 0) which.max(clearance) else which.max(centre_room[keep])
  list(x = xy[best, 1], y = xy[best, 2], clearance = clearance[best], baseline_m = baseline_m)
}

# Places every cwr_map_labels() layer of a map on each version, as
# cwr_fit_line_labels() (figures.R) places line names: returns desktop(),
# phone() and restore(), which set the layers' data and text size for the
# drawing about to be saved and put them back. Called by cwr_figure() and
# cwr_interactive(); the text size it sets replaces the phone_text_scale
# shrinking those apply to other text.
cwr_fit_map_labels <- function(desktop_plot, phone_plot, width, height,
                               phone_width, phone_height, dpi = 288, id = "") {
  layers <- purrr::keep(desktop_plot$layers, \(layer) is.data.frame(layer$data) && "cwr_map_place" %in% names(layer$data))
  nothing <- \() invisible(NULL)
  if (length(layers) == 0) return(list(desktop = nothing, phone = nothing, restore = nothing))
  originals <- purrr::map(layers, \(layer) layer$data)
  original_sizes <- purrr::map(layers, \(layer) layer$aes_params$size)
  set_layers <- function(datas, sizes) {
    purrr::walk2(layers, datas, \(layer, d) layer$data <- d)
    purrr::walk2(layers, sizes, \(layer, s) layer$aes_params$size <- s)
  }

  obstacles <- cwr_map_obstacles(desktop_plot)
  metres_per_mm <- list(
    desktop = cwr_map_metres_per_mm(desktop_plot, width, height, dpi),
    phone = cwr_map_metres_per_mm(phone_plot, phone_width, phone_height, dpi)
  )

  # One entry per label, from whichever layer's rows carry it
  labels <- purrr::map(originals, \(d) dplyr::distinct(d, cwr_map_id, .keep_all = TRUE)) |>
    purrr::list_rbind() |>
    dplyr::distinct(cwr_map_id, .keep_all = TRUE)
  places <- labels$cwr_map_place
  fits <- \(spot, size) spot$clearance >= cwr_map_label_clearance * size

  # Every label at one size: the largest in the ladder at which all fit, or
  # the smallest, with a warning for each that does not. `keep`, the phone's
  # spots, is tried first on the desktop so labels stay where they were.
  place_all <- function(version, keep = NULL) {
    for (scale in cwr_map_text_scales[[version]]) {
      spots <- purrr::imap(places, \(place, i) {
        size <- place$size * scale
        if (!is.null(keep)) {
          tried <- cwr_map_label_spot(place, obstacles, metres_per_mm[[version]], size, try = keep$spots[[i]])
          if (fits(tried, size)) return(tried)
        }
        cwr_map_label_spot(place, obstacles, metres_per_mm[[version]], size)
      })
      sizes <- purrr::map_dbl(places, "size") * scale
      ok <- purrr::map2_lgl(spots, sizes, fits)
      if (all(ok)) break
    }
    purrr::walk(which(!ok), \(i) message(stringr::str_glue(
      "WARNING - {id}: the label \"{stringr::str_flatten(places[[i]]$lines, ' / ')}\" does not fit ",
      "inside its shape clear of every border and feature on the {version} version, even at ",
      "{scale} of its size ({round(spots[[i]]$clearance, 1)} mm clear, ",
      "{round(cwr_map_label_clearance * sizes[i], 1)} needed). Fixes, in order: a bigger map, ",
      "shorter wording, fewer lines (cwr-charts rule 12a)."
    )))
    list(spots = spots, scale = scale)
  }
  phone <- place_all("phone")
  desktop <- place_all("desktop", keep = phone)

  placed <- function(fit) {
    datas <- purrr::map(originals, \(d) {
      spot <- fit$spots[match(d$cwr_map_id, labels$cwr_map_id)]
      d |>
        dplyr::mutate(
          x = purrr::map_dbl(spot, "x"),
          y = purrr::map2_dbl(spot, line, \(s, k) s$y + s$baseline_m[k])
        )
    })
    sizes <- purrr::map(original_sizes, \(s) s * fit$scale)
    \() set_layers(datas, sizes)
  }
  list(
    desktop = placed(desktop),
    phone = placed(phone),
    restore = \() set_layers(originals, original_sizes)
  )
}
