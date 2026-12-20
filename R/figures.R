# figures.R
# ---------------------------------------------------------------------------
# cwr_figure(): how a finished chart reaches the page. It saves each chart
# twice, at desktop and phone width, and writes the <picture> element that
# shows the right one; the helpers above it work out how deep a chart has to be
# for its rows, wrap long category names, and shrink text for the phone.
#
# Sourced by R/theme_cwr.R, which every post sources in turn - so a post never
# names this file. Split out of theme_cwr.R on 2026-09-26, unchanged.
# ---------------------------------------------------------------------------

# ---- 6. Responsive figures ------------------------------------------------
# How deep one category row is drawn, in inches: the bar plus the gap below it.
# Taken from the income chart (now in the households-and-income post), the one
# that read best: a bar of the standard width = 0.7 is then about a quarter of
# an inch thick, deep enough to hold a direct label with room around it. The phone value is smaller by the
# same factor cwr_figure() shrinks label text by there (phone_text_scale), so a
# label fills its bar the same way on both.
cwr_row_height <- 0.37
cwr_phone_row_height <- 0.30

# Category names wrap at this many characters (Greg, 2026-09-18). On a phone,
# 15 - the length of "Crime in Canada", the longest one-line label that left a
# phone dot chart enough room. On a desktop, 30: the image is twice as wide,
# and a name of up to 30 characters takes about a third of it, which leaves the
# plot most of the page. A narrower label column is a wider plot. A row whose
# name wraps needs more depth, or the second line runs into the next name
# (style rule 8), so a chart with any wrapped name draws its rows this deep.
cwr_label_width <- 30
cwr_phone_label_width <- 15
cwr_wrapped_row_height <- 0.45
cwr_phone_wrapped_row_height <- 0.45
# Those depths hold a two-line name. Each line past two adds the height of one
# line of axis text (15 pt x 0.8, set solid, is about 0.17 in), so a long name
# that wraps to three or four lines on a phone does not run into the next.
cwr_wrapped_line_height <- 0.17

# Row depth for a chart whose longest name runs to `lines` lines
cwr_wrapped_depth <- function(lines, two_line_depth) {
  two_line_depth + max(lines - 2, 0) * cwr_wrapped_line_height
}

# Wrap a chart's category names (the discrete y axis) at `width`
# characters, breaking only between words, with cwr_wrap(). It wraps whatever
# the chart's own y scale would print - its labeller, a named vector, or the
# categories themselves - so charts need do nothing. A name already broken with
# <br> is joined up and re-wrapped at this width, and a bold name (**Region**)
# is bolded line by line so the markdown still closes on each line. Names
# carrying other HTML are left alone.
#
# Returns the plot, with a replacement y scale when anything wrapped, and the
# most lines any name now runs to.
cwr_wrap_category_labels <- function(plot, width = cwr_label_width) {
  y_scale <- plot$scales$get_scales("y")
  built <- ggplot_build(plot)
  built_y <- built$layout$panel_scales_y[[1]]
  if (is.null(built_y) || !built_y$is_discrete() || !is.finite(width)) {
    return(list(plot = plot, lines = 1))
  }

  # What the chart's scale prints for a set of categories, before wrapping
  original_labels <- if (is.null(y_scale)) waiver() else y_scale$labels
  print_labels <- function(breaks) {
    if (inherits(original_labels, "waiver")) return(as.character(breaks))
    if (is.function(original_labels)) return(as.character(original_labels(breaks)))
    if (!is.null(names(original_labels))) {
      return(coalesce(unname(original_labels[as.character(breaks)]), as.character(breaks)))
    }
    as.character(original_labels)
  }

  wrap_one <- function(label) {
    plain <- str_replace_all(label, "<br>", " ")
    bold <- str_detect(plain, "^\\*\\*.*\\*\\*$")
    plain <- str_remove_all(plain, "^\\*\\*|\\*\\*$")
    # Other markup cannot be split safely, so it is left as the chart set it
    if (str_detect(plain, "<|\\*")) return(label)
    if (str_length(plain) <= width) return(label)
    lines <- str_split_1(str_wrap(plain, width = width), "\n")
    if (bold) lines <- paste0("**", lines, "**")
    paste(lines, collapse = "<br>")
  }
  wrap_labels <- function(breaks) map_chr(print_labels(breaks), wrap_one)

  # Did any name on the chart need wrapping? Checked against every panel's
  # categories, since free-scale facets each have their own.
  all_breaks <- built$layout$panel_scales_y |>
    map(\(scale) scale$get_breaks()) |>
    unlist() |>
    unique()

  # A word is never split, so the label column can never be narrower than the
  # longest single word. Wrapping names to less than that narrows nothing and
  # only deepens every row: on the commuting post, "Blandford-Blenheim" (18
  # characters, one word) would have kept the column as wide as before while
  # "Centre Wellington" broke onto two lines. So the width rises to the longest
  # word when that is longer.
  longest_word <- print_labels(all_breaks) |>
    str_replace_all("<br>", " ") |>
    str_remove_all("\\*\\*") |>
    str_split("\\s+") |>
    unlist() |>
    str_length() |>
    max()
  width <- max(width, longest_word)
  before <- print_labels(all_breaks)
  after <- wrap_labels(all_breaks)
  # The most lines any name runs to, whether wrapped here or already
  # broken by the chart itself, since either needs the deeper row
  lines <- max(str_count(after, "<br>")) + 1
  if (identical(before, after)) return(list(plot = plot, lines = lines))

  # Replace the chart's y scale with a copy that wraps what it would print,
  # keeping everything else about it (limits, position, expansion)
  new_scale <- if (is.null(y_scale)) scale_y_discrete() else y_scale$clone()
  new_scale$labels <- wrap_labels
  list(plot = suppressMessages(plot + new_scale), lines = lines)
}

# The height a chart must be drawn at for its category rows to come out
# `row_height` inches deep, or NULL if its y axis is not categories.
#
# Everything in a ggplot except the panels - title, subtitle, panel headings,
# legend, caption, margins - has a fixed height once the width is known, and
# the panels share whatever is left. So the chart is drawn once, off screen, at
# a trial height; the panels are measured; what is not panel is the fixed part.
# The panels then need, per row of panels, the number of rows their y axis
# spans - including the expansion above and below the outer bars, so a chart
# that asks for extra room above its top bar gets it - times `row_height`.
#
# Measuring a real drawing, rather than adding up the parts, is on purpose:
# wrapped titles and captions only know their height once they know their
# width, and the drawing is the one place that is certain.
cwr_fit_height <- function(plot, width, row_height, dpi) {
  built <- ggplot_build(plot)
  y_scale <- built$layout$panel_scales_y[[1]]
  if (is.null(y_scale) || !y_scale$is_discrete()) return(NULL)

  # Each panel's y range is in row units: a discrete scale puts its categories
  # at 1, 2, 3 ..., and the range adds the expansion either side. Panels in the
  # same row of a facet share a height, so each row of panels needs as much as
  # its tallest.
  rows_needed <- tibble(
    facet_row = built$layout$layout$ROW,
    span = map_dbl(built$layout$panel_params, \(params) diff(params$y.range))
  ) |>
    summarise(span = max(span), .by = facet_row) |>
    pull(span) |>
    sum()

  # Draw at a trial height into a throwaway PNG device of the real width and
  # resolution, so text is measured exactly as ggsave() will measure it.
  # Closing a device makes R switch to the next one in its list, which need not
  # be the one that was in use - RStudio's Plots pane while drafting, say - so
  # the one in use is noted first and switched back to afterwards.
  trial_height <- 20
  trial_file <- tempfile(fileext = ".png")
  previous_device <- dev.cur()
  ragg::agg_png(trial_file, width = width, height = trial_height,
                units = "in", res = dpi)
  on.exit({
    dev.off()
    if (previous_device > 1) dev.set(previous_device)
    unlink(trial_file)
  }, add = TRUE)
  table <- ggplotGrob(plot)
  grid.newpage()
  grid.draw(table)

  # A ggplot is drawn as a table (a gtable) whose cells are laid out in a
  # viewport called "layout". Stepping into one panel's row of that table and
  # asking how tall it is ("1 npc", the full height of where we are) gives the
  # height the panels in that row were actually drawn at.
  panel_cells <- table$layout |>
    filter(str_starts(name, "panel")) |>
    distinct(t, .keep_all = TRUE)
  downViewport("layout")
  panel_height <- map2_dbl(panel_cells$t, panel_cells$l, function(row, col) {
    pushViewport(viewport(layout.pos.row = row, layout.pos.col = col))
    on.exit(popViewport())
    convertHeight(unit(1, "npc"), "in", valueOnly = TRUE)
  }) |>
    sum()

  fixed_height <- trial_height - panel_height
  round(fixed_height + rows_needed * row_height, 2)
}

# The height, in inches, of a chart's plot area when it is drawn `height`
# inches tall: from the top of its top panel to the bottom of its bottom one,
# so a chart with a panel for each place counts its panels, and the headings
# and gaps between them, together. Measured on a real drawing, as
# cwr_fit_height() measures, since titles and notes wrap to the width.
# `one_panel = TRUE` measures the first panel alone instead.
cwr_plot_area_height <- function(plot, width, height, dpi, one_panel = FALSE) {
  trial_file <- tempfile(fileext = ".png")
  previous_device <- dev.cur()
  ragg::agg_png(trial_file, width = width, height = height, units = "in", res = dpi)
  on.exit({
    dev.off()
    if (previous_device > 1) dev.set(previous_device)
    unlink(trial_file)
  }, add = TRUE)
  table <- ggplotGrob(plot)
  grid.newpage()
  grid.draw(table)

  panel_cells <- table$layout |> filter(str_starts(name, "panel"))
  if (one_panel) panel_cells <- panel_cells |> slice_min(t, n = 1, with_ties = FALSE)
  downViewport("layout")
  pushViewport(viewport(layout.pos.row = min(panel_cells$t):max(panel_cells$b),
                        layout.pos.col = min(panel_cells$l)))
  on.exit(popViewport(), add = TRUE, after = FALSE)
  convertHeight(unit(1, "npc"), "in", valueOnly = TRUE)
}

# ---- A plot area never squeezed by its text ------------------------------------
# A chart drawn at a fixed height (a line chart, a map, a chart of panels) gives
# its plot area whatever its title, subtitle, legend and notes leave, so a long
# note used to shrink the chart itself (Greg, 2026-10-06: "I don't want plot
# areas to shrink because of the notes"). Its plot area - all its panels
# together, from the top of the first to the bottom of the last - is now never
# less than these, in inches; cwr_hold_plot_area() makes the image taller by
# whatever the text took below them. A chart whose data need more asks for it
# with a larger `height` / `phone_height`, which only ever adds to the plot
# area. Set from the post where the rule began: the index charts, drawn 5 in
# tall with two lines of notes, have plot areas of 2.6 to 2.9 in on the
# desktop and 3.6 to 4 in on the phone; the most squeezed had 1.7 and 1.1.
cwr_min_plot_area <- 2.6
cwr_phone_min_plot_area <- 3.0

# The height to draw a chart at so its plot area is at least `minimum` inches.
# Left as it is: a chart whose y axis is categories (its height comes from its
# rows, which no text can squeeze), and one with a fixed shape (a map, or
# coord_fixed()), whose plot area a taller image would not make taller. The
# text above and below the plot area keeps its height whatever the image's
# height, so adding the shortfall to the image adds it to the plot area.
# `per_panel`, given on the phone, is the least height of each panel when there
# are several rows of them (cwr_phone_min_panel below): the rows share the
# added height equally, so a panel short by d needs d times the rows.
cwr_hold_plot_area <- function(plot, width, height, minimum, dpi = 288, per_panel = 0) {
  built <- ggplot_build(plot)
  y_scale <- built$layout$panel_scales_y[[1]]
  if (!is.null(y_scale) && y_scale$is_discrete()) return(height)
  if (!plot$coordinates$is_free() || !is.null(plot$theme$aspect.ratio)) return(height)
  area <- cwr_plot_area_height(plot, width, height, dpi)
  needed <- minimum - area
  rows <- max(built$layout$layout$ROW)
  if (per_panel > 0 && rows > 1) {
    panel <- cwr_plot_area_height(plot, width, height, dpi, one_panel = TRUE)
    needed <- max(needed, rows * (per_panel - panel))
  }
  if (needed <= 0) height else round(height + needed, 2)
}

# ---- Phone panels in one column ------------------------------------------------
# On a phone, a chart of panels always puts them in a single column, one under
# the other (Greg, 2026-11-18, a stock rule: two bar panels side by side left
# each half of a 4.2 in phone, with years squeezed to '22, '23). The desktop
# keeps whatever layout the chart asks for. cwr_figure() and cwr_interactive()
# do it to every phone version, after the chart's own `phone` pieces, so a chunk
# sets nothing - and a phone piece cannot put panels back side by side.
#
# Only facet_wrap() is handled: it is the only facet the site uses. A
# facet_grid() with more than one column is left alone, with a warning at render
# time, so it is noticed and rewritten as facet_wrap() when one first appears.
# (Alternative not taken: turning a grid's columns into rows, which puts the
# panel headings on the right, turned on their side - against rule 3h.)
cwr_phone_one_column <- function(plot, id = "") {
  facet <- plot$facet
  if (inherits(facet, "FacetWrap")) {
    if (identical(facet$params$ncol, 1)) return(plot)
    # A copy of the facet with one column and as many rows as it needs; ggproto
    # objects are environments, so the plot's own facet (shared with the
    # desktop version) is not touched
    one_column <- ggproto(NULL, facet)
    one_column$params <- modifyList(facet$params, list(ncol = 1), keep.null = TRUE)
    one_column$params$nrow <- NULL
    plot$facet <- one_column
  } else if (inherits(facet, "FacetGrid") && length(facet$params$cols) > 0 &&
             # A grid whose panels are sized to their bars (space = "free_x") is
             # one series split in two, meant to stay side by side, so it passes
             # without the warning (wrhn-financial-health-part1, 2026-11-28)
             !isTRUE(facet$params$space_free$x)) {
    message("WARNING - ", id, ": facet_grid() panels stay side by side on the phone; ",
            "use facet_wrap() so cwr_figure() can put them in one column.")
  }
  plot
}

# Panels stacked one under the other on a phone are each at least this tall, in
# inches (about the 2 in per panel of the stacked line panels on fig-age-mix,
# 2026-10-03), so a chart of two or three panels is not squeezed into the
# height of a single one. cwr_hold_plot_area(per_panel = ) makes the image
# taller where they would be shorter.
cwr_phone_min_panel <- 2.0

# ---- A boxed column's heading on the phone ----------------------------------------
# On a phone, the heading of a boxed second column ("% of permitted") moves from
# its place above the column to the bottom row, on one line, just left of that
# row's box (Greg, 2026-12-18, a stock rule). Above the column it needs room
# beside the last x axis number, which on a 4.2 in phone took about 0.4 of the
# axis in extra right-hand room; on the bottom row it needs none, so the axis
# runs wider. The bottom row of a ranked chart holds its smallest value, so the
# space left of its box is empty. The desktop keeps the heading above the
# column (rule 4a).
#
# cwr_figure() does it to every phone version, so a chunk sets nothing. A
# heading is a label layer drawn at x = Inf and y = Inf (annotate(), or a
# geom_label() with aes(x = Inf, y = Inf), as the five boxed-column templates
# draw it); the column is a label layer at x = Inf on the rows. On panels, the
# heading moves to the bottom row of the panel it was in. Its gap from the box
# is set in millimetres on the page, from the two boxes' measured widths, so it
# holds whatever the axis: hjust above 1 moves a label left of its anchor by
# that share of its own box.
cwr_column_heading_gap <- 1.5   # mm between the heading and the bottom box

cwr_phone_column_heading <- function(plot, text_scale) {
  is_label <- map_lgl(plot$layers, \(layer) inherits(layer$geom, "GeomLabel"))
  if (sum(is_label) < 2) return(plot)

  built <- ggplot_build(plot)
  at_inf <- \(v) length(v) > 0 && all(is.infinite(v) & v > 0)
  label_layers <- which(is_label)
  headings <- keep(label_layers, \(i) at_inf(built$data[[i]]$x) && at_inf(built$data[[i]]$y))
  columns <- keep(label_layers, \(i) at_inf(built$data[[i]]$x) && any(is.finite(built$data[[i]]$y)))
  if (length(headings) == 0 || length(columns) == 0) return(plot)

  # A box is its text plus label.padding either side; padding given in lines
  # is that many times the font size (measured on a drawn box, 2026-12-18)
  box_mm <- function(layer, text) {
    size <- (layer$aes_params$size %||% GeomLabel$default_aes$size) * text_scale
    padding <- layer$geom_params$label.padding %||% unit(0.25, "lines")
    padding_mm <- if (grid::unitType(padding)[1] == "lines") {
      as.numeric(padding)[1] * size * .pt * 25.4 / 72
    } else {
      grid::convertWidth(padding[1], "mm", valueOnly = TRUE)
    }
    cwr_text_mm(text, size) + 2 * padding_mm
  }

  # The bottom row's box in each panel
  column_layer <- plot$layers[[columns[1]]]
  bottom <- built$data[[columns[1]]] |>
    filter(is.finite(y)) |>
    slice_min(y, by = PANEL, with_ties = FALSE) |>
    select(PANEL, y, box_label = label)

  # The facet columns, so a heading stays in its own panel
  layout <- built$layout$layout
  facet_columns <- setdiff(names(layout), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y"))

  for (i in headings) {
    old <- plot$layers[[i]]
    heading <- built$data[[i]] |>
      distinct(PANEL, label) |>
      inner_join(bottom, by = "PANEL") |>
      mutate(label = str_squish(str_replace_all(label, "\n", " ")))
    if (nrow(heading) == 0) next
    heading_box <- box_mm(old, heading$label)
    bottom_box <- box_mm(column_layer, heading$box_label)

    new_data <- layout[match(heading$PANEL, layout$PANEL), facet_columns, drop = FALSE] |>
      as_tibble() |>
      mutate(
        x = Inf,
        y = heading$y,
        label = heading$label,
        hjust = 1 + (bottom_box + cwr_column_heading_gap) / heading_box
      )

    # A copy of the layer, so the desktop plot's own (shared, ggproto objects
    # being environments) is not touched; its look - size, fill, colour,
    # padding - carries over
    moved <- ggproto(NULL, old)
    moved$data <- new_data
    moved$mapping <- aes(x = x, y = y, label = label, hjust = hjust)
    moved$aes_params <- old$aes_params[setdiff(names(old$aes_params), c("x", "y", "label", "hjust", "vjust"))]
    moved$aes_params$vjust <- 0.5
    moved$inherit.aes <- FALSE
    plot$layers[[i]] <- moved
  }
  plot
}

# ---- Panel headings the same distance above their top gridlines ----------------
# On a chart of panels each with its own y scale, every heading sits the same
# distance above its panel's top gridline (Greg, 2026-10-06: "I'd like it to be
# more like the third panel for all of them, in all facet charts"). The
# headings are all the same distance from their panels' top edges, but the top
# gridline falls a different way below each edge - on the charts whose panels
# share a multiple of a base year (panel_tops() in the North Dumfries posts)
# North Dumfries' 15 sat at the edge and Ontario's 20 a fifth of the panel
# below it - so the space from heading to gridline varied.
#
# The panels' ranges are left alone (equal slopes stay equal): instead each
# heading is lifted, by a row of space added between it and its panel, until
# its gap matches the panel with the most room above its top gridline. The
# image is made taller by the same amount, so every panel keeps the size it was
# measured at and the line names placed against it stay where they belong.
# Returns the table to save (a gtable) and its height, or the plot and height
# unchanged when there is nothing to even out: one panel, panels sharing a y
# scale (their gaps are equal already), or headings not above the panels.
# (Alternative not taken: raise each panel's top to a fixed share above its
# top gridline, which breaks equal slopes on the panel_tops() charts.)
cwr_even_heading_gaps <- function(plot, width, height, dpi) {
  unchanged <- list(plot = plot, height = height)
  if (!inherits(plot, "ggplot") || !isTRUE(plot$facet$params$free$y)) return(unchanged)
  built <- ggplot_build(plot)
  panels <- built$layout$panel_params
  if (length(panels) < 2) return(unchanged)

  # Each panel's room above its top gridline, as a share of its height
  headroom <- map_dbl(panels, \(panel) {
    range <- panel$y$continuous_range
    breaks <- purrr::discard(panel$y$get_breaks(), is.na)
    # A category (discrete) y axis has no gridlines to even out
    if (!is.numeric(breaks)) return(NA_real_)
    breaks <- breaks[breaks >= range[1] & breaks <= range[2]]
    if (length(breaks) == 0) return(NA_real_)
    (range[2] - max(breaks)) / diff(range)
  })
  if (all(is.na(headroom))) return(unchanged)

  # Draw once, at the real size, to measure each panel's height in inches, as
  # cwr_fit_height() does
  trial_file <- tempfile(fileext = ".png")
  previous_device <- dev.cur()
  ragg::agg_png(trial_file, width = width, height = height, units = "in", res = dpi)
  on.exit({
    dev.off()
    if (previous_device > 1) dev.set(previous_device)
    unlink(trial_file)
  }, add = TRUE)
  table <- ggplotGrob(plot)
  grid.newpage()
  grid.draw(table)

  # The panels in the table, matched to the built plot's panels: facet_wrap()
  # names each "panel-<column>-<row>" and its heading "strip-t-<column>-<row>",
  # and the heading's row is the one right above the panel's
  cells <- table$layout |>
    filter(str_detect(name, "^panel-\\d+-\\d+$")) |>
    mutate(
      COL = as.integer(str_match(name, "^panel-(\\d+)-(\\d+)$")[, 2]),
      ROW = as.integer(str_match(name, "^panel-(\\d+)-(\\d+)$")[, 3]),
      strip = str_replace(name, "^panel-", "strip-t-")
    ) |>
    inner_join(built$layout$layout |> select(PANEL, ROW, COL), join_by(ROW, COL)) |>
    mutate(headroom = headroom[as.integer(PANEL)]) |>
    left_join(table$layout |> select(strip = name, strip_row = b), join_by(strip))
  if (nrow(cells) < 2 || anyNA(cells$strip_row)) return(unchanged)

  # Each panel's drawn height, and the space its heading needs added: the
  # difference between the most room above a top gridline and its own, in
  # inches. Panels side by side share a row, so the row takes the most any of
  # them needs.
  downViewport("layout")
  cells$panel_height <- map2_dbl(cells$t, cells$l, \(row, col) {
    pushViewport(viewport(layout.pos.row = row, layout.pos.col = col))
    on.exit(popViewport())
    convertHeight(unit(1, "npc"), "in", valueOnly = TRUE)
  })
  upViewport(0)
  # The room is compared in inches, so panels drawn at different heights
  # (ggh4x::force_panelsizes(), as panel_heights() in the North Dumfries posts
  # does) are evened out by the space actually drawn; for panels of one height
  # this is the same as comparing shares
  added <- cells |>
    mutate(room = headroom * panel_height, extra = max(room, na.rm = TRUE) - room) |>
    summarise(extra = max(extra, na.rm = TRUE), .by = strip_row) |>
    filter(is.finite(extra), extra > 0.005) |>
    arrange(desc(strip_row))
  if (nrow(added) == 0) return(unchanged)

  # A row of that height under each heading, from the bottom up so the row
  # numbers above stay right as rows go in
  for (i in seq_len(nrow(added))) {
    table <- gtable::gtable_add_rows(table, unit(added$extra[i], "in"), pos = added$strip_row[i])
  }
  list(plot = table, height = round(height + sum(added$extra), 3))
}

# ---- Line labels fitted to each drawing ----------------------------------------
# cwr_line_labels() (chart_helpers.R) places line names in millimetres on the
# page, so it has to know how big the panel is and how wide each name is - and
# both differ between the desktop and phone versions. These two functions
# measure them and hand them back to it; cwr_figure() and cwr_interactive()
# call cwr_fit_line_labels() once both versions' sizes are known.

# The panel of one drawing: its size in mm, the data range it shows
# (expansion included) and its y gridlines, plus the width in mm of each
# label in `labels` (a tibble of label, fontface, size and family). The chart
# is drawn into a throwaway PNG device of the real size, as cwr_fit_height()
# does, so everything is measured the way ggsave() will draw it. On a chart
# with several panels (facets), `panel` is the one to measure, by its PANEL
# number; NULL there returns NULL, and the labels keep their first guess.
cwr_measure_panel <- function(plot, width, height, dpi, labels, panel = NULL) {
  built <- ggplot_build(plot)
  if (length(built$layout$panel_params) != 1 && is.null(panel)) return(NULL)
  panel <- panel %||% 1
  params <- built$layout$panel_params[[panel]]
  # The panel's cell in the drawn table: facet_wrap() and facet_grid() name
  # each "panel-<column>-<row>"
  # (.env$panel: a facet column may itself be called "panel", as on fig-age-mix)
  spot <- built$layout$layout |> filter(as.integer(PANEL) == .env$panel)
  cell_name <- str_c("panel-", spot$COL, "-", spot$ROW)

  trial_file <- tempfile(fileext = ".png")
  previous_device <- dev.cur()
  ragg::agg_png(trial_file, width = width, height = height, units = "in", res = dpi)
  on.exit({
    dev.off()
    if (previous_device > 1) dev.set(previous_device)
    unlink(trial_file)
  }, add = TRUE)
  table <- ggplotGrob(plot)
  grid.newpage()
  grid.draw(table)

  # Step into the panel's cell of the drawn table and ask its size (the
  # first panel cell, if none has the expected name)
  panels <- table$layout |> filter(str_starts(name, "panel"))
  cell <- panels |> filter(name == cell_name)
  if (nrow(cell) == 0) cell <- panels
  cell <- slice(cell, 1)
  downViewport("layout")
  pushViewport(viewport(layout.pos.row = cell$t, layout.pos.col = cell$l))
  width_mm <- convertWidth(unit(1, "npc"), "mm", valueOnly = TRUE)
  height_mm <- convertHeight(unit(1, "npc"), "mm", valueOnly = TRUE)
  # Each name in its own font, weight and size (ggplot2 sizes are mm; .pt
  # turns them into the points grid wants)
  label_mm <- pmap_dbl(labels, \(label, fontface, size, family) {
    convertWidth(
      grobWidth(textGrob(label, gp = gpar(fontfamily = family, fontface = fontface,
                                          fontsize = size * .pt))),
      "mm", valueOnly = TRUE
    )
  })
  upViewport(0)

  breaks <- params$y$breaks
  # The points drawn in the panel (geom_point() markers), for
  # cwr_point_labels() to tell whether a value could be read as a
  # neighbouring point's, and for cwr_line_labels() to keep a line's name
  # off its points (`radius`, in mm: geom_point()'s filled circle is 0.375
  # of its font size, its size times .pt plus half its stroke). Invisible
  # hover targets (alpha 0) are not drawn points.
  markers <- map2(plot$layers, built$data, \(layer, data) {
    if (!inherits(layer$geom, "GeomPoint") || !all(c("x", "y", "PANEL") %in% names(data))) return(NULL)
    # ggplot_build() fills in size, stroke and alpha; geom_point()'s own
    # defaults stand in should one ever be missing
    defaults <- list(alpha = NA_real_, size = 1.5, stroke = 0.5)
    data |>
      mutate(!!!defaults[setdiff(names(defaults), names(data))]) |>
      filter(as.integer(PANEL) == .env$panel, is.na(alpha) | alpha > 0) |>
      mutate(
        x = as.numeric(x), y = as.numeric(y),
        radius = 0.375 * (size * .pt + stroke * .stroke / 2) * 25.4 / 72.27
      ) |>
      select(x, y, radius)
  }) |>
    list_rbind()
  # The reference lines drawn in the panel (geom_hline() and geom_vline(): a
  # zero line, an index's black 100, an average), for cwr_line_labels() to
  # keep names well clear of, as it keeps them clear of the x-axis line
  ref_lines <- \(geom, column) map2(plot$layers, built$data, \(layer, data) {
    if (!inherits(layer$geom, geom) || !all(c(column, "PANEL") %in% names(data))) return(NULL)
    data |> filter(as.integer(PANEL) == .env$panel) |> pull(all_of(column)) |> as.numeric()
  }) |> unlist()
  list(
    x_range = params$x.range,
    y_range = params$y.range,
    width_mm = width_mm,
    height_mm = height_mm,
    label_mm = set_names(label_mm, labels$label),
    breaks = breaks[!is.na(breaks)],
    markers = if (is.null(markers) || nrow(markers) == 0) NULL else markers,
    hlines = ref_lines("GeomHline", "yintercept"),
    vlines = ref_lines("GeomVline", "xintercept"),
    # the lineyleft chart's axis numbers, for line names to keep off (left_axis.R)
    obstacles = cwr_left_number_boxes(plot, params, width_mm, height_mm)
  )
}

# ---- Gridline gaps, measured on each drawing ---------------------------------------
# No two gridlines further apart on the page than a set distance (cwr-charts
# rule 4d, Greg 2026-11-14: "Some of the gaps between axis labels on the
# dumbbells are quite large"). Measured on each drawn version, since the phone's
# panel is less than half as wide as the desktop's: gridlines 5.7 cm apart on a
# desktop dumbbell were 2.4 cm apart on the phone. The value axis is the one
# checked: x on a chart whose y axis is categories (dumbbells, lollipops,
# horizontal bars), y on any other. A time axis is never given extra steps -
# its breaks are the periods the data report (rule 4b) - and nor are maps.
# Panels that share one value scale (facet_wrap() without free scales on that
# axis) are measured on the first panel and stepped together (Greg,
# 2026-12-12); panels with value scales of their own are left alone.
#
# The largest gap allowed, in cm, by version and axis. Change them here and
# nowhere else.
cwr_max_gridline_gap <- list(
  desktop = c(x = 3, y = 2.5),
  phone = c(x = 2, y = 2)
)
# The smallest: on x, the clear space between neighbouring numbers, in mm (the
# same 3.5 mm the phone's two-digit years need, cwr_year_labels); on y, the
# gap itself, in cm, so a number never crowds the gridline above it
cwr_min_label_space <- 3.5
cwr_min_gridline_gap_y <- 1.0

# Gives a chart finer gridlines where its gaps are too wide on the version
# about to be drawn (`version` "desktop" or "phone", at `width` x `height` in).
# The new step is the coarsest of the usual round steps (1, 2, 2.5 and 5
# times a power of ten) that
#   - is under the largest gap, with numbers that stay clear of each other
#     (x) or a gap of at least cwr_min_gridline_gap_y (y);
#   - keeps the axis's first and last gridlines, zero, and any reference line
#     (an index's 100) on the grid, so a cut axis's zig-zag, a dumbbell's
#     start and an index's black line stay where they were;
#   - prints numbers that step evenly: a 2.5 step under whole-number labels
#     reads "2, 5, 8", so it is refused and 2 used instead;
#   - leaves no data more than a quarter of a step past the outermost
#     gridline (rule 6a, cwr_gridline_reach): another gridline is added
#     beyond data that run further, the panel and any line drawn to its old
#     end (a dumbbell's faint row lines) reaching out to it.
# When no step under the largest gap keeps the numbers clear, the finest that
# does is used, and if none does, the chart is left as it is: readable numbers
# come first. A chart whose numbers grow wider (12.5 among 10, 15, 20) has the
# room for its right-hand numbers set again (cwr_right_axis()).
#
# A chart read by position rather than length - a dumbbell, an arrow chart, a
# dot with its interval - may mark its plot with cwr_range_start() (below).
# Its axis then starts by the house rule (cwr-charts rule 6e, Greg 2026-11-14)
# at the highest gridline at least half a step below the lowest point (at the
# first gridline at or below it, when the point is below zero), worked
# out for the step finally drawn on each version, and may move up as well as
# down. Each version follows the rule for its own gridlines, so a phone with
# coarser gridlines may start lower than the desktop (Greg, 2026-11-14: the
# charts must follow the rule as written).
cwr_fit_gridline_gaps <- function(plot, width, height, dpi, version) {
  built <- ggplot_build(plot)
  coords <- plot$coordinates
  if (!inherits(coords, "CoordCartesian") || inherits(coords, c("CoordFlip", "CoordSf"))) return(plot)
  axis <- if (inherits(built$layout$panel_scales_y[[1]], "ScaleDiscrete")) "x" else "y"
  # ggplot2 keeps one scale for panels that share it, one each for panels that
  # do not: more than one means each panel has gridlines of its own
  if (length(built$layout[[str_c("panel_scales_", axis)]]) != 1) return(plot)
  scale_built <- built$layout[[str_c("panel_scales_", axis)]][[1]]
  if (!inherits(scale_built, "ScaleContinuous") ||
      inherits(scale_built, c("ScaleContinuousDate", "ScaleContinuousDatetime"))) return(plot)

  # The gridlines drawn now: evenly spaced, two at least
  params <- built$layout$panel_params[[1]][[axis]]
  breaks <- sort(params$breaks[is.finite(params$breaks)])
  if (length(breaks) < 2) return(plot)
  step <- diff(breaks)[1]
  if (any(abs(diff(breaks) - step) > step * 1e-6)) return(plot)

  # Their gap on this version's page
  range <- params$continuous_range
  no_labels <- tibble(label = character(), fontface = character(), size = numeric(), family = character())
  panel <- cwr_measure_panel(plot, width, height, dpi, no_labels, panel = 1)
  size_mm <- if (axis == "x") panel$width_mm else panel$height_mm
  max_mm <- cwr_max_gridline_gap[[version]][[axis]] * 10

  # A start set by the rule (cwr_range_start()): only on a value x axis. An
  # axis that starts at 0 is worked out again too: from 0 on scales' coarse
  # step, it may start higher on the finer one drawn (no-credential shares
  # from 10% start at 0 on a step of 10, at 5 on a step of 5)
  auto <- axis == "x" && isTRUE(tryCatch(plot@meta$cwr_range_start, error = \(e) NULL))
  # A start set by the rule always goes through the choice below, which also
  # checks that its numbers step evenly (scales' own step of 2.5 under whole
  # numbers read "18, 20, 22, 25, 28")
  fits <- step * size_mm / diff(range) <= max_mm + 0.05
  if (fits && !auto) return(plot)

  # The data's extent along the axis: text, blank layers, annotations and
  # lines across the panel left out, as cwr_data_extent() does
  skip <- c("GeomText", "GeomLabel", "GeomShadowText", "GeomTextRepel", "GeomLabelRepel",
            "GeomBlank", "GeomCustomAnn", "GeomCwrCutMarks", "GeomSegment", "GeomHline", "GeomVline")
  columns <- if (axis == "x") c("x", "xmin", "xmax") else c("y", "ymin", "ymax")
  # On a range-based axis (cwr_range_start()) the segments are data too - an
  # arrow chart's arrows, a dumbbell's joining lines - all but the faint row
  # lines that run from the axis's start
  auto_start <- auto
  values <- map2(plot$layers, built$data, \(layer, data) {
    data_segment <- auto_start && inherits(layer$geom, "GeomSegment") && "x" %in% names(data) &&
      !isTRUE(all(abs(as.numeric(data$x) - min(breaks)) < step * 1e-6))
    if (inherits(layer$geom, skip) && !data_segment) return(NULL)
    columns <- if (data_segment) c(columns, "xend") else columns
    unlist(map(intersect(columns, names(data)), \(column) suppressWarnings(as.numeric(data[[column]]))))
  }) |>
    unlist()
  values <- values[is.finite(values)]
  top <- if (length(values) > 0) max(values) else NA_real_
  bottom <- if (length(values) > 0) min(values) else NA_real_
  if (!is.finite(bottom)) auto <- FALSE

  # What must stay on the grid: the first and last gridlines, zero, and a
  # reference line drawn on a gridline (an index chart's base)
  first <- min(breaks)
  last <- max(breaks)
  lines_at <- map2(plot$layers, built$data, \(layer, data) {
    column <- if (axis == "x") "xintercept" else "yintercept"
    if (inherits(layer$geom, c("GeomHline", "GeomVline")) && column %in% names(data)) as.numeric(data[[column]])
  }) |>
    unlist()
  anchors <- unique(c(first, last, breaks[abs(breaks) < step * 1e-6],
                      breaks[map_lgl(breaks, \(b) any(abs(lines_at - b) < step * 1e-6))]))
  whole <- \(v) abs(v - round(v)) < 1e-6

  # The axis numbers' size, for measuring them (ggplot2's text size is in mm)
  position <- scale_built$position
  number_size <- calc_element(str_c("axis.text.", axis, ".", position), complete_theme(plot$theme))$size / .pt

  # One candidate step, worked out in full; NULL if it cannot be used. On a
  # chart whose y axis is categories, the first gridline may move down to a
  # multiple of the step (a dumbbell from 55 with a step of 2 starts at 54,
  # rule 6e allowing any gridline as its start); on a y axis it stays put,
  # since a cut axis's zig-zag sits under it. The last gridline is the first
  # on the new grid that the data do not run more than a quarter of a step
  # past (rule 6a), at or beyond the old one. A start set by the rule is
  # worked out again for the step (cwr_range_start()).
  try_step <- function(s) {
    start <- if (auto) {
      cwr_range_start(bottom, s)
    } else if (axis == "x") {
      floor(first / s + 1e-9) * s
    } else {
      first
    }
    fixed <- setdiff(anchors, c(first, last))
    if (!all(whole((fixed - start) / s))) return(NULL)
    if (is.finite(bottom) && bottom < start - cwr_gridline_reach * s - 1e-9) return(NULL)
    # On x the grid ends at the first gridline the data do not run more than
    # a quarter of a step past, as a dumbbell's own does (rule 4c), even
    # short of the old last one (20 to 45 by 5 becomes 20 to 44 by 2 for data
    # reaching 42.5); on y it reaches the old last gridline at least, since
    # cwr_right_axis() has already stretched the panel to it
    end <- if (axis == "x" && is.finite(top)) {
      start + s * max(1, ceiling((top - cwr_gridline_reach * s - start) / s - 1e-9))
    } else {
      start + s * ceiling((last - start) / s - 1e-9)
    }
    while (is.finite(top) && top > end + cwr_gridline_reach * s + 1e-9) end <- end + s
    new <- start + s * seq(0, round((end - start) / s))
    new <- round(new, 10)
    labels <- as.character(scale_built$get_labels(new))
    numbers <- readr::parse_number(str_replace_all(labels, "−", "-"))
    if (anyDuplicated(labels) > 0 || anyNA(numbers)) return(NULL)
    if (any(abs(diff(numbers) - diff(numbers)[1]) > 1e-6 * max(abs(numbers), 1))) return(NULL)
    gap_mm <- s * size_mm / (max(range[2], max(new)) - min(range[1], min(new)))
    clear <- if (axis == "x") {
      widths <- cwr_text_mm(labels, number_size)
      min(gap_mm - (head(widths, -1) + tail(widths, -1)) / 2) >= cwr_min_label_space
    } else {
      gap_mm >= cwr_min_gridline_gap_y * 10
    }
    if (!clear) return(NULL)
    list(breaks = new, gap_mm = gap_mm, labels = labels)
  }

  # The round steps finer than the present one, coarsest first (none under
  # 3 mm, which no axis could label). The powers run to trillions, since an axis
  # may be in raw litres or dollars with its labels scaled to billions
  nice <- sort(unique(as.vector(outer(c(1, 2, 2.5, 5), 10^(-6:14)))), decreasing = TRUE)
  # A range-based axis (cwr_range_start()) tries more:
  #   - its present step, with a new start, even one outside the round steps
  #     (scales' own choice of 4);
  #   - coarser steps too, up to five times as wide, where its numbers would
  #     otherwise crowd a narrow panel (a phone's beside a column of boxed
  #     values) - the choice below still keeps every gap under the largest;
  # and leaves out steps of 2.5: from a start the rule picks, they read
  # "57.5, 60.0, 62.5", where 2 reads "58, 60, 62".
  readable <- \(steps) {
    steps <- sort(unique(steps), decreasing = TRUE)
    steps[steps * size_mm / diff(range) >= 3]
  }
  if (auto) {
    nice_auto <- nice[!whole(log10(nice / 2.5))]
    candidates <- readable(c(step, nice_auto[nice_auto < step]))
    usable <- compact(map(candidates, try_step))
    # coarser steps only where none of these keeps the numbers clear
    if (length(usable) == 0) {
      coarser <- readable(nice_auto[nice_auto > step & nice_auto <= step * 5 * (1 + 1e-9)])
      usable <- compact(map(coarser, try_step))
    }
  } else {
    candidates <- readable(nice[nice < step * (1 - 1e-9)])
    usable <- compact(map(candidates, try_step))
  }
  if (length(usable) == 0) return(plot)
  within <- keep(usable, \(u) u$gap_mm <= max_mm + 0.05)
  chosen <- if (length(within) > 0) within[[1]] else usable[[length(usable)]]
  new <- chosen$breaks

  # The new gridlines, and the panel reaching out to any new first or last
  # one. A chart with set limits (a dumbbell's run from its first gridline to
  # its last, rule 4c) has them moved; any other has the panel stretched.
  scale <- plot$scales$get_scales(axis)
  scale <- if (is.null(scale)) scale_built$clone() else scale$clone()
  scale$breaks <- new
  set_limits <- is.numeric(scale$limits) && all(is.finite(scale$limits))
  old_limits <- if (set_limits) scale$limits else NULL
  if (set_limits) {
    # A panel that ended at its last gridline or its last dot (a dumbbell's,
    # rule 4c) ends at the new ones; one set wider on purpose (room for a
    # label past a bar) keeps its end, reaching any gridline beyond it
    fitted_end <- abs(old_limits[2] - last) < 1e-9 || (is.finite(top) && abs(old_limits[2] - top) < 1e-9)
    upper <- if (fitted_end) max(max(new), top, na.rm = TRUE) else max(old_limits[2], max(new))
    # (a start set by the rule may move up, the panel with it)
    scale$limits <- c(if (auto) min(new) else min(old_limits[1], min(new)), upper)
  }
  # A cut y axis keeps half a step of room under its lowest gridline for the
  # zig-zag (rule 6a): half the new step, not the old one
  if (axis == "y" && first > 0 && range[1] < first - 1e-9) {
    limits <- if (is.numeric(scale$limits)) scale$limits else c(NA_real_, NA_real_)
    limits[1] <- first - diff(new[1:2]) / 2
    scale$limits <- limits
  }
  plot <- suppressMessages(plot + scale)
  if (!set_limits && (max(new) > last + 1e-9 || min(new) < first - 1e-9)) {
    plot <- plot + do.call(expand_limits, set_names(list(range(new)), axis))
  }

  # Lines drawn from the panel's old start or to its old end (a dumbbell's
  # faint row lines, which run from its first gridline to its last, rule 4c)
  # are drawn from the new start and to the new end. Layers are shared with
  # the other version, so such a layer is replaced by a child of it with the
  # new ends set, leaving the original as it was.
  if (set_limits && axis == "x" && !identical(old_limits, scale$limits)) {
    plot$layers <- map2(plot$layers, built$data, \(layer, data) {
      if (!inherits(layer$geom, "GeomSegment") || !all(c("x", "xend") %in% names(data))) return(layer)
      # (isTRUE: a layer with a missing end is not one of these)
      at_start <- isTRUE(all(abs(as.numeric(data$x) - old_limits[1]) < 1e-9))
      at_end <- isTRUE(all(abs(as.numeric(data$xend) - old_limits[2]) < 1e-9))
      if (!at_start && !at_end) return(layer)
      child <- ggproto(NULL, layer)
      params <- layer$aes_params
      if (at_start) params$x <- scale$limits[1]
      if (at_end) params$xend <- scale$limits[2]
      child$aes_params <- params
      child
    })
  }

  # A range-based axis has its black line at zero only when it starts there
  # (rule 6e): one moved up from 0 loses the line, one moved down to 0 gains it
  if (auto) {
    is_zero_line <- map2_lgl(plot$layers, built$data, \(layer, data) {
      inherits(layer$geom, "GeomVline") && "xintercept" %in% names(data) &&
        isTRUE(all(abs(as.numeric(data$xintercept)) < step * 1e-6))
    })
    if (min(new) > 1e-9 && any(is_zero_line)) plot$layers <- plot$layers[!is_zero_line]
    if (abs(min(new)) < 1e-9 && !any(is_zero_line)) {
      # first, so the points are drawn over it
      plot$layers <- c(list(geom_vline(xintercept = 0, colour = "black", linewidth = 0.5)), plot$layers)
    }
  }

  # Wider right-hand numbers need more room (cwr_right_axis(), right_axis.R)
  measured <- tryCatch(plot@meta$cwr_right_axis, error = \(e) NULL)
  if (axis == "y" && !is.null(measured) && !isTRUE(plot@meta$cwr_right_axis_layer)) {
    shown <- chosen$labels[!is.na(chosen$labels) & chosen$labels != ""]
    number_width <- max(cwr_text_mm(shown, base_size * 0.8 / .pt)) * 72 / 25.4
    if (number_width > measured + 0.5) {
      plot@meta$cwr_right_axis <- number_width
      if (version == "phone") {
        plot <- cwr_phone_right_axis(plot, width)
      } else {
        plot_margin <- calc_element("plot.margin", complete_theme(plot$theme))
        panel_width <- width * 72 - as.numeric(plot_margin[2]) - as.numeric(plot_margin[4])
        has_points <- plot$layers |>
          map_lgl(\(layer) inherits(layer$geom, "GeomPoint") && !identical(layer$aes_params$alpha, 0)) |>
          any()
        plot <- cwr_fit_right_room(plot, ggplot_build(plot), number_width + 4 + (if (has_points) 3 else 0), panel_width)
        plot <- plot + theme(axis.text.y.right = element_text(margin = margin(r = 0, l = -number_width)))
      }
    }
  }
  plot
}

# ---- Where a range-based axis starts ------------------------------------------------
# A chart read by the position of its points rather than the length of a bar -
# a dumbbell, an arrow chart, a dot with its interval - need not start at zero
# (cwr-charts rule 6e). Its axis starts at the highest gridline at least half a
# step below the lowest point, so no point sits on or just past the first
# gridline: 60.2 with gridlines every 2 starts at 58, not 60 (Greg,
# 2026-11-14). Never below zero when every point is at or above it: a lowest
# point less than half a step above zero starts the axis at 0, where its black
# line stands. Points below zero - a fall - start the axis at the first
# gridline at or below the lowest point, with no half-step margin, zero
# staying on the grid (Greg, 2026-12-15).
#
# Three ways to call it:
#   - with numbers, cwr_range_start(lowest, step), it returns the start;
#   - with nothing, `+ cwr_range_start()` in a chart's chain marks the plot,
#     so cwr_figure() and cwr_interactive() work the start out again for the
#     step each version finally draws (rule 4d can give the desktop finer
#     gridlines), each version by its own gridlines;
#   - with a plot, cwr_range_start(p) marks it the same way.
# A marked plot's x scale must start at its first gridline: limits from it,
# with breaks from cwr_range_breaks() (below). An axis from 0 is worked out
# again too, and loses its black zero line if it moves up (or gains one if it
# moves down to 0).
cwr_range_start <- function(lowest = NULL, step = NULL) {
  if (is.null(lowest)) return(structure(list(), class = "cwr_range_start_mark"))
  if (is_ggplot(lowest)) {
    lowest@meta$cwr_range_start <- TRUE
    return(lowest)
  }
  # Points below zero: the first gridline at or below the lowest point. The
  # half-step margin is only for an axis cut above zero; below zero it pushed
  # the start a whole step past the data (-32.9 by 50s started at -100 - Greg,
  # 2026-12-15: "This house rule makes no sense")
  if (lowest < 0) return(floor(lowest / step + 1e-9) * step)
  start <- floor((lowest - step / 2) / step + 1e-9) * step
  max(0, start)
}

# What `+ cwr_range_start()` does: marks the plot it is added to. (ggplot2
# finds the method by the marker's class; registered with ggplot2, since this
# file is sourced rather than loaded as a package.)
ggplot_add.cwr_range_start_mark <- function(object, plot, ...) {
  plot@meta$cwr_range_start <- TRUE
  plot
}
registerS3method("ggplot_add", "cwr_range_start_mark", ggplot_add.cwr_range_start_mark,
                 envir = asNamespace("ggplot2"))

# The gridlines of a range-based axis, for a template's
# scale_x_continuous(breaks = ): from the house rule's start
# (cwr_range_start()) to the first gridline the largest value does not run
# more than a quarter of a step past (rule 6a, cwr_gridline_reach), a step
# apart. `values` are every number drawn along the axis (both ends of a
# dumbbell or arrow, an interval's bounds). `step` is scales' own choice for
# their range unless given; cwr_figure() makes it finer where rule 4d asks.
cwr_range_breaks <- function(values, step = NULL) {
  values <- values[is.finite(values)]
  lowest <- min(values)
  highest <- max(values)
  # scales' own choice of step, from 1, 2, 4 and 5 times a power of ten: its
  # 2.5 (and 3) would start the axis on 57.5 and read "57.5, 60.0, 62.5".
  # (purrr::discard(): scales has a discard() of its own)
  step <- step %||% (extended_breaks(Q = c(1, 5, 2, 4))(c(lowest, highest)) |>
                       purrr::discard(is.na) |> sort() |> diff() |> first())
  start <- cwr_range_start(lowest, step)
  end <- start + step * max(1, ceiling((highest - cwr_gridline_reach * step - start) / step - 1e-9))
  round(seq(start, end, by = step), 10)
}

# ---- Bar labels measured against each drawing ------------------------------------
# cwr_fits_inside() and cwr_bar_width() (chart_helpers.R) need to know how
# many millimetres one data unit takes on the page, across and up, in the
# version being drawn. This measures the (first) panel and sets the
# cwr.panel_mm option for the draw that follows, returning the old options for
# options() to put back. A chart that never calls them is not measured, so it
# costs nothing. The measuring draw itself sees no scale (every label "fits",
# every bar keeps its usual width), which leaves the panel's size the same:
# neither text inside the panel nor a bar's width changes the axis range.
cwr_set_panel_mm <- function(plot, width, height, dpi) {
  asks <- c(list(plot$mapping), map(plot$layers, "mapping")) |>
    unlist() |>
    map_chr(rlang::quo_text) |>
    str_detect("cwr_fits_inside|cwr_points_overlap|cwr_bar_width") |>
    any()
  if (!asks) return(options(cwr.panel_mm = NULL))
  no_labels <- tibble(label = character(), fontface = character(), size = numeric(), family = character())
  previous <- options(cwr.panel_mm = NULL)
  panel <- cwr_measure_panel(plot, width, height, dpi, no_labels, panel = 1)
  options(cwr.panel_mm = list(
    x = panel$width_mm / diff(panel$x_range),
    y = panel$height_mm / diff(panel$y_range)
  ))
  previous
}

# Leader lines for value labels (Greg, 2026-10-06: a 1976 value starting at
# its point ran on over the 1981 point, so it read as either's). Under every
# text layer made from cwr_point_labels(), a geom_segment() layer is added
# with the same data: a thin line from each point to its label, in the
# label's colour (mapped or set, as the label layer has it), drawn only for
# the labels cwr_point_labels() found unclear (leader_x and the rest are NA
# for the others). The segment layer shares the labels' data, so
# cwr_fit_line_labels() places it again with them, version by version. A
# chart adds nothing for this; one with no unclear label draws no line.
cwr_add_point_leaders <- function(plot) {
  is_point_labels <- \(layer) {
    d <- layer$data
    is.data.frame(d) && "cwr_place" %in% names(d) && nrow(d) > 0 &&
      identical(attr(d$cwr_place[[1]], "kind"), "point") &&
      inherits(layer$geom, c("GeomText", "GeomShadowText", "GeomLabel"))
  }
  spots <- which(map_lgl(plot$layers, is_point_labels))
  # From the last back, so inserting a layer does not move the ones still to do
  for (i in rev(spots)) {
    layer <- plot$layers[[i]]
    colour <- layer$mapping$colour
    mapping <- if (is.null(colour)) {
      aes(x = leader_x, xend = leader_x, y = leader_from, yend = leader_to)
    } else {
      aes(x = leader_x, xend = leader_x, y = leader_from, yend = leader_to, colour = !!colour)
    }
    params <- list(inherit.aes = FALSE, linewidth = 0.3, na.rm = TRUE)
    if (!is.null(layer$aes_params$colour)) params$colour <- layer$aes_params$colour
    leaders <- do.call(geom_segment, c(list(data = layer$data, mapping = mapping), params))
    plot$layers <- append(plot$layers, list(leaders), after = i - 1)
  }
  plot
}

# Points sit on top of the zero line (Greg, 2026-11-05: a dumbbell's dot at 0
# was half hidden under the black x = 0 line). ggplot2 draws layers in the
# order they were added with `+`, so a geom_hline() or geom_vline() written
# after geom_point() is painted over the points. This moves every such
# reference line that comes after the first point layer to just before it:
# the lines keep their place above anything drawn earlier (bars, areas,
# gridline guides), and every point is drawn over them. cwr_right_axis()
# already puts its own baseline first, so this catches the lines a chart adds
# by hand. cwr_figure() and cwr_interactive() run it, so a chart adds nothing.
# (ggiraph's interactive points are GeomPoint underneath, so they count too.)
cwr_points_over_lines <- function(plot) {
  is_point <- map_lgl(plot$layers, \(layer) inherits(layer$geom, "GeomPoint"))
  if (!any(is_point)) return(plot)
  first_point <- which(is_point)[1]
  is_line <- map_lgl(plot$layers, \(layer) inherits(layer$geom, c("GeomHline", "GeomVline")))
  move <- which(is_line & seq_along(plot$layers) > first_point)
  if (length(move) == 0) return(plot)
  plot$layers <- append(plot$layers[-move], plot$layers[move], after = first_point - 1)
  plot
}

# A legend given its own row (legend.position = "top") starts at the left edge
# of the plot area, never out over the y axis labels (Greg, 2026-12-12, a stock
# rule). theme_cwr() says so too, but charts drawn before the rule carry
# legend.location = "plot", which lines the legend up with the title; this puts
# it right on every chart, so no chart sets it.
#
# The theme's small keys (0.8 of a line) are sized for squares of colour. A
# line's key needs room to show its dashes, and a heatmap's colour bar is five
# keys long with its numbers beneath it, so both keep ggplot2's width, 1.2
# lines. A chart that sets legend.key.width itself is left alone.
cwr_legend_defaults <- function(plot) {
  # Is there a scale for this aesthetic, of one of these kinds?
  has_scale <- \(aesthetic, kinds) some(
    plot$scales$scales,
    \(s) any(aesthetic %in% s$aesthetics) && inherits(s, kinds)
  )
  colour_bar <- has_scale(c("fill", "colour"), c("ScaleContinuous", "ScaleBinned"))
  # Lines, unless the legend also holds squares (bars with a line over them)
  lines <- some(plot$layers, \(l) inherits(l$geom, c("GeomPath", "GeomSegment"))) &&
    !has_scale("fill", "ScaleDiscrete")
  if ((colour_bar || lines) && is.null(plot$theme$legend.key.width)) {
    plot <- plot + theme(legend.key.width = unit(1.2, "lines"))
  }

  if (!identical(calc_element("legend.position", theme_get() + plot$theme), "top")) return(plot)
  plot + theme(
    legend.location = "panel",
    legend.justification.top = "left",
    legend.margin = margin(0, 0, 0, 0)
  )
}

# A legend inside the panel is in-plot text, so its words are drawn at the
# in-plot size, label_size (chart_helpers.R), smaller than the axis numbers
# (Greg, 2026-12-09, a stock rule: "In-plot font size should not be as big as
# axis label fonts"), and shrink with it on the phone. theme_cwr() floats the
# legend just above the panel
# (legend.position.inside = c(0, 1.02)); a chart that moves it into the panel
# gives a spot with both coordinates between 0 and 1, and that is what is
# tested here. `scale` is the phone's text scale, so the legend shrinks with
# the other in-plot text on the phone. cwr_figure() and cwr_interactive() run
# it on each version, so a chart sets no legend size itself.
cwr_inside_legend_text <- function(plot, scale = 1) {
  theme <- theme_get() + plot$theme
  position <- calc_element("legend.position", theme)
  spot <- calc_element("legend.position.inside", theme)
  inside <- identical(position, "inside") && length(spot) == 2 && all(between(spot, 0, 1))
  if (!inside) return(plot)
  plot + theme(legend.text = element_text(size = label_size * .pt * scale))
}

# Finds every label layer made from cwr_line_labels() or cwr_point_labels()
# and works out its labels for both drawings: the phone first, where labels
# are largest against the chart, then the desktop at the phone's spots and
# sides. Returns three functions - desktop() and phone() put that version's
# labels in the layers before it is saved, and restore() puts the chart back
# as it was. A chart with no such layer gets functions that do nothing.
#
# A layer's labels may come from one call (the placement is then the table's
# attribute, and on every row) or from several bound together - one call per
# panel of a faceted chart (then only the rows carry it, in `cwr_place`, with
# `cwr_call` telling the calls apart; see cwr_carry_place() in
# chart_helpers.R). Each call is placed again against the panel it is drawn
# in: on a one-panel chart, that panel; on a faceted one, the panel its rows'
# facet columns name (the call's labels must carry them, as they do when the
# caller adds the facet column with mutate()). A call whose panel cannot be
# told keeps its first guess. Only the labels the caller kept are drawn (a
# name filtered out after the call stays out), and every column the caller
# added (the facet column, a colour) is carried over by label.
cwr_fit_line_labels <- function(desktop_plot, phone_plot, width, height,
                                phone_width, phone_height, phone_text_scale,
                                phone_point_scale = 0.65, dpi = 288) {
  placed_by_helper <- \(d) is.function(attr(d, "cwr_line_labels")) || "cwr_place" %in% names(d)
  layers <- keep(desktop_plot$layers, \(layer) is.data.frame(layer$data) && placed_by_helper(layer$data))
  nothing <- \() invisible(NULL)
  if (length(layers) == 0) return(list(desktop = nothing, phone = nothing, restore = nothing))

  # Layers are shared by the two plots (they behave like references), so a
  # change to one is a change to both - hence restore().
  originals <- map(layers, \(layer) layer$data)
  set_data <- function(datas) walk2(layers, datas, \(layer, d) layer$data <- d)
  restore <- \() set_data(originals)

  # Measured with the labels taken out, so a first-guess label beyond the
  # lines cannot stretch the scale the real labels are placed against
  set_data(map(originals, \(d) d[0, ]))
  on.exit(restore(), add = TRUE)

  # Which panel a call's labels are drawn in: the only one, or on a faceted
  # chart the one whose facet values the labels carry (NA if they carry
  # none, or several)
  layout <- ggplot_build(desktop_plot)$layout$layout
  facet_columns <- setdiff(names(layout), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD", "AXIS_X", "AXIS_Y"))
  panel_of <- function(rows) {
    if (nrow(layout) == 1) return(1L)
    if (length(facet_columns) == 0 || !all(facet_columns %in% names(rows))) return(NA_integer_)
    values <- rows |> select(all_of(facet_columns)) |> distinct()
    if (nrow(values) != 1) return(NA_integer_)
    # Matched as text, so a factor in one and a character in the other agree
    as_text <- \(d) d |> mutate(across(all_of(facet_columns), as.character))
    match <- as_text(layout) |> semi_join(as_text(values), join_by(!!!facet_columns))
    if (nrow(match) == 1) as.integer(match$PANEL) else NA_integer_
  }

  # The text layer's size and font for each call, so a layer that draws no
  # text but shares a call's data (the leader lines of cwr_add_point_leaders())
  # is placed with its labels' measurements, not the house default
  # (read from `originals`: the layers' own data are emptied above)
  # The phone measured as the phone is drawn: its points shrunk
  # (cwr_shrink_phone_points()) and cwr_on_phone() true, so a line's name
  # keeps clear of the points' phone size, not their desktop size
  measure_phone <- function(labels, panel) {
    restore_points <- cwr_shrink_phone_points(phone_plot$layers, phone_point_scale)
    on_phone <- options(cwr.phone = TRUE)
    on.exit({
      restore_points()
      options(on_phone)
    })
    cwr_measure_panel(phone_plot, phone_width, phone_height, dpi, labels, panel = panel)
  }

  call_font <- map2(layers, originals, \(layer, original) {
    if (!inherits(layer$geom, c("GeomText", "GeomShadowText", "GeomLabel")) ||
        !"cwr_call" %in% names(original)) return(NULL)
    tibble(cwr_call = unique(original$cwr_call),
           size = layer$aes_params$size %||% label_size,
           family = layer$aes_params$family %||% cwr_font())
  }) |>
    list_rbind()

  fitted <- map2(layers, originals, \(layer, original) {
    # The layer's own size and font, or the house ones (the geom defaults are
    # stored as unevaluated expressions, so the house font is asked directly);
    # a layer without text takes its call's text layer's (above)
    own_call <- if ("cwr_call" %in% names(original)) original$cwr_call[1] else NA_character_
    font <- if (!is.null(call_font) && nrow(call_font) > 0) call_font |> filter(cwr_call == own_call) |> slice(1)
    is_text <- inherits(layer$geom, c("GeomText", "GeomShadowText", "GeomLabel"))
    size <- if (!is_text && length(font) && nrow(font) == 1) font$size else layer$aes_params$size %||% label_size
    family <- if (!is_text && length(font) && nrow(font) == 1) font$family else layer$aes_params$family %||% cwr_font()

    # One call at a time: by `cwr_call`, or the whole table for a table made
    # before the column existed
    calls <- if ("cwr_call" %in% names(original)) split(original, original$cwr_call, drop = TRUE) else list(original)
    placed <- map(calls, \(rows) {
      place <- if ("cwr_place" %in% names(rows)) rows$cwr_place[[1]] else attr(original, "cwr_line_labels")
      panel <- panel_of(rows)
      if (is.na(panel)) return(list(phone = rows, desktop = rows))
      # Every label the placement places, kept by the caller or not (a name
      # dropped afterwards still stands in the way of the others), each in its
      # face: bold where the call said so
      measure <- attr(place, "measure") %||% rows$label
      faces <- if_else(measure %in% attr(place, "bold"), "bold", "plain")
      labels_at <- \(s) tibble(label = measure, fontface = faces, size = s, family = family)
      phone_panel <- measure_phone(labels_at(size * phone_text_scale), panel)
      desktop_panel <- cwr_measure_panel(desktop_plot, width, height, dpi, labels_at(size), panel = panel)
      if (is.null(phone_panel) || is.null(desktop_panel)) return(list(phone = rows, desktop = rows))
      phone <- place(c(phone_panel, size = size * phone_text_scale, warn = TRUE, phone = TRUE))
      desktop <- place(c(desktop_panel, size = size), keep = phone)

      # Only the labels the caller kept, with the columns the caller added
      # (matched by label), and x back as dates on a date axis
      added <- setdiff(names(rows), names(phone))
      extra <- rows |> select(label, all_of(added)) |> distinct(label, .keep_all = TRUE)
      finish <- function(d) {
        d <- d |> filter(label %in% rows$label) |> left_join(extra, join_by(label))
        if (inherits(rows$x, "Date")) d$x <- as.Date(d$x)
        if (inherits(rows$x, "POSIXct")) d$x <- as.POSIXct(d$x, tz = attr(rows$x, "tzone") %||% "")
        d
      }
      list(phone = finish(phone), desktop = finish(desktop))
    })
    list(phone = list_rbind(map(placed, "phone")), desktop = list_rbind(map(placed, "desktop")))
  })

  list(
    desktop = \() set_data(map(fitted, "desktop")),
    phone = \() set_data(map(fitted, "phone")),
    restore = restore
  )
}

# How far a line's name may sit from its line, in mm, before
# cwr_check_line_names() warns. cwr_line_labels() puts names 0.8 mm clear
# of their line's edge; 2.5 mm leaves room for a hand-placed name that is
# close enough to read as belonging to its line, and catches one that floats
# (Greg, 2026-10-06: "Watson" hung from the top of the panel, well above its
# line's end, on Figure 20 of nd-population-forecast).
cwr_line_name_reach <- 2.5

# A check run on each drawn version of every chart (desktop and phone): every
# word or phrase of text in the plot area drawn in the same colour as a line
# (geom_line, geom_path, geom_step) in its panel is taken to be that line's
# name, and the gap in mm between the text's box and the nearest point of a
# line of its colour is measured as drawn. A name farther than
# cwr_line_name_reach prints a WARNING to stderr (so a chunk's `warning:
# false` cannot hide it), naming the chart, the version and the name. Text
# with a digit in it is a value or a note, not a name, and is left out, as is
# text in a colour no line has (the grey "Historical" and "Forecast", arrow
# labels). A name placed by hand - a typed x and y, a vjust in line heights,
# y = Inf for the panel's top - is right only for the data and axis it was
# placed against; this catches it when either changes. The fix is to place it
# with cwr_line_labels() (cwr-charts rule 3a). Facets are measured panel by
# panel, each the size of the first (facet_wrap()'s panels are all one size).
# Any failure to measure is silent: this is a check, never a reason for a
# render to stop.
cwr_check_line_names <- function(plot, id, version, width, height, dpi = 288) {
  tryCatch({
    built <- ggplot_build(plot)
    is_geom <- \(layer, geoms) inherits(layer$geom, geoms)
    hex <- \(colour) {
      rgb <- grDevices::col2rgb(colour, alpha = FALSE)
      grDevices::rgb(rgb[1, ], rgb[2, ], rgb[3, ], maxColorValue = 255)
    }

    # The lines, each point with its panel, group and colour
    # Groups are numbered afresh in each layer, so each is offset by its
    # layer's place, or two layers' lines would join into one
    lines <- pmap(list(plot$layers, built$data, seq_along(plot$layers)), \(layer, data, i) {
      if (!is_geom(layer, "GeomPath") || !all(c("x", "y", "colour", "group") %in% names(data))) return(NULL)
      tibble(PANEL = data$PANEL, group = i * 1e4 + data$group, colour = hex(data$colour),
             x = as.numeric(data$x), y = as.numeric(data$y))
    }) |>
      list_rbind()
    if (is.null(lines) || nrow(lines) == 0) return(invisible(NULL))
    # Segments too (geom_segment()): a legend key's short stroke of the
    # line's dash beside its name ("Regression" on fig-three-places), or a
    # reference line drawn as one segment
    segments <- pmap(list(plot$layers, built$data, seq_along(plot$layers)), \(layer, data, i) {
      if (!is_geom(layer, "GeomSegment") || !all(c("x", "xend", "y", "yend", "colour") %in% names(data))) return(NULL)
      ends <- tibble(PANEL = data$PANEL, group = -(i * 1e6 + seq_len(nrow(data))),
                     colour = hex(data$colour))
      bind_rows(
        ends |> mutate(x = as.numeric(data$x), y = as.numeric(data$y)),
        ends |> mutate(x = as.numeric(data$xend), y = as.numeric(data$yend))
      )
    }) |>
      list_rbind()
    lines <- bind_rows(lines, segments) |> filter(is.finite(x), is.finite(y))

    # A band drawn around a line (geom_ribbon(), an interval) counts as part
    # of it: a name set just outside the band is next to its line. Its two
    # edges join the lines in that line's colour wherever the line runs
    # inside the band (at 80% or more of its points across the band's span).
    bands <- map2(plot$layers, built$data, \(layer, data) {
      if (!is_geom(layer, "GeomRibbon") || !all(c("x", "ymin", "ymax") %in% names(data))) return(NULL)
      tibble(PANEL = data$PANEL, band = data$group,
             x = as.numeric(data$x), ymin = as.numeric(data$ymin), ymax = as.numeric(data$ymax))
    }) |>
      compact()
    band_edges <- imap(bands, \(band, b) {
      band |>
        filter(is.finite(x), is.finite(ymin), is.finite(ymax)) |>
        nest(.by = c(PANEL, band)) |>
        pmap(\(PANEL, band, data) {
          inside <- lines |>
            filter(PANEL == !!PANEL, between(x, min(data$x), max(data$x))) |>
            mutate(low = approx(data$x, data$ymin, x)$y, high = approx(data$x, data$ymax, x)$y) |>
            summarise(share = mean(y >= low - 1e-9 & y <= high + 1e-9), .by = c(group, colour)) |>
            filter(share >= 0.8)
          map2(inside$colour, seq_along(inside$colour), \(colour, i) bind_rows(
            tibble(PANEL = PANEL, group = -1000 * b - 2 * i, colour = colour, x = data$x, y = data$ymin),
            tibble(PANEL = PANEL, group = -1000 * b - 2 * i - 1, colour = colour, x = data$x, y = data$ymax)
          )) |>
            list_rbind()
        }) |>
        list_rbind()
    }) |>
      list_rbind()
    if (!is.null(band_edges) && nrow(band_edges) > 0) {
      lines <- bind_rows(lines, band_edges |> mutate(group = as.integer(group)))
    }

    # The names: text in a line's colour, without a digit. A text layer whose
    # data carries a `not_a_line_name` column is left out: words that share a
    # line's colour without naming it ("Historical" and "Forecast" at a
    # divide, in the same grey30 as regression lines; Greg, 2026-10-07)
    names <- map2(plot$layers, built$data, \(layer, data) {
      if (!is_geom(layer, c("GeomText", "GeomShadowText")) || !"label" %in% names(data) || nrow(data) == 0) return(NULL)
      if (is.data.frame(layer$data) && "not_a_line_name" %in% names(layer$data)) return(NULL)
      tibble(
        PANEL = data$PANEL, label = as.character(data$label), colour = hex(data$colour),
        x = as.numeric(data$x), y = as.numeric(data$y),
        hjust = suppressWarnings(as.numeric(data$hjust %||% 0.5)),
        vjust = suppressWarnings(as.numeric(data$vjust %||% 0.5)),
        size = data$size %||% label_size, lineheight = data$lineheight %||% 1.2,
        fontface = data$fontface %||% 1, family = data$family %||% ""
      )
    }) |>
      list_rbind()
    if (is.null(names) || nrow(names) == 0) return(invisible(NULL))
    names <- names |>
      filter(!is.na(label), !str_detect(label, "\\d"), str_trim(label) != "") |>
      semi_join(lines, join_by(PANEL, colour)) |>
      mutate(hjust = coalesce(hjust, 0.5), vjust = coalesce(vjust, 0.5),
             family = if_else(family == "", cwr_font(), family))
    if (nrow(names) == 0) return(invisible(NULL))

    # The panel's size as drawn, and each name's box, measured in a
    # throwaway device of the version's real size
    trial_file <- tempfile(fileext = ".png")
    previous_device <- dev.cur()
    ragg::agg_png(trial_file, width = width, height = height, units = "in", res = dpi)
    on.exit({
      dev.off()
      if (previous_device > 1) dev.set(previous_device)
      unlink(trial_file)
    }, add = TRUE)
    table <- ggplotGrob(plot)
    grid.newpage()
    grid.draw(table)
    # Each panel's own size: facet_wrap() names its cells "panel-<column>-<row>",
    # matched here to the built plot's panels, since panels can be drawn at
    # different heights (ggh4x::force_panelsizes()); any other layout takes the
    # first panel's size for all
    cells <- table$layout |> filter(str_starts(name, "panel"))
    downViewport("layout")
    cells <- cells |>
      mutate(
        w = map2_dbl(t, l, \(row, col) {
          pushViewport(viewport(layout.pos.row = row, layout.pos.col = col))
          on.exit(popViewport())
          convertWidth(unit(1, "npc"), "mm", valueOnly = TRUE)
        }),
        h = map2_dbl(t, l, \(row, col) {
          pushViewport(viewport(layout.pos.row = row, layout.pos.col = col))
          on.exit(popViewport())
          convertHeight(unit(1, "npc"), "mm", valueOnly = TRUE)
        }),
        COL = as.integer(str_match(name, "^panel-(\\d+)-(\\d+)$")[, 2]),
        ROW = as.integer(str_match(name, "^panel-(\\d+)-(\\d+)$")[, 3])
      )
    sizes <- built$layout$layout |> select(PANEL, ROW, COL) |> left_join(cells, join_by(ROW, COL))
    panel_size <- \(PANEL) {
      size <- sizes |> filter(PANEL == !!PANEL)
      if (nrow(size) == 1 && !is.na(size$w)) c(size$w, size$h) else c(cells$w[1], cells$h[1])
    }
    pushViewport(viewport(layout.pos.row = cells$t[1], layout.pos.col = cells$l[1]))
    box <- pmap(names |> select(label, size, lineheight, fontface, family),
                \(label, size, lineheight, fontface, family) {
      grob <- textGrob(label, gp = gpar(fontfamily = family, fontface = fontface,
                                        fontsize = size * .pt, lineheight = lineheight))
      c(w = convertWidth(grobWidth(grob), "mm", valueOnly = TRUE),
        h = convertHeight(grobHeight(grob), "mm", valueOnly = TRUE))
    })
    upViewport(0)

    # Data to mm within a panel; Inf and -Inf are the panel's edges
    to_mm <- \(v, range, length) (pmin(pmax(v, range[1]), range[2]) - range[1]) / diff(range) * length
    params <- built$layout$panel_params
    gaps <- names |>
      mutate(w = map_dbl(box, "w"), h = map_dbl(box, "h")) |>
      pmap_dbl(\(PANEL, label, colour, x, y, hjust, vjust, w, h, ...) {
        p <- params[[as.integer(PANEL)]]
        panel_w <- panel_size(PANEL)[1]
        panel_h <- panel_size(PANEL)[2]
        left <- to_mm(x, p$x.range, panel_w) - hjust * w
        bottom <- to_mm(y, p$y.range, panel_h) - vjust * h
        # Each line of the name's colour in its panel, filled in every 0.25 mm
        # or so along each segment, then the nearest of those points to the box
        own <- lines |> filter(PANEL == !!PANEL, colour == !!colour) |>
          mutate(x = to_mm(x, p$x.range, panel_w), y = to_mm(y, p$y.range, panel_h))
        points <- own |>
          group_by(group) |>
          reframe(
            px = if (n() > 1) unlist(map2(head(x, -1), tail(x, -1), \(a, b) seq(a, b, length.out = 40))) else x,
            py = if (n() > 1) unlist(map2(head(y, -1), tail(y, -1), \(a, b) seq(a, b, length.out = 40))) else y
          )
        dx <- pmax(left - points$px, 0, points$px - (left + w))
        dy <- pmax(bottom - points$py, 0, points$py - (bottom + h))
        min(sqrt(dx^2 + dy^2))
      })

    far <- names |> mutate(gap = gaps) |> filter(gap > cwr_line_name_reach)
    pwalk(far, \(label, gap, ...) cat(
      "WARNING - ", id, " (", version, "): the name \"", label, "\" is drawn ",
      format(round(gap, 1), nsmall = 1), " mm from its line (more than ", cwr_line_name_reach,
      " mm). Place it with cwr_line_labels() instead of by hand (cwr-charts rule 3a).\n",
      sep = "", file = stderr()
    ))
    invisible(names |> mutate(gap = gaps))
  }, error = \(e) invisible(NULL))
}

# A check run on each drawn version of every chart (desktop and phone): every
# number written in the plot area is in the same units as the axis it sits
# against (Greg, 2026-10-07: Figure 1 of nd-population-forecast-sanity-check
# wrote "5,044" people over an axis counting in thousands - "5", "10", "15").
# For each panel, the axis's scale is read from its own gridlines: a gridline
# at 10,000 labelled "10" means the axis counts in thousands (10,000 / 10 =
# 1,000). Each in-plot label that is a bare number ("5,044", "13.1", "0.8%",
# "$2.5") is then turned back into axis units with that scale and compared
# with where it is drawn: a value label sits at or near its point or bar end
# (or halfway along a bar, for a label inside it). A label that lands four
# times or more away from its spot, and more than a quarter of the axis's
# range away, is in other units - a thousand times out, or a hundred - and
# prints a WARNING to stderr naming the chart, the version and the label.
#
# The axis checked is y, or x when y is a list of categories (a horizontal bar
# or dot chart). Left out, since their position says nothing about their
# value: labels that are not bare numbers ("Growth 2.6 times", "CAGR, 0.8%",
# a year inside words), labels signed with a "+" (a change, written beside the
# level it changed), a percentage against an axis of counts or a count against
# a percentage axis, a log or other bent axis, and any text layer whose data
# carries a `not_axis_units` column (the opt-out, for a number that genuinely
# is not a value on the axis). Any failure to measure is silent: this is a
# check, never a reason for a render to stop.
cwr_check_label_units <- function(plot, id, version) {
  tryCatch({
    built <- ggplot_build(plot)
    params <- built$layout$panel_params
    # A bare number, with an optional minus, dollar sign, thousands commas,
    # decimals and per cent sign; and its value, those marks taken off
    bare <- \(x) str_detect(x, "^\\s*[-−]?\\$?[0-9][0-9,]*(\\.[0-9]+)?\\s*%?\\s*$")
    number <- \(x) suppressWarnings(as.numeric(str_remove_all(str_replace_all(x, "−", "-"), "[,$%\\s]")))

    # Each panel's value axis: which one, its range, how many data units one
    # unit of its labels stands for, and whether its labels are percentages
    axes <- map(params, \(p) {
      side <- if (p$y$is_discrete() && !p$x$is_discrete()) "x" else "y"
      scale <- p[[side]]
      if (scale$is_discrete()) return(NULL)
      breaks <- scale$get_breaks()
      labels <- as.character(scale$get_labels())
      keep <- !is.na(breaks) & !is.na(labels) & bare(labels)
      value <- number(labels[keep])
      ratios <- breaks[keep][value != 0] / value[value != 0]
      # Fewer than two gridlines to read, or a scale that is not one number
      # throughout (a log axis), cannot be checked
      if (length(ratios) < 2 || diff(range(ratios)) > 0.01 * abs(mean(ratios))) return(NULL)
      list(side = side, per = mean(ratios), range = scale$continuous_range,
           percent = any(str_detect(labels[keep], "%")))
    })

    labels <- map2(plot$layers, built$data, \(layer, data) {
      if (!inherits(layer$geom, c("GeomText", "GeomShadowText", "GeomLabel")) ||
          !"label" %in% names(data) || nrow(data) == 0) return(NULL)
      if (is.data.frame(layer$data) && "not_axis_units" %in% names(layer$data)) return(NULL)
      tibble(PANEL = as.integer(data$PANEL), label = as.character(data$label),
             x = suppressWarnings(as.numeric(data$x)), y = suppressWarnings(as.numeric(data$y)))
    }) |>
      list_rbind()
    if (is.null(labels) || nrow(labels) == 0) return(invisible(NULL))

    off <- labels |>
      filter(!is.na(label), bare(label)) |>
      pmap(\(PANEL, label, x, y) {
        axis <- axes[[PANEL]]
        if (is.null(axis) || str_detect(label, "%") != axis$percent) return(NULL)
        drawn_at <- if (axis$side == "y") y else x
        if (!is.finite(drawn_at)) return(NULL)
        says <- number(label) * axis$per
        far <- abs(says - drawn_at) > 0.25 * diff(axis$range)
        out <- drawn_at == 0 || says == 0 || says / drawn_at >= 4 || says / drawn_at <= 0.25
        if (far && out) tibble(label = label, says = says, drawn_at = drawn_at, per = axis$per)
      }) |>
      list_rbind()

    if (!is.null(off) && nrow(off) > 0) pwalk(off, \(label, says, drawn_at, per) cat(
      "WARNING - ", id, " (", version, "): the label \"", label, "\" reads as ",
      label_comma(accuracy = signif(abs(says), 2) / 100)(says), " in the axis's units (its numbers count in ",
      label_comma()(per), "s) but is drawn at ", label_comma(accuracy = signif(abs(drawn_at), 2) / 100)(drawn_at),
      ". Write in-plot numbers in the axis's units - in thousands when the axis is - ",
      "and say so in the subtitle once (cwr-charts rule 1c).\n",
      sep = "", file = stderr()
    ))
    invisible(off)
  }, error = \(e) invisible(NULL))
}

# ---- The first and last x ticks are always labelled -------------------------------
# Never leave the first or last tick on the x axis unlabelled (Greg,
# 2026-12-10, a stock rule, the first tick that day and the last soon after:
# "should likely have same rule for other end of axis"). A time axis labelled
# every five years with a minor tick every year starts or ends on a bare short
# tick whenever the data start or end between labels - rent changes from
# 1991 to 2026 under labels at 1995, 2000 ... 2025 - and the reader has to
# count to find the first or last year. So when the first tick drawn is a
# minor one, it becomes a major tick: long, and labelled like the rest, even
# though it breaks the step (1991, 1995, 2000 ...). The last tick is treated
# the same only when more than two ticks follow the last regular label
# (cwr_last_tick_run): ... 2020, 2025, 2028; data to 2026 or 2027 end on a
# bare tick close enough to 2025 to read (Greg, 2026-12-10). The last regular
# label is never dropped for it, however close (on the phone, 25 and 28 about
# 2 mm apart). Done for
# every chart by cwr_figure() and cwr_interactive(), on each version (a
# phone-only x scale in `phone` is fixed too); on the phone after its years
# are shortened, so the first label is the full year (1991, 95, 2000).
#
# Where the new first label would jam against its neighbour - data from 1993 under
# labels at 1995, 2000 ... - that neighbour's label is dropped and its tick
# goes back to a short one: 1993, 2000, 2005 (Greg, 2026-12-10: "drop jammed
# label"). Jammed means less than
# cwr_min_end_label_space (2.5 mm) of clear space between the two, measured
# on the version being drawn at `width` x `height` in, so the phone may drop a
# label the desktop keeps. A new label that would read the same as its
# neighbour's (a monthly series labelled by year, ending in October under a
# January "2026") is not added: it would name the year twice.
#
# The chart's minor ticks stay where they were: the scale's minor breaks are
# fixed to the ones drawn, so the new breaks do not move them. A scale whose
# labels are typed out (a character vector) is left alone, since a new break
# would have no label to take; the render says so. Reads the ticks ggplot2
# reports for the first panel (get_guide_data()), so it covers number and date
# axes alike and nothing is done where no minor ticks are drawn.
cwr_label_end_ticks <- function(plot, id = "", width = 8.3, height = 5, dpi = 288) {
  ticks <- tryCatch(get_guide_data(plot, "x"), error = \(e) NULL)
  if (is.null(ticks) || !all(c(".type", ".value", "x") %in% names(ticks))) return(plot)
  # The ticks inside the panel, left to right
  ticks <- ticks |>
    filter(is.finite(x), x >= 0, x <= 1) |>
    arrange(x)
  if (nrow(ticks) == 0) return(plot)
  # Which ends are bare minor ticks. The last only counts when more than
  # cwr_last_tick_run ticks follow the last regular label: 2026 after a 2025
  # label stays bare, 2028 is labelled (see cwr_last_tick_run below)
  last_major <- suppressWarnings(max(ticks$.value[ticks$.type == "major"]))
  ends <- c(
    first = ticks$.type[1] == "minor",
    last = ticks$.type[nrow(ticks)] == "minor" && sum(ticks$.value > last_major) > cwr_last_tick_run
  )
  ends <- names(ends)[ends]
  if (length(ends) == 0) return(plot)

  scale <- plot$scales$get_scales("x")
  if (is.null(scale) || !inherits(scale, "ScaleContinuous")) return(plot)
  if (is.character(scale$labels) || is.expression(scale$labels)) {
    cat("WARNING - ", id, ": the ", str_flatten(ends, " and "), " x tick is unlabelled, and the ",
        "scale's labels are typed out, so no label can be added to it. Give the scale a ",
        "labelling function, or a break and label at that tick (cwr-charts rule 4f).\n",
        sep = "", file = stderr())
    return(plot)
  }

  # Back from ggplot2's internal numbers to the scale's own (dates stay dates)
  untransform <- tryCatch(scale$get_transformation()$inverse, error = \(e) scale$trans$inverse)
  majors <- ticks |> filter(.type == "major") |> pull(.value)
  minors <- ticks |> filter(.type == "minor") |> pull(.value)
  with_breaks <- function(breaks) {
    labelled <- scale$clone()
    labelled$breaks <- untransform(sort(unique(breaks)))
    labelled$minor_breaks <- untransform(sort(unique(c(minors, majors))))
    suppressMessages(plot + labelled)
  }
  end_value <- c(first = ticks$.value[1], last = ticks$.value[nrow(ticks)])

  breaks <- majors
  labelled <- plot
  added <- character(0)
  for (end in ends) {
    trial <- with_breaks(c(breaks, end_value[[end]]))
    pair <- cwr_end_label_pair(trial, end)
    # Not added where it would print the same label as its neighbour
    if (!is.null(pair) && identical(pair$.label[1], pair$.label[2])) next
    breaks <- c(breaks, end_value[[end]])
    labelled <- trial
    added <- c(added, end)
    # The neighbour's label dropped where the two jam on this version - at the
    # first end only: at the last, the last regular label always stays (Greg,
    # 2026-12-10: "I also want the last standard major tick labelled in those
    # cases"), and it is three or more ticks away there (cwr_last_tick_run)
    if (end == "last") next
    clear <- cwr_end_label_space(labelled, width, height, dpi, end)
    if (!is.na(clear) && clear < cwr_min_end_label_space - cwr_label_space_slack &&
        length(breaks) > 2 && !is.null(pair)) {
      breaks <- setdiff(breaks, pair$.value[2])
      labelled <- with_breaks(breaks)
    }
  }
  if (length(added) > 0) labelled@meta$cwr_end_ticks <- added
  labelled
}

# The last tick is labelled only when more than this many ticks follow the
# last regular label (Greg, 2026-12-10: "only do it at the end if there's more
# than two ticks after regular major tick"): data to 2026 or 2027 under a 2025
# label end on a bare tick, close enough to the label to read; data to 2028
# get a 2028 label
cwr_last_tick_run <- 2

# The clear space a first or last label needs before its neighbour, in mm:
# less than the 3.5 mm between other labels (cwr_min_label_space), since a
# first label four years before a round one ("1991" and "95", about 3 mm apart
# on the phone) reads plainly (Greg, 2026-12-10: "Lower to 2.5 mm")
cwr_min_end_label_space <- 2.5
# Measurements land a few hundredths of a mm either side of a limit, so a gap
# is jammed only when it is this much under it
cwr_label_space_slack <- 0.1

# The labelled ticks at one end of the x axis: the end's own, then its
# neighbour's (with .value, .label and x); NULL when there are not two
cwr_end_label_pair <- function(plot, end) {
  tryCatch({
    ticks <- get_guide_data(plot, "x") |>
      filter(.type == "major", is.finite(x), x >= 0, x <= 1, !is.na(.label)) |>
      arrange(x)
    if (nrow(ticks) < 2) return(NULL)
    rows <- if (end == "first") 1:2 else nrow(ticks) - 0:1
    ticks |> slice(rows) |> mutate(.label = as.character(.label))
  }, error = \(e) NULL)
}

# The clear space, in mm, between the label at one end of the x axis and its
# neighbour, as drawn at `width` x `height` in; NA when it cannot be measured
cwr_end_label_space <- function(plot, width, height, dpi = 288, end = "first") {
  tryCatch({
    pair <- cwr_end_label_pair(plot, end)
    if (is.null(pair)) return(NA_real_)
    no_labels <- tibble(label = character(), fontface = character(), size = numeric(), family = character())
    panel <- cwr_measure_panel(plot, width, height, dpi, no_labels, panel = 1)
    position <- plot$scales$get_scales("x")$position
    size <- calc_element(str_c("axis.text.x.", position), complete_theme(plot$theme))$size / .pt
    widths <- cwr_text_mm(pair$.label, size)
    abs(pair$x[2] - pair$x[1]) * panel$width_mm - sum(widths) / 2
  }, error = \(e) NA_real_)
}

# A safety check on the drawn chart: each label added by
# cwr_label_end_ticks() still clear of its neighbour once the version's real
# height is known (it was measured at a guessed one). A warning here means the
# two still jam after the neighbour's label was dropped - labels too close
# together for the axis as a whole.
cwr_check_end_ticks <- function(plot, id, version, width, height, dpi = 288) {
  ends <- tryCatch(plot@meta$cwr_end_ticks, error = \(e) NULL)
  # The first end only: at the last, the last regular label is kept by choice
  # beside the new one (cwr_label_end_ticks() above)
  for (end in intersect(ends, "first")) {
    clear <- cwr_end_label_space(plot, width, height, dpi, end)
    if (!is.na(clear) && clear < cwr_min_end_label_space - cwr_label_space_slack) cat(
      "WARNING - ", id, " (", version, "): the ", end, " x label is only ", round(clear, 1),
      " mm from its neighbour (", cwr_min_end_label_space, " mm wanted), even with a label ",
      "dropped (cwr-charts rule 4f). The axis's labels are too close together: thin them.\n",
      sep = "", file = stderr()
    )
  }
  invisible(NULL)
}

# Years on the phone's x axis in the Economist's style, a house standard
# (Greg, 2026-10-04): the first year in full, then the last two digits, and a
# new century's first year in full again - 2021, 26, 31; 1996, 2001, 06 - by
# cwr_year_labels() (chart_helpers.R). Done here for every chart, so none has
# to ask: when every label the phone's x axis would draw is a plain four-digit
# year, its labels are replaced; any other axis (amounts, ages, "2021-22",
# months) is left as it is. Works for number, date ("%Y") and category axes
# alike, since it reads the drawn labels, not the scale's type. The desktop
# keeps every year in full.
cwr_phone_year_labels <- function(plot) {
  axis <- tryCatch(get_guide_data(plot, "x"), error = \(e) NULL)
  # Breaks outside the axis's range come back without a label
  drawn <- if (is.null(axis)) character(0) else purrr::discard(as.character(axis$.label), is.na)
  if (length(drawn) == 0 || !all(str_detect(drawn, "^\\d{4}$"))) return(plot)
  # The chart's own x scale, or, when it never named one, the default ggplot2
  # chose for it as it was built
  scale <- plot$scales$get_scales("x") %||% ggplot_build(plot)$plot$scales$get_scales("x")
  if (is.null(scale)) return(plot)
  economist <- scale$clone()
  # The breaks arrive as the axis holds them: dates, numbers or category names
  economist$labels <- \(breaks) {
    years <- if (inherits(breaks, c("Date", "POSIXt"))) year(breaks) else as.numeric(as.character(breaks))
    cwr_year_labels(years)
  }
  # Replacing a scale prints a note that one was already there; that is the point
  suppressMessages(plot + economist)
}

# Points are drawn smaller on the phone (Greg, 2026-10-02: "points are too big
# on the phone. this is a recurring problem"). A point's size is in mm, the
# same on both versions, but the phone image is half as wide, so a dot that
# reads as a marker on the desktop looks like a blob on the phone. Every
# geom_point() layer (and ggiraph's interactive points, a kind of GeomPoint)
# is shrunk in place by `scale` while the phone version is drawn - a layer
# with no size of its own starts from the geom's default - and the returned
# function puts every size back. Left alone: a layer whose size is mapped to
# the data (a bubble chart's scale sets those), and invisible hover targets
# (alpha = 0), which are only there to be touched.
cwr_shrink_phone_points <- function(layers, scale) {
  point_layers <- keep(layers, function(layer) {
    inherits(layer$geom, "GeomPoint") &&
      is.null(layer$mapping$size) &&
      !identical(layer$aes_params$alpha, 0)
  })
  original_sizes <- map(point_layers, \(layer) layer$aes_params$size)
  walk2(point_layers, original_sizes, \(layer, size) {
    layer$aes_params$size <- (size %||% layer$geom$default_aes$size) * scale
  })
  # Back to what each layer had, which for a layer with no size of its own
  # means removing the one set here (assigning NULL removes it)
  \() walk2(point_layers, original_sizes, \(layer, size) layer$aes_params$size <- size)
}

# The theme changes every phone version of a chart gets, because its panel is
# half as wide: titles and the caption wrap, and right-hand axis labels move
# outside the panel. Shared by cwr_figure() and cwr_interactive().
#
# `width` is the width of the phone image in inches. The title, subtitle and
# caption boxes are given a fixed width worked out from it - the image less the
# plot margin either side - rather than ggtext's default of "the whole width of
# wherever it is drawn". The default measured and drew the text against two
# different widths: ggplot sizes the title's row with the box measured against
# the full image (4.2 in), then draws it in its cell, which is the image less
# the 8 pt margins (3.98 in). A line between those two widths therefore fitted
# when measured and wrapped when drawn, so the row was one line short: the
# second line landed on the subtitle and the first was cut off at the top of
# the PNG. "Pigs on farms in the four townships, 2021" (4.19 in of bold Inter)
# was the case that showed it (2026-09-18). A fixed width is the same number
# both times, so the row always fits what is drawn.
#
# The margins are taken from here too, so the two cannot drift apart. A chart
# that changes plot.margin in `phone = ` keeps these box widths; a wider side
# margin there would bring the problem back and needs the width to match.
cwr_phone_theme <- function(width = 4.2) {
  side_margin <- 8   # points, left and right
  box_width <- unit(width, "in") - unit(2 * side_margin, "pt")
  theme(
    plot.title = element_textbox_simple(
      size = base_size * 1.0, face = "bold", lineheight = 1.1,
      width = box_width,
      margin = margin(0, 0, 5, 0)
    ),
    plot.subtitle = element_textbox_simple(
      size = base_size * 0.7, face = "bold", lineheight = 1.1,
      width = box_width,
      margin = margin(0, 0, 10, 0)
    ),
    plot.caption = element_textbox_simple(
      size = base_size * 0.6, colour = cowboysilver, lineheight = 1.1,
      width = box_width,
      margin = margin(t = 10)
    ),
    axis.text.y.right = element_text(hjust = 0, margin = margin(l = 6, r = 0)),
    plot.margin = margin(t = 8, r = side_margin, b = 8, l = side_margin)
  )
}

# Is this chart numbered? Every post's charts are, whatever the post type
# (Greg, 2026-10-14). rmarkdown::metadata is the page's own YAML as R sees it
# during the render: a post has `categories`, a standing page like Vital
# Statistics has none, and outside a render (a chart tried in the console)
# there is no metadata at all. Shared by cwr_figure() and cwr_interactive().
cwr_numbered <- function() {
  length(unlist(rmarkdown::metadata$categories)) > 0
}

# A chart drawn for the desktop column (8.3 in, 797 px) is shrunk to about
# 40% on a phone, so its text becomes unreadable however large it is drawn.
# Sites like Datawrapper solve this by redrawing the chart for the phone.
# cwr_figure() does the same with two PNGs:
#
#   figures/<id>.png        8.3 in wide, for screens 768 px and wider
#   figures/<id>-phone.png  4.2 in wide, for narrower screens
#
# and writes an HTML <picture> element so the browser picks the right one.
# The phone version is the same ggplot with the same text sizes, so text is
# about twice as large relative to the chart, and the title and subtitle are
# allowed to wrap.
#
# Use it in a chunk with `output: asis` (see the post template):
#
#   ```{r}
#   #| label: answered
#   #| output: asis
#   p <- ggplot(...) + ...
#   cwr_figure(p, "fig-answered",
#     alt = "Line chart showing ...",
#     height = 5, phone_height = 4.5)
#   ```
#
# Heights. A chart whose y axis is categories - every bar, lollipop and dot
# chart - leaves `height` and `phone_height` out, and cwr_figure() works them
# out so that every such chart, in every post, draws its rows at the same
# depth: `cwr_row_height` inches per row on a desktop, `cwr_phone_row_height`
# on a phone (see cwr_fit_height() below). A chart with more rows, more panels
# or more text above and below simply comes out taller. Give a height only to a
# chart with no category axis (a line chart, a map), or to override the rule
# for one chart on purpose.
#
# Every chart is numbered, in Snapshots as well as Deep dives (Greg,
# 2026-10-14; Snapshots used to go bare): a Quarto figure div carries the id,
# which renders as a plain "Figure 1" underneath and makes @fig-answered work
# in the prose. The number is also what the "Detailed table sources" table
# lists each chart's sources under, since the chart itself now names only the
# publisher (cwr_caption(details = )). Quarto produces the bare label by
# itself when the div holds no caption paragraph, and marks it
# .quarto-uncaptioned (styled in custom.scss). A standing page such as
# Vital Statistics, which has no `categories`, stays unnumbered, and so does
# a chart tried in the console. `number = TRUE` or `FALSE` overrides that for
# one chart.
#
# A tabset is one figure, and each tab a sub-figure of it, (a), (b), ...
# (Greg, 2026-10-14). The post wraps the tabset in a figure div of its own,
# written by hand, and each tab's chart names that div in `part_of`:
#
#   ::: {#fig-flows}
#   ::: panel-tabset
#   ### Kitchener
#   ```{r}
#   cwr_figure(p, "fig-flows-kitchener", part_of = "fig-flows", alt = ...)
#   ```
#   ...
#   :::
#   :::
#
# Quarto numbers the outer div ("Figure 3", under the tabs) and letters the
# charts inside it; "@fig-flows-kitchener" reads "Figure 3 (a)". `part_of`
# draws nothing itself - it tells the sources table that the tabs belong
# together, so tabs with the same sources share one row.
#
# `caption` is optional and usually left out: the source line is already drawn
# inside the chart by cwr_caption(), and the subtitle carries the explanation.
# Pass one only when a chart needs a note that does not belong in the image,
# such as a break in the series. `alt` is never optional - with no caption it
# is the only description a screen reader has.
#
# The PNGs live in the post's figures/ folder and are committed with the
# post, so a full site render never needs to re-run the R code.
#
# Running the chunk in RStudio instead of rendering puts both versions in the
# Plots pane, one page each, so the desktop and the phone chart can be compared
# with the pane's back and forward arrows. `draft_phone = TRUE` leaves the phone
# version on top instead of the desktop one. Nothing is written to the post
# while drafting.
#
# Five things are changed automatically for the phone version, because the
# panel is half as wide: titles wrap; right-hand axis labels move outside the
# panel (the templates tuck them inside, above the gridlines, which collides
# with the data on a narrow panel); category names longer than
# `phone_label_width` characters wrap, with deeper rows to hold them (see
# cwr_wrap_category_labels(); the desktop does the same past `label_width`);
# text drawn with geom_text/geom_label/cwr_label is scaled
# by phone_text_scale so value labels stay narrower than bars; and points
# are drawn at phone_point_scale of their size (cwr_shrink_phone_points()).
# Pass phone_point_scale = 1 to keep a chart's points at their desktop size.
# A sixth: years on the x axis are written the Economist's way, 2021, 26, 31
# (cwr_phone_year_labels()). A seventh: panels go in one column, each at least
# cwr_phone_min_panel tall (cwr_phone_one_column()). An eighth: a boxed
# column's heading moves to the bottom row, beside its box
# (cwr_phone_column_heading()).
# Anything else that only the phone version needs goes in `phone`, a list of
# ggplot pieces added to it with `+`, for example:
#   phone = list(scale_x_date(date_breaks = "2 years", date_labels = "%Y"))
#   phone = list(theme(legend.position = "none"))
# A picture whose phone version is a different drawing, not the same one with
# pieces added - a diagram laid out afresh for half the width - passes that
# drawing whole in `phone_version` (fig-closed-loop in water-usage-aggregates).
cwr_figure <- function(plot, id, alt, caption = NULL, number = NULL, part_of = NULL,
                       width = 8.3, height = NULL,
                       phone_width = 4.2, phone_height = NULL,
                       phone = list(), phone_version = NULL,
                       phone_text_scale = 0.8, phone_point_scale = 0.65, phone_gap = 1,
                       row_height = cwr_row_height,
                       phone_row_height = cwr_phone_row_height,
                       label_width = cwr_label_width,
                       phone_label_width = cwr_phone_label_width,
                       dpi = 288, draft_phone = FALSE) {
  stopifnot(str_detect(id, "^fig[a-z]?-"))   # fig-, or figa- for an Appendix A chart (posts/_metadata.yml)

  # Note keys in the title and subtitle match the numbered notes (chart_helpers.R)
  cwr_check_note_keys(plot, id)
  cwr_check_right_axis(plot, id)

  # Leader lines for value labels that need one (cwr_add_point_leaders() above)
  plot <- cwr_add_point_leaders(plot)
  # Points drawn over the zero line and other reference lines (above)
  plot <- cwr_points_over_lines(plot)
  # A legend in its own row starts at the plot area's left edge, its keys wide
  # enough for what they show, and one inside
  # the panel is drawn at the in-plot text size (both above)
  plot <- cwr_legend_defaults(plot)
  plot <- cwr_inside_legend_text(plot)

  # Posts are numbered, standing pages are not (cwr_numbered() below)
  number <- number %||% cwr_numbered()

  # The chart's sources, for the "Detailed table sources" table
  # (chart_helpers.R). A chart left unnumbered has no number to list them under.
  if (number) cwr_log_sources(plot, id, part_of)

  # Is this a render, or is somebody running the chunk in RStudio to see how the
  # chart looks?
  #
  # knitr.in.progress is the usual test: knitr sets it while it is knitting. On
  # its own it is wrong here, because RStudio runs a notebook chunk through
  # knitr too and so sets it as well. Testing that alone made running a chunk
  # look like a render: the chart was never drawn to look at, raw <picture> HTML
  # was printed instead, and - worse - the post's committed figures/ PNGs were
  # overwritten by a half-finished chart.
  #
  # rstudio.notebook.executing is the option RStudio sets for exactly this
  # distinction: it is TRUE while RStudio is running a chunk and unset during a
  # real render. So this is a render only when knitr is running and RStudio is
  # not the one running it.
  drafting <- !isTRUE(getOption("knitr.in.progress")) ||
    isTRUE(getOption("rstudio.notebook.executing"))

  # During a render, write next to the post: knitr runs with the post folder as
  # the working directory, and the relative path "figures/..." then works in the
  # HTML too. Drafting, the working directory is the project root instead, where
  # a figures/ folder does not belong and the committed PNGs must not be touched
  # by a half-finished chart - so a draft goes to a temporary folder that the
  # session throws away.
  out_dir <- if (drafting) file.path(tempdir(), "cwr-figures") else "figures"
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  desktop_file <- file.path(out_dir, paste0(id, ".png"))
  phone_file   <- file.path(out_dir, paste0(id, "-phone.png"))

  # Phone version: same plot, but titles wrap instead of running off the edge.
  # element_textbox_simple() (ggtext) is element_markdown() with word wrap.
  # theme() merges with what the plot already has, so only the named
  # properties change (the right-axis text keeps its size and vjust).
  phone_plot <- (phone_version %||% plot) + cwr_phone_theme(phone_width)

  # Per-chart phone adjustments supplied by the caller
  for (piece in phone) phone_plot <- phone_plot + piece
  # Panels in one column, one under the other (cwr_phone_one_column() above)
  phone_plot <- cwr_phone_one_column(phone_plot, id)
  # A boxed column's heading on the bottom row, beside its box (above)
  phone_plot <- cwr_phone_column_heading(phone_plot, phone_text_scale)
  # Years on the x axis in the Economist's style (2021, 26, 31)
  phone_plot <- cwr_phone_year_labels(phone_plot)
  # A lineyleft chart's room fitted to the phone: its numbers, end values and
  # margins (cwr_fit_left_axis(), left_axis.R); any other chart passes through
  phone_plot <- cwr_fit_left_axis(phone_plot, phone_width, phone_text_scale)
  # The first and last x ticks labelled, never bare minor ticks, a jammed label
  # dropped - measured on the phone, at its height when given (above)
  phone_plot <- cwr_label_end_ticks(phone_plot, id, phone_width, phone_height %||% 4.5, dpi)
  # A chart drawn with cwr_right_axis() keeps its numbers inside the panel,
  # right-aligned with the gridlines, on the phone too
  phone_plot <- cwr_phone_right_axis(phone_plot, phone_width)
  # The same for the phone, whose `phone` list may have moved the legend; one
  # inside the panel shrinks with the other in-plot text
  phone_plot <- cwr_legend_defaults(phone_plot)
  phone_plot <- cwr_inside_legend_text(phone_plot, phone_text_scale)

  # Long category names wrap - past 30 characters on the desktop, past 15
  # ("Crime in Canada") on the phone - which narrows the label column and
  # widens the plot (cwr_wrap_category_labels() above). A wrapped name needs a
  # deeper row, so that version's rows deepen, unless the chart set its own
  # row_height / phone_row_height, and its bars and tiles are thinned in step
  # further down so they stay the house thickness. Pass label_width = Inf or
  # phone_label_width = Inf to keep a chart's names on one line.
  desktop_wrap <- cwr_wrap_category_labels(plot, label_width)
  desktop_plot <- desktop_wrap$plot
  # A lineyleft chart's room fitted to the desktop (left_axis.R)
  desktop_plot <- cwr_fit_left_axis(desktop_plot, width)
  # The first and last x ticks labelled, a jammed label dropped - measured on the
  # desktop, at its height when given (cwr_label_end_ticks() above)
  desktop_plot <- cwr_label_end_ticks(desktop_plot, id, width, height %||% 5, dpi)
  desktop_thickness <- 1
  if (desktop_wrap$lines > 1 && missing(row_height)) {
    wrapped_depth <- cwr_wrapped_depth(desktop_wrap$lines, cwr_wrapped_row_height)
    desktop_thickness <- row_height / wrapped_depth
    row_height <- wrapped_depth
  }

  phone_wrap <- cwr_wrap_category_labels(phone_plot, phone_label_width)
  phone_plot <- phone_wrap$plot
  phone_thickness <- 1
  if (phone_wrap$lines > 1 && missing(phone_row_height)) {
    wrapped_depth <- cwr_wrapped_depth(phone_wrap$lines, cwr_phone_wrapped_row_height)
    phone_thickness <- phone_row_height / wrapped_depth
    phone_row_height <- wrapped_depth
  }

  # Heights not given are worked out from the rows (see cwr_fit_height() above).
  # The phone version is measured on its own, after its adjustments, because
  # they can change its shape - stacking side-by-side panels doubles the rows.
  # A chart with no category axis and no height given falls back to 5 in, and
  # 90% of that on a phone.
  if (is.null(height)) {
    height <- cwr_fit_height(desktop_plot, width, row_height, dpi) %||% 5
  }
  if (is.null(phone_height)) {
    phone_height <- cwr_fit_height(phone_plot, phone_width, phone_row_height, dpi) %||%
      (height * 0.9)
  }
  # A plot area at least cwr_min_plot_area / cwr_phone_min_plot_area tall,
  # however long the notes (cwr_hold_plot_area() above)
  height <- cwr_hold_plot_area(desktop_plot, width, height, cwr_min_plot_area, dpi)
  # (on the phone, at least cwr_phone_min_panel per row of stacked panels)
  phone_height <- cwr_hold_plot_area(phone_plot, phone_width, phone_height, cwr_phone_min_plot_area, dpi,
                                     per_panel = cwr_phone_min_panel)

  # No gridlines too far apart on the page, each version measured on its own
  # (cwr_fit_gridline_gaps() above); before the labels are placed, since they
  # are placed against the gridlines drawn
  desktop_plot <- cwr_fit_gridline_gaps(desktop_plot, width, height, dpi, "desktop")
  phone_plot <- cwr_fit_gridline_gaps(phone_plot, phone_width, phone_height, dpi, "phone")
  # A lineyleft chart fitted again to its final gridlines, and its end values
  # coloured or not on both versions at once (left_axis.R)
  desktop_plot <- cwr_fit_left_axis(desktop_plot, width)
  phone_plot <- cwr_fit_left_axis(phone_plot, phone_width, phone_text_scale)
  colour_option <- cwr_end_values_colour(desktop_plot, phone_plot, width, height, phone_width, phone_height,
                                         dpi, phone_text_scale, phone_point_scale)
  if (!is.null(colour_option)) on.exit(options(colour_option), add = TRUE)

  # Deeper rows (wrapped names, above) would draw thicker bars, since a bar's
  # thickness is a share of its row. Thin them by the same factor, in place,
  # the way the phone text is shrunk below: a bar's `width`, a tile's `height`.
  # Layers are shared by the desktop and phone plots, so each version sets its
  # own factor from the original before it is saved, and the original is put
  # back afterwards.
  thickness_param <- function(layer) {
    if (inherits(layer$geom, "GeomBar") && !is.null(layer$aes_params$width)) return("width")
    if (inherits(layer$geom, "GeomTile") && !is.null(layer$aes_params$height)) return("height")
    NA_character_
  }
  thick_layers <- keep(plot$layers, \(layer) !is.na(thickness_param(layer)))
  thick_params <- map_chr(thick_layers, thickness_param)
  original_thickness <- map2(thick_layers, thick_params, \(layer, param) layer$aes_params[[param]])
  set_thickness <- function(factor) {
    pwalk(list(thick_layers, thick_params, original_thickness),
          \(layer, param, value) layer$aes_params[[param]] <- value * factor)
  }
  on.exit(set_thickness(1), add = TRUE)

  # Line names from cwr_line_labels(), placed against each version's own
  # measurements (see cwr_fit_line_labels() above)
  line_labels <- cwr_fit_line_labels(desktop_plot, phone_plot, width, height,
                                     phone_width, phone_height, phone_text_scale,
                                     phone_point_scale = phone_point_scale, dpi = dpi)
  on.exit(line_labels$restore(), add = TRUE)
  # A map's labels from cwr_map_labels(), placed well inside their shapes and
  # sized on each version (cwr_fit_map_labels(), maps.R; cwr-charts rule 12a)
  map_labels <- cwr_fit_map_labels(desktop_plot, phone_plot, width, height,
                                   phone_width, phone_height, dpi, id)
  on.exit(map_labels$restore(), add = TRUE)

  set_thickness(desktop_thickness)
  line_labels$desktop()
  map_labels$desktop()
  # Panel headings the same distance above their top gridlines, the image
  # taller by the space added (cwr_even_heading_gaps() above)
  desktop_out <- cwr_even_heading_gaps(desktop_plot, width, height, dpi)
  # Bar labels inside their bars where they fit, measured on this drawing
  # (cwr_set_panel_mm() above)
  panel_option <- cwr_set_panel_mm(desktop_out$plot, width, desktop_out$height, dpi)
  on.exit(options(panel_option), add = TRUE)
  ggsave(desktop_file, desktop_out$plot, width = width, height = desktop_out$height,
         dpi = dpi, bg = "white", device = ragg::agg_png)
  # Every line's name close to its line, as drawn (see above)
  cwr_check_line_names(desktop_plot, id, "desktop", width, height, dpi)
  # Numbers in the plot in the same units as their axis (see above)
  cwr_check_label_units(desktop_plot, id, "desktop")
  # An added first or last x label clear of its neighbour (cwr_check_end_ticks() above)
  cwr_check_end_ticks(desktop_plot, id, "desktop", width, height, dpi)

  # Shrink text geoms for the phone. Layers are ggproto objects, which behave
  # like references: the phone plot and the desktop plot share them. So the
  # desktop PNG is saved first (above), the sizes are changed in place for the
  # phone PNG, and then put back so the caller's plot is left as it was.
  text_layers <- keep(phone_plot$layers, function(layer) {
    # GeomShadowText (cwr_label()) and GeomTextRepel (cwr_label_repel()) are
    # geoms of their own, not kinds of GeomText, so they have to be named here
    # or a haloed label would keep its desktop size
    inherits(layer$geom, c("GeomText", "GeomLabel", "GeomShadowText", "GeomTextRepel")) &&
      !is.null(layer$aes_params$size)
  })
  original_sizes <- map(text_layers, \(layer) layer$aes_params$size)
  restore_sizes <- function() {
    walk2(text_layers, original_sizes, \(layer, size) layer$aes_params$size <- size)
  }
  on.exit(restore_sizes(), add = TRUE)
  walk(text_layers, \(layer) layer$aes_params$size <- layer$aes_params$size * phone_text_scale)
  # Points smaller too, and put back the same way
  restore_points <- cwr_shrink_phone_points(phone_plot$layers, phone_point_scale)
  on.exit(restore_points(), add = TRUE)

  set_thickness(phone_thickness)
  line_labels$phone()
  map_labels$phone()
  # A gap written in data units is half as wide on a phone, where the same
  # scale is drawn across half the width, so a label nudged clear of its point
  # on a desktop can end up touching it. A chart writes such a gap as
  # `nudge * cwr_gap()` and passes `phone_gap`, the number the gap is
  # multiplied by while the phone version is drawn (2 keeps it the same
  # distance on the page). The aes is evaluated as the chart is saved, so
  # setting the option here reaches it. cwr.phone does the same for
  # cwr_on_phone(), for text that differs on the phone (a label wrapped), and
  # cwr.text_scale tells cwr_fits_inside() how much smaller the text is drawn.
  phone_gap_option <- options(cwr.gap = phone_gap, cwr.phone = TRUE, cwr.text_scale = phone_text_scale,
                               cwr.point_scale = phone_point_scale)
  phone_out <- cwr_even_heading_gaps(phone_plot, phone_width, phone_height, dpi)
  cwr_set_panel_mm(phone_out$plot, phone_width, phone_out$height, dpi)
  ggsave(phone_file, phone_out$plot, width = phone_width, height = phone_out$height,
         dpi = dpi, bg = "white", device = ragg::agg_png)
  cwr_check_line_names(phone_plot, id, "phone", phone_width, phone_height, dpi)
  cwr_check_label_units(phone_plot, id, "phone")
  cwr_check_end_ticks(phone_plot, id, "phone", phone_width, phone_height, dpi)
  options(phone_gap_option)
  options(panel_option)

  # Drafting, there is no document for the HTML below to go into, so cat()ing it
  # would print tags to the console and show no chart at all. Draw the PNGs into
  # the graphics device instead and they appear in RStudio's Plots pane.
  #
  # The finished PNG rather than the plot object on purpose: printing `plot`
  # would redraw it at whatever shape the pane happens to be, and this house
  # style pins label positions to a fixed size, so the pane would show a chart
  # with the labels in the wrong places. grid.raster draws what ragg actually
  # produced, at the real proportions. Use the Plots pane's zoom button to see
  # either one full size.
  #
  # Both versions are drawn, one page each, so running the chunk shows the
  # desktop chart and the phone chart without setting any argument. RStudio
  # records each page as its own plot, so the pane's back and forward arrows
  # move between them. Checking the phone version is not optional - it is the
  # one most readers see, and it is the one that breaks - so it should not need
  # asking for.
  #
  # Whichever is drawn last is the one left showing. `draft_phone` picks it:
  # FALSE (the default) leaves the desktop version on top with the phone version
  # one arrow back, TRUE swaps them.
  if (drafting) {
    if (requireNamespace("png", quietly = TRUE)) {
      order <- if (isTRUE(draft_phone)) c(desktop_file, phone_file) else c(phone_file, desktop_file)
      walk(order, function(file) {
        grid.newpage()
        grid.raster(png::readPNG(file))
      })
    } else {
      message('Install the "png" package to see the charts here: install.packages("png")')
    }
    message("Drafting, so nothing was written to the post. Both versions are in the ",
            "Plots pane - use its back and forward arrows to move between them.",
            "
  desktop: ", desktop_file,
            "
  phone:   ", phone_file)
    return(invisible(list(desktop = desktop_file, phone = phone_file, numbered = number)))
  }

  # The width attributes are the CSS-pixel sizes (inches x 96) so the browser
  # shows each image at its drawn size and only shrinks it if the column is
  # narrower. Escape quotes in the alt text so the HTML stays valid.
  alt <- str_replace_all(alt, '"', "&quot;")

  # Bootstrap's .figure-img adds margin-bottom: 0.5rem to separate an image from
  # the caption below it. With no caption that is just a gap, so the class only
  # goes on a numbered figure, which is the case that can carry one.
  img_class <- if (number) "img-fluid figure-img" else "img-fluid"

  picture <- paste0(
    "<picture>\n",
    '<source media="(max-width: 767px)" srcset="', phone_file, '" ',
    'width="', round(phone_width * 96), '" height="', round(phone_out$height * 96), '">\n',
    '<img src="', desktop_file, '" alt="', alt, '" class="', img_class, '" ',
    'width="', round(width * 96), '" height="', round(desktop_out$height * 96), '">\n',
    "</picture>\n"
  )

  if (number) {
    # A div named #fig-... is what makes Quarto number the chart and resolve
    # @fig-... in the prose. The last paragraph inside such a div becomes the
    # caption, so with no caption the div holds the picture alone and Quarto
    # renders the bare label by itself (marked .quarto-uncaptioned).
    cat("::: {#", id, "}\n", picture, sep = "")
    if (!is.null(caption)) cat("\n", caption, "\n", sep = "")
    cat(":::\n")
  } else {
    # No div: no number, no figure block, just the chart. A caption here is a
    # plain paragraph wearing Quarto's caption class so it is styled the same.
    cat(picture)
    if (!is.null(caption)) {
      cat('\n<p class="figure-caption">', caption, "</p>\n", sep = "")
    }
  }

  invisible(list(desktop = desktop_file, phone = phone_file, numbered = number))
}
