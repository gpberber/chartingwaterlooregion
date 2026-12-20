# left_axis.R
# ---------------------------------------------------------------------------
# The lineyleft chart (Greg, 2026-12-11): a line chart over time with its
# value axis on the left, and each line ending in a dot with its latest value
# written just past the end of the gridlines. A stock chart of its own, beside
# ggline and its right-hand axis, which it does not replace. Two pieces:
#
#   cwr_end_values()   the dot at each line's end and its value
#   cwr_left_axis()    the numbers on the left, the cut axis, the room
#
# added after the scales, in that order, last before labs():
#
#   ggplot(plot_data, aes(x = year, y = rate, colour = place)) +
#     geom_line(linewidth = 0.8) +
#     scale_x_continuous(...) + scale_y_continuous(...) +
#     cwr_end_values() +
#     cwr_left_axis() +
#     labs(...)
#
# Sourced by R/theme_cwr.R, which every post sources in turn - so a post never
# names this file. cwr_figure() and cwr_interactive() (figures.R,
# interactive.R) fit each version through the functions at the end.
# ---------------------------------------------------------------------------

# ---- The left axis ----------------------------------------------------------
# cwr_left_axis() is cwr_right_axis() (right_axis.R) with its numbers on the
# other side, and it runs through the same code, so everything rule 6a
# decides is decided the same way: an axis from zero starts exactly at zero
# and labels it; one crossing zero labels it; one that does not reach zero is
# cut, with the house zig-zag under the lowest gridline and the baseline
# stopping short; an index's base (`index = 100`) plays zero's part; a
# gridline is added beyond data that run more than a quarter step past the
# outermost one; panels with a y scale each (facets, scales = "free_y") are
# cut panel by panel; two gridlines sharing a number warn. What differs:
#
# 1. The numbers sit inside the panel at the left, each cwr_number_gap
#    points above its gridline, as on the right (Greg, 2026-12-11: "Y labels
#    on grid lines, just like when they are on other end"), right-aligned in
#    a column as wide as the widest number that starts where the gridlines
#    start, so their digits line up as in a table. They are drawn by a layer
#    (GeomCwrLeftNumbers below) that reads each panel's gridlines as drawn,
#    so they follow whatever gridlines each version ends up with (rule 4d)
#    and every panel of a faceted chart carries its own.
# 2. On a cut axis the zig-zag sits under the numbers, centred under the
#    widest, and the baseline starts at the first data point and runs to the
#    panel's right edge (on the right axis it stops at the last).
# 3. The room (cwr_fit_left_axis() below): the first data point sits the
#    widest number plus 4 points of air in from the gridlines' start, so no
#    line runs into a number; the panel, its gridlines and the x axis end
#    cwr_end_past_mm past the last dot (as in the Globe and Mail's charts);
#    the image's right margin holds the end values, measured.
#
# `width` is the desktop image width in inches (cwr_figure()'s default), and
# `index` an index chart's base, as for cwr_right_axis().
cwr_left_axis <- function(width = 8.3, index = NULL) {
  structure(list(width = width, index = index, side = "left"), class = "cwr_right_axis")
}

# How far past the last dot the panel ends, in mm on the page: the same on
# every chart and both versions (Greg, 2026-12-11)
cwr_end_past_mm <- 2

# The share of the panel's width the numbers' room may take before the render
# warns: past it they squeeze the lines (four-digit numbers on a phone). The
# fix is the one rule 1c gives: rescale the axis (thousands) and say so in the
# subtitle.
cwr_left_number_share <- 0.2

# The leftmost x any layer draws at: the first point of a line (a layer with
# no x, like geom_hline(), is skipped), as cwr_data_right() finds the last
cwr_data_left <- function(built) {
  built$data |>
    map(\(layer) {
      left <- if ("xmin" %in% names(layer)) layer$xmin else layer$x
      left <- as.numeric(left)
      if (any(is.finite(left))) min(left[is.finite(left)]) else NA_real_
    }) |>
    unlist() |>
    min(na.rm = TRUE)
}

# The numbers, drawn in each panel from its own gridlines as drawn: each at
# its gridline's height, lifted cwr_number_vjust() as the right axis's are,
# right-aligned at the width of the panel's widest number
GeomCwrLeftNumbers <- ggproto("GeomCwrLeftNumbers", Geom,
  required_aes = character(0),
  draw_key = draw_key_blank,
  draw_panel = function(data, panel_params, coord, size = 12, colour = "grey30", family = "") {
    breaks <- panel_params$y$get_breaks()
    labels <- as.character(panel_params$y$get_labels())
    shown <- is.finite(breaks) & !is.na(labels) & labels != ""
    if (!any(shown)) return(zeroGrob())
    spots <- coord$transform(
      data.frame(x = panel_params$x$continuous_range[1], y = breaks[shown]), panel_params
    )
    width_mm <- max(cwr_text_mm(labels[shown], size / .pt))
    textGrob(
      labels[shown], x = unit(width_mm, "mm"), y = unit(spots$y, "npc"),
      hjust = 1, vjust = cwr_number_vjust(size),
      gp = gpar(col = colour, fontsize = size, fontfamily = family)
    )
  }
)

# The marks of a cut axis on the left (GeomCwrCutMarks, right_axis.R, calls
# this for side = "left"): the house zig-zag - three strokes running down,
# 6 pt wide and 7.5 pt high - centred under the panel's widest number and
# between the panel's bottom and the lowest gridline; and the baseline from
# the first data point (`spot$x`) to the panel's right edge, lifted half its
# width so the panel's edge does not clip it
cwr_left_cut_marks <- function(spot, panel_params, lift, zig_colour, base_colour, base_lwd, number_size) {
  labels <- as.character(panel_params$y$get_labels())
  labels <- labels[!is.na(labels) & labels != ""]
  centre_pt <- if (length(labels)) max(cwr_text_mm(labels, number_size / .pt)) * .pt / 2 else 0
  grid::gList(
    grid::segmentsGrob(
      x0 = unit(spot$x, "npc"), x1 = unit(1, "npc"), y0 = lift, y1 = lift,
      gp = grid::gpar(col = base_colour, lwd = base_lwd, lineend = "butt")
    ),
    grid::polylineGrob(
      x = unit(0, "npc") + unit(centre_pt + c(-3, 3, -3, 3), "pt"),
      y = unit(spot$y / 2, "npc") + unit(c(3.75, 1.25, -1.25, -3.75), "pt"),
      gp = grid::gpar(col = zig_colour, lwd = 1.4, linejoin = "mitre")
    )
  )
}

# The cut-axis marks on a one-panel chart, as a GeomCwrCutMarks layer (the
# right axis draws them with annotation_custom(), which cannot see the
# numbers' width), and the theme's x axis line switched off for them
cwr_left_cut_layer <- function(plot, built, theme_now, lowest) {
  dated_x <- inherits(built$layout$panel_scales_x[[1]], "ScaleContinuousDate")
  as_x <- if (dated_x) as.Date else identity
  baseline <- calc_element("axis.line.x.bottom", theme_now)
  plot +
    layer(
      geom = GeomCwrCutMarks, stat = "identity", position = "identity",
      data = tibble(start = as_x(cwr_data_left(built)), lowest = lowest),
      mapping = aes(x = start, y = lowest), inherit.aes = FALSE, show.legend = FALSE,
      params = list(
        zig_colour = calc_element("axis.text.y.left", theme_now)$colour,
        base_colour = baseline$colour,
        base_lwd = baseline$linewidth * .pt,
        side = "left",
        number_size = calc_element("axis.text.y.left", theme_now)$size
      )
    ) +
    theme(axis.line.x.bottom = element_blank())
}

# The end of ggplot_add.cwr_right_axis() for the left side: the numbers layer
# in place of the axis's own numbers, the panel drawing past its edges (the
# top number sits above the top gridline, and the end values lie outside the
# panel), and the room fitted for the desktop version (cwr_figure() fits each
# version again as it draws it)
cwr_left_axis_finish <- function(plot, theme_now, width) {
  number_text <- calc_element("axis.text.y.left", theme_now)
  plot <- plot +
    layer(
      geom = GeomCwrLeftNumbers, stat = "identity", position = "identity",
      data = data.frame(cwr_left_numbers = 1), mapping = aes(), inherit.aes = FALSE,
      show.legend = FALSE,
      params = list(size = number_text$size, colour = number_text$colour,
                    family = number_text$family %||% cwr_font())
    ) +
    theme(axis.text.y.left = element_blank(), axis.ticks.y.left = element_blank())
  coords <- plot$coordinates
  if (identical(class(coords)[1], "CoordCartesian")) {
    plot <- suppressMessages(plot + coord_cartesian(
      xlim = coords$limits$x, ylim = coords$limits$y, expand = coords$expand, clip = "off"
    ))
  }
  # Remembered for cwr_fit_left_axis() and cwr_measure_panel() (figures.R);
  # `meta` is ggplot2's slot for a plot's own notes, kept as layers are added
  plot@meta$cwr_left_axis <- list(size = number_text$size)
  cwr_fit_left_axis(plot, width)
}

# ---- The end values -------------------------------------------------------
# cwr_end_values() ends each line in a dot (`size`, shrunk on the phone like
# every point) with its latest value beside it, written from exactly where
# the gridlines end (Greg, 2026-12-11), level with its dot. It takes the
# chart's own x, y and colour, so it is added with nothing to fill in.
#
# - Only lines that reach the chart's last x get a dot and a value: a line
#   that stops earlier would have its value printed far from its end.
# - The values carry one more decimal than the axis numbers as drawn, after
#   shared zeros come off (Greg, 2026-12-11): a whole-number axis gets 4.5, an
#   axis to one decimal gets 1.93. The axis's scale (thousands) is read off
#   its own numbers, so a value is in the axis's units (rule 1c). `labels`, a
#   function of the values, replaces this for a chart that needs its own.
# - Values that would overlap on the page are pushed apart just enough (their
#   figures' height plus 1.5 mm between centres), each touching run kept
#   centred on its own dots; values that don't touch never move.
# - Colour (Greg, 2026-12-11): the values are grey30 and plain, unless the
#   values need help to be told apart - two end dots overlap on the page, or
#   two values had to be pushed apart - when every value takes its line's
#   colour, in bold. Judged on both versions as drawn: either one crowded
#   colours both (cwr_end_values_colour() below).
cwr_end_values <- function(size = 2.2, labels = NULL) {
  list(
    layer(
      stat = StatCwrEnds, geom = GeomPoint, position = "identity", mapping = NULL, data = NULL,
      inherit.aes = TRUE, show.legend = FALSE, params = list(size = size, na.rm = TRUE)
    ),
    layer(
      stat = StatCwrEnds, geom = GeomCwrEndValues, position = "identity", mapping = NULL, data = NULL,
      inherit.aes = TRUE, show.legend = FALSE,
      params = list(size = label_size, dot_size = size, labels = labels, na.rm = TRUE)
    )
  )
}

# Each line's last figure, panel by panel, for the lines that reach the
# chart's last x
StatCwrEnds <- ggproto("StatCwrEnds", Stat,
  required_aes = c("x", "y"),
  compute_layer = function(self, data, params, layout) {
    data <- data[is.finite(data$x) & is.finite(data$y), , drop = FALSE]
    if (nrow(data) == 0) return(data)
    last <- max(data$x)
    data |>
      slice_max(x, by = c(PANEL, group), with_ties = FALSE) |>
      filter(abs(x - last) < 1e-9 * max(1, abs(last)))
  }
)

# The values' grey when they need no colour
cwr_end_value_grey <- "grey30"

# The end values written out: one more decimal than the axis numbers shown,
# in the axis's scale, read off its gridlines (`breaks`) and their numbers
# (`labels`)
cwr_end_value_labels <- function(values, breaks, labels) {
  labels <- as.character(labels)
  shown <- is.finite(breaks) & !is.na(labels) & labels != ""
  breaks <- breaks[shown]
  labels <- labels[shown]
  decimals <- max(0, replace_na(str_length(str_extract(labels, "(?<=\\.)\\d+")), 0))
  nonzero <- which(breaks != 0)[1]
  axis_scale <- if (is.na(nonzero)) 1 else
    as.numeric(str_remove_all(labels[nonzero], "[^0-9.]")) / abs(breaks[nonzero])
  minus <- any(str_detect(labels, "−"))
  number(values, scale = axis_scale, accuracy = 10^-(decimals + 1), big.mark = ",",
         style_negative = if (minus) "minus" else "hyphen")
}

# The values for one panel as drawn: grob with the dots' places in npc,
# finished at draw time (makeContent below), when the panel's size on the
# page is known
GeomCwrEndValues <- ggproto("GeomCwrEndValues", Geom,
  required_aes = c("x", "y"),
  default_aes = aes(colour = "grey30"),
  draw_key = draw_key_blank,
  draw_panel = function(data, panel_params, coord, size = 3.5, dot_size = 2.2, labels = NULL,
                        na.rm = FALSE) {
    if (nrow(data) == 0) return(zeroGrob())
    spots <- coord$transform(data, panel_params)
    text <- if (is.function(labels)) labels(data$y) else
      cwr_end_value_labels(data$y, panel_params$y$get_breaks(), panel_params$y$get_labels())
    gTree(
      x_npc = spots$x, y_npc = spots$y, text = text, colour = data$colour,
      size = size, dot_size = dot_size, cl = "cwr_end_values"
    )
  }
)

# Where the values go, in mm from the panel's bottom, and whether they are
# crowded: any two dots overlapping (centres closer than a dot is wide, as
# cwr_points_overlap() judges dumbbells) or any values pushed apart. `size`
# is the text size and `dot` the dots' size, as drawn on this version.
cwr_end_value_spots <- function(x_mm, y_mm, size, dot) {
  radius <- 0.375 * (dot * .pt + 0.5 * .stroke / 2) * 25.4 / 72.27
  overlap <- length(x_mm) > 1 && any(dist(cbind(x_mm, y_mm)) < 2 * radius)
  # centres at least the figures' height (Inter's 0.7275 of the text size)
  # plus 1.5 mm apart
  gap <- 0.7275 * size + 1.5
  o <- order(y_mm)
  v <- y_mm[o]
  run <- cumsum(c(1, diff(v) >= gap))
  placed <- v
  for (r in unique(run)) {
    k <- which(run == r)
    if (length(k) == 1) next
    stacked <- v[k[1]] + (seq_along(k) - 1) * gap
    placed[k] <- stacked - (mean(stacked) - mean(v[k]))
  }
  out <- y_mm
  out[o] <- placed
  list(y_mm = out, crowded = overlap || anyDuplicated(run) > 0)
}

# Finishes the values at draw time, in the panel's own viewport: its size in
# mm, so the push and the overlap are judged on the page of the version being
# drawn. The phone's smaller text and dots come from the options cwr_figure()
# and cwr_interactive() set while they draw it.
makeContent.cwr_end_values <- function(x) {
  width_mm <- convertWidth(unit(1, "npc"), "mm", valueOnly = TRUE)
  height_mm <- convertHeight(unit(1, "npc"), "mm", valueOnly = TRUE)
  phone <- cwr_on_phone()
  size <- x$size * (if (phone) getOption("cwr.text_scale", 1) else 1)
  dot <- x$dot_size * (if (phone) getOption("cwr.point_scale", 1) else 1)
  fit <- cwr_end_value_spots(x$x_npc * width_mm, x$y_npc * height_mm, size, dot)
  # A trial drawing by cwr_end_values_colour() only records what it finds
  probe <- getOption("cwr.end_values_probe")
  if (!is.null(probe)) probe$crowded <- isTRUE(probe$crowded) || fit$crowded
  coloured <- getOption("cwr.end_values_coloured", fit$crowded)
  text <- textGrob(
    x$text, x = unit(1, "npc"), y = unit(fit$y_mm, "mm"), hjust = 0, vjust = 0.5,
    gp = gpar(
      col = if (coloured) x$colour else cwr_end_value_grey,
      fontface = if (coloured) "bold" else "plain",
      fontsize = size * .pt, fontfamily = cwr_font()
    )
  )
  setChildren(x, gList(text))
}
registerS3method("makeContent", "cwr_end_values", makeContent.cwr_end_values,
                 envir = asNamespace("grid"))

# The widest end value on a version, in mm, bold (the wider face), at that
# version's text size; 0 on a chart without them
cwr_end_values_width <- function(plot, built, text_scale = 1) {
  i <- which(map_lgl(plot$layers, \(layer) inherits(layer$geom, "GeomCwrEndValues")))
  if (length(i) == 0) return(0)
  layer <- plot$layers[[i[1]]]
  data <- built$data[[i[1]]]
  if (nrow(data) == 0) return(0)
  labels <- layer$geom_params$labels
  texts <- data |>
    split(data$PANEL, drop = TRUE) |>
    map(\(d) {
      p <- built$layout$panel_params[[as.integer(d$PANEL[1])]]
      if (is.function(labels)) labels(d$y) else cwr_end_value_labels(d$y, p$y$get_breaks(), p$y$get_labels())
    }) |>
    unlist()
  size <- (layer$geom_params$size %||% label_size) * text_scale
  max(cwr_text_mm(texts, size, fontface = "bold"))
}

# Whether the values are coloured, decided once for both versions (Greg,
# 2026-12-11: either version crowded colours both): each version is drawn
# once into a throwaway device, its values recording whether they were
# crowded, and the answer is set as the option the real drawings read.
# Returns the option's old value, for the caller to put back; NULL (no
# change) on a chart without end values.
cwr_end_values_colour <- function(desktop_plot, phone_plot, width, height, phone_width, phone_height,
                                  dpi, phone_text_scale, phone_point_scale) {
  has_values <- some(desktop_plot$layers, \(layer) inherits(layer$geom, "GeomCwrEndValues"))
  if (!has_values) return(NULL)
  trial <- function(plot, w, h, phone) {
    found <- new.env()
    found$crowded <- FALSE
    old <- options(cwr.end_values_probe = found, cwr.end_values_coloured = NULL, cwr.phone = phone,
                   cwr.text_scale = phone_text_scale, cwr.point_scale = phone_point_scale)
    previous_device <- dev.cur()
    file <- tempfile(fileext = ".png")
    ragg::agg_png(file, width = w, height = h, units = "in", res = dpi)
    on.exit({
      dev.off()
      if (previous_device > 1) dev.set(previous_device)
      unlink(file)
      options(old)
    })
    grid.newpage()
    grid.draw(ggplotGrob(plot))
    found$crowded
  }
  crowded <- trial(desktop_plot, width, height, FALSE) || trial(phone_plot, phone_width, phone_height, TRUE)
  options(cwr.end_values_coloured = crowded)
}

# ---- Fitting each version ---------------------------------------------------
# Sets a lineyleft chart's room for the version about to be drawn, `width`
# inches wide, with its in-plot text at `text_scale` (the phone's 0.8). Run
# by cwr_left_axis() for the desktop, and by cwr_figure() and
# cwr_interactive() for each version, before its heights are worked out and
# again once its gridlines are final (rule 4d can change the numbers). Any
# other chart passes through.
#
# 1. The right margin holds the widest end value plus the chart's side
#    margin, so the values end as far from the image's edge as the chart
#    starts from the other; side-by-side panels are spaced as widely. The
#    title, subtitle and caption boxes are narrowed to match, keeping their
#    spacing (their width is the image less both margins, theme_cwr()).
# 2. The x scale's expansion: the first data point the widest number plus 4
#    points in from the gridlines' start, the panel's end cwr_end_past_mm
#    past the last. The panel's width is the image less the margins, shared
#    between side-by-side panels, as cwr_right_axis() works it out.
# 3. Panel headings start where the lines start, the same widest number plus
#    4 points in, so a heading does not sit right on top of the panel's top
#    number (Greg, 2026-12-11, Fig 1a in rental-market: chosen over centred
#    headings, which leave the left edge the title and source line share).
cwr_fit_left_axis <- function(plot, width, text_scale = 1) {
  meta <- tryCatch(plot@meta$cwr_left_axis, error = \(e) NULL)
  if (is.null(meta)) return(plot)
  built <- ggplot_build(plot)
  if (!inherits(built$layout$panel_scales_x[[1]], "ScaleContinuous")) return(plot)
  theme_now <- complete_theme(plot$theme)

  # 1. Margin for the values
  plot_margin <- calc_element("plot.margin", theme_now)
  side <- as.numeric(plot_margin[4])
  value_pt <- cwr_end_values_width(plot, built, text_scale) * .pt
  right <- side + value_pt
  columns <- max(built$layout$layout$COL)
  spacing <- value_pt + side
  box <- unit(width, "in") - unit(side + right, "pt")
  narrower <- \(name) {
    element <- calc_element(name, theme_now)
    if (!inherits(element, "element_blank")) element$width <- box
    element
  }
  plot <- plot + theme(
    plot.margin = margin(t = as.numeric(plot_margin[1]), r = right, b = as.numeric(plot_margin[3]), l = side),
    plot.title = narrower("plot.title"),
    plot.subtitle = narrower("plot.subtitle"),
    plot.caption = narrower("plot.caption")
  )
  if (columns > 1) plot <- plot + theme(panel.spacing.x = unit(spacing, "pt"))

  # 2. Room for the numbers on the left, and just past the last dot
  numbers <- built$layout$panel_params |>
    map(\(panel) as.character(panel$y$get_labels())) |>
    unlist() |>
    purrr::discard(\(label) is.na(label) | label == "")
  if (length(numbers) == 0) return(plot)
  before <- max(cwr_text_mm(numbers, meta$size / .pt)) * .pt + 4

  # 3. The panel headings moved in by the same amount, the theme's other
  # margins kept (a chart with no facets has no heading, and this does nothing)
  strip <- calc_element("strip.text", theme_now)
  if (!inherits(strip, "element_blank")) {
    kept <- as.numeric(strip$margin)
    strip$margin <- margin(t = kept[1], r = kept[2], b = kept[3], l = before)
    plot <- plot + theme(strip.text = strip)
  }

  past <- cwr_end_past_mm * .pt
  panel_pt <- (width * 72.27 - side - right - (columns - 1) * (if (columns > 1) spacing else 0)) / columns
  first <- cwr_data_left(built)
  last <- cwr_data_right(built)
  limits <- as.numeric(built$layout$panel_scales_x[[1]]$get_limits())
  share <- (before + past) / panel_pt
  if (!is.finite(last - first) || last <= first || share >= 1) return(plot)
  # The panel's whole range W, from (last - first) = W * (1 - share), and the
  # additions either side of the scale's limits that put the data there
  span <- (last - first) / (1 - share)
  x_scale <- plot$scales$get_scales("x")
  x_scale <- if (is.null(x_scale)) built$layout$panel_scales_x[[1]]$clone() else x_scale$clone()
  x_scale$expand <- c(0, before / panel_pt * span - (first - limits[1]),
                      0, past / panel_pt * span - (limits[2] - last))
  plot <- suppressMessages(plot + x_scale)

  if (before / panel_pt > cwr_left_number_share) {
    cat(
      "WARNING - cwr_left_axis(): the axis numbers (", str_flatten_comma(unique(numbers)), ") take ",
      round(before / panel_pt * 100), "% of the panel's width on a ", width, " in version. ",
      "Rescale the axis (for example to thousands) and say so in the subtitle.\n",
      sep = "", file = stderr()
    )
  }
  plot
}

# Boxes around the left-axis numbers of one panel, in data units, for
# cwr_line_labels() to keep line names off (Greg, 2026-12-11: "1.2" and
# "2 BR" side by side read as one), with 1.5 mm clear to their right (the
# house space between neighbouring labels, rule 3k) and 0.5 mm above and
# below. NULL on any other chart. Called by cwr_measure_panel() (figures.R)
# with the panel it measured.
cwr_left_number_boxes <- function(plot, params, width_mm, height_mm) {
  meta <- tryCatch(plot@meta$cwr_left_axis, error = \(e) NULL)
  if (is.null(meta)) return(NULL)
  breaks <- params$y$get_breaks()
  labels <- as.character(params$y$get_labels())
  shown <- is.finite(breaks) & !is.na(labels) & labels != ""
  if (!any(shown)) return(NULL)
  x_per_mm <- diff(params$x.range) / width_mm
  y_per_mm <- diff(params$y.range) / height_mm
  number_mm <- max(cwr_text_mm(labels[shown], meta$size / .pt))
  gap_mm <- cwr_number_gap / .pt
  figure_mm <- cwr_figure_height * meta$size / .pt
  tibble(
    left = params$x.range[1],
    right = params$x.range[1] + (number_mm + 1.5) * x_per_mm,
    bottom = breaks[shown] + (gap_mm - 0.5) * y_per_mm,
    top = breaks[shown] + (gap_mm + figure_mm + 0.5) * y_per_mm
  )
}
