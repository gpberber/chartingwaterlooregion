# make_card.R
# Draws the Census Trends page's link image (the picture a link to the page
# shows on social media and in messages): the page's ten sections, set in the
# house blues and reds, over a faded chart from the page itself. Modelled on
# vital-statistics/R/make_card.R.
#
# Run from the project root, after the census-profile dataset is built,
# whenever the look should change:
#   Rscript census-trends/R/make_card.R
#
# Writes census-trends/images/card.png, 1200 x 630 pixels: the size the big
# link previews use (Facebook, LinkedIn, Bluesky, X).

here::i_am("census-trends/R/make_card.R")
library(here)
source(here("R", "theme_cwr.R"))   # the house colours, cwr_label()
source(here("datasets", "census-profile", "R", "load.R"))   # census_measures

# ---- The chart behind the words ------------------------------------------------
# Population as an index, first census = 100, for the Region, Ontario and
# Canada, as the page's first chart draws it (blue, silver, red), faded so it
# reads as texture rather than as data. It fills the whole card: no axes, no
# labels, only faint horizontal gridlines.
population <- census_measures |>
  filter(measure == "population", level %in% c("canada", "ontario", "region")) |>
  mutate(geo = factor(level, levels = c("canada", "ontario", "region"))) |>
  arrange(geo, year) |>
  mutate(index = value / first(value) * 100, .by = geo)

chart <- ggplot(population, aes(x = year, y = index, colour = geo)) +
  geom_hline(yintercept = seq(100, 150, by = 10), colour = "grey90", linewidth = 0.5) +
  geom_line(linewidth = 1.6, alpha = 0.3) +
  scale_colour_manual(values = c(canada = habsred, ontario = cowboysilver, region = dodgerblue),
                      guide = "none") +
  scale_x_continuous(expand = expansion(0)) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))

# ---- The words -------------------------------------------------------------------
# The page's ten sections (its ## headings), placed by hand in the open space
# above and below the lines, which rise from the bottom left to the upper
# right. Each word's left edge is at `x` and its middle at `y`, both as a share
# of the card's width and height. If the chart behind changes, check the
# placing again.
#
# Colours are the house blues and reds, full and 50% tints, alternating so no
# two neighbours match, with Population in the house silver, as on the Vital
# Statistics card. cwr_label() puts a white halo behind each word, so it stays
# readable where it does cross a line or gridline.
words <- tribble(
  ~word,         ~x,   ~y,    ~colour,
  "Population",  0.05, 0.87,  cowboysilver,
  "Homeownership", 0.55, 0.80, habsred,
  "Age",         0.30, 0.73,  dodgerblue,
  "Immigration", 0.05, 0.59,  as.character(habsred50),
  "Language",    0.38, 0.59,  as.character(dodgerblue50),
  "Households",  0.62, 0.17,  dodgerblue,
  "Dwellings",   0.68, 0.36,  as.character(habsred50),
  "Income",      0.10, 0.36,  habsred,
  "Education",   0.36, 0.20,  as.character(dodgerblue50),
  "Shelter costs", 0.12, 0.07, cowboysilver
)

text_layer <- ggplot(words, aes(x = x, y = y, label = word, colour = colour)) +
  cwr_label(family = "Inter", fontface = "bold", size = 9.5, hjust = 0, vjust = 0.5,
            bg.r = 0.08) +
  scale_colour_identity() +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = NA, colour = NA),
        panel.background = element_rect(fill = NA, colour = NA))

# ---- Together ---------------------------------------------------------------------
# patchwork lays the transparent text layer over the whole chart
card <- chart + inset_element(text_layer, left = 0, bottom = 0, right = 1, top = 1)

dir.create(here("census-trends", "images"), showWarnings = FALSE)
ragg::agg_png(here("census-trends", "images", "card.png"),
              width = 1200, height = 630, res = 150, background = "white")
print(card)
invisible(dev.off())
message("Wrote census-trends/images/card.png")
