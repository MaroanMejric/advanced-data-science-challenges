# SUMI
# Sumi is the black ink of Japanese painting, and it is made of soot: the
# carbon that is left when something burns. This is a hanging scroll with an
# enso, the circle of Zen painting, drawn in one stroke that cannot be
# corrected. The scroll hangs and the ink is still wet: where the brush is
# heavy with ink, the ink runs down the paper and spreads into it.
#   - POSITION: the brush goes clockwise from 1750 to today, and every year
#     takes the same arc of the circle;
#   - TONE of the stroke: from a grey wash to black in proportion to the CO2
#     emitted by the world until that year. The soft edge of the wet ink
#     grows with the same number. Four small red marks show where a quarter,
#     a half, three quarters and all the CO2 of today had been emitted;
#   - DRIPS: the ink runs down the scroll in drips that hang at the same
#     distance from one another. Each drip belongs to the years that the
#     brush paints from that drip to the next one, and how far it runs is the
#     CO2 emitted by the world in one year, on average, in those years;
#   - INK of a drip: what was burnt. From the top: coal (black), oil
#     (indigo), gas (pale blue), cement and flaring (ochre). Each piece is as
#     long as its CO2. The same drips can also show where it was burnt;
#   - RED SUN: its area is the warming caused by the CO2 emitted so far.
# The stroke has always the same width and the drips too. The scroll, the dry
# streaks of the brush and the small waves of the drips are decorations.

library(tidyverse)

# Our World in Data, CO2 and Greenhouse Gas Emissions (https://github.com/owid/co2-data)
url <- "https://raw.githubusercontent.com/owid/co2-data/master/owid-co2-data.csv"

# a local copy is kept to avoid downloading the file at every run
if (!file.exists("owid-co2-data.csv")) download.file(url, "owid-co2-data.csv", mode = "wb")

co2 <- read_csv("owid-co2-data.csv", show_col_types = FALSE)

# the world, year by year
world <- co2 |>
  filter(country == "World", !is.na(co2)) |>
  select(year, co2, cumulative_co2, population)

# the countries (the regions and the groups of countries have no ISO code of 3 letters)
countries <- co2 |>
  filter(!is.na(iso_code), nchar(iso_code) == 3)

last_year <- max(world$year)
total <- max(world$cumulative_co2)

# white background, title at the top left
theme_art <- function() {
  theme_void() +
    theme(
      plot.background = element_rect(fill = "white", color = NA),
      plot.title = element_text(face = "bold", size = 20, color = "#1F1F1F"),
      plot.subtitle = element_text(size = 11, color = "grey40", margin = margin(t = 5, b = 10)),
      plot.caption = element_text(size = 7, color = "grey45", hjust = 0, lineheight = 1.5,
                                  margin = margin(t = 10)),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.margin = margin(22, 22, 18, 22)
    )
}

set.seed(1750)

# The inks of a drip are the fuels. If `inks_show` is "place" before this
# script is run, they are the places where the CO2 was emitted (Europe, North
# America, Asia, rest of the world) and the image is saved with another name
by_place <- exists("inks_show") && inks_show == "place"

years <- nrow(world)
gap <- 0.8           # distance between two drips
turn <- 325          # degrees of the circle taken by the stroke
first_angle <- 190   # the brush touches the paper on the left
centre_x <- 50
centre_y <- 59
radius <- 11.5
thick <- 3.4         # width of the stroke
longest <- 45        # how far a drip runs for the CO2 of the highest year
drip_width <- 0.42
sun_radius <- 4.2    # radius of the sun at its largest
vermilion <- "#C8372D"

# the tone of the stroke: 0.60 is a grey wash, 0.03 is black
tone <- function(lost) 0.60 - 0.57 * lost

# the inks of the drips
ink_of <- c(coal = "#111111", oil = "#2F3E5C", gas = "#8497AE", other = "#C8B594")

# what the world burnt in each year (million tonnes of CO2). Cement, flaring
# and the other industrial processes are put together
burnt <- co2 |>
  filter(country == "World", !is.na(co2)) |>
  transmute(
    year,
    coal = coalesce(coal_co2, 0),
    oil = coalesce(oil_co2, 0),
    gas = coalesce(gas_co2, 0),
    other = coalesce(cement_co2, 0) + coalesce(flaring_co2, 0) + coalesce(other_industry_co2, 0),
    cumulative_co2,
    warming = temperature_change_from_co2      # degrees, from 1851 to 2024
  )

# where the CO2 was emitted in each year (million tonnes): Europe, North
# America, Asia and all the rest of the world, which is also the ships and
# the planes between countries. The page can show the drips in this way
places <- co2 |>
  filter(country %in% c("Europe", "North America", "Asia")) |>
  select(year, country, co2) |>
  pivot_wider(names_from = country, values_from = co2) |>
  right_join(world |> select(year, world = co2), by = "year") |>
  arrange(year) |>
  transmute(
    year,
    europe = coalesce(Europe, 0),
    america = coalesce(`North America`, 0),
    asia = coalesce(Asia, 0),
    rest = pmax(world - europe - america - asia, 0)
  )

half_year <- world |> filter(cumulative_co2 >= total / 2) |> slice_head(n = 1) |> pull(year)

# the years in which a quarter, a half, three quarters and all the CO2 of
# today had been emitted (i counts the years from the first one)
quarters <- world |>
  mutate(i = row_number() - 1, done = floor(4 * cumulative_co2 / total + 1e-9)) |>
  filter(done > lag(done, default = 0)) |>
  select(year, i, done)

# the brush: where it is at a moment (in years from the beginning), and the
# moment at which it is above a point x of one of the two edges of the stroke
angle_at <- function(t) (first_angle - turn * t / years) * pi / 180
inner <- radius - thick / 2
outer <- radius + thick / 2
turn_time <- first_angle / turn * years     # the brush is at the rightmost point of the circle
above <- function(x, edge, lower) {
  angle <- acos((x - centre_x) / edge) * 180 / pi
  (first_angle + if_else(lower, angle, -angle)) * years / turn
}

# the CO2 emitted until a moment, and the CO2 per year between two moments
emitted <- function(values, t) approx(0:years, c(0, cumsum(values)), xout = t)$y
yearly <- function(values, from, to) (emitted(values, to) - emitted(values, from)) / (to - from)

unit <- longest / max(world$co2)                # linear, from zero: the length of one million tonnes in a year

# The drips. In the upper half of the circle the ink runs down from the inner
# edge of the stroke, in the lower half from the outer edge. A drip hangs
# every `gap`, and it belongs to the years painted from it to the next drip
end_x <- centre_x + outer * cos(angle_at(years))
drips <- bind_rows(
  tibble(lower = FALSE, x = seq(centre_x - inner + gap / 2, centre_x + inner - 0.6 * gap, by = gap)),
  tibble(lower = TRUE, x = rev(seq(end_x + 0.6 * gap, centre_x + outer - 0.3 * gap, by = gap)))
) |>
  mutate(
    edge = if_else(lower, outer, inner),
    anchor = above(x, edge, lower),             # the moment at which the brush arrives above the drip
    top = centre_y + if_else(lower, -1, 1) * sqrt(edge^2 - (x - centre_x)^2)
  ) |>
  group_by(lower) |>
  mutate(
    from = if_else(row_number() == 1, if_else(lower, turn_time, 0), anchor),
    to = lead(anchor)
  ) |>
  ungroup() |>
  mutate(
    to = coalesce(to, if_else(lower, as.double(years), turn_time)),
    drip = row_number(),
    # million tonnes of CO2 per year, on average, in the years of the drip
    coal = yearly(burnt$coal, from, to),
    oil = yearly(burnt$oil, from, to),
    gas = yearly(burnt$gas, from, to),
    other = yearly(burnt$other, from, to),
    # the same CO2 by the place where it was emitted
    europe = yearly(places$europe, from, to),
    america = yearly(places$america, from, to),
    asia = yearly(places$asia, from, to),
    rest = yearly(places$rest, from, to),
    co2 = coal + oil + gas + other,
    lost = emitted(world$co2, to) / sum(world$co2),
    length = unit * co2,
    # where the first three inks end along the drip (the fourth ends at the tip)
    end_coal = unit * (if (by_place) europe else coal),
    end_oil = end_coal + unit * (if (by_place) america else oil),
    end_gas = end_oil + unit * (if (by_place) asia else gas),
    wave = runif(n(), 8, 14),                   # decoration: the drips are not perfectly straight
    phase = runif(n(), 0, 2 * pi)
  )

# the ink comes out of the edge of the stroke: no point of a drip is above it
limit <- function(x, lower) {
  centre_y + if_else(lower, -1, 1) *
    sqrt(pmax((if_else(lower, outer - 0.05, inner + 0.05))^2 - (x - centre_x)^2, 0))
}

# the outline of a drip: a neck where it leaves the stroke, a small bead and
# a round tip. The tip is exactly as low as the length of the drip
outline <- drips |>
  filter(length > 0.05) |>
  expand_grid(k = 0:160) |>
  mutate(
    s = -1.6 + (length + 1.6) * k / 160,        # how far the ink has run (it starts inside the stroke)
    run = pmax(s, 0),
    centre = x + 0.16 * sin(2 * pi * run / wave + phase) * pmin(run / 3, 1),
    neck = 1 + 0.6 * pmin(length / 1.2, 1) * exp(-run / 0.35),
    bead = 1 + 0.5 * pmin(pmax((length - 2) / 2, 0), 1) * exp(-((length - run - 0.45) / 0.4)^2),
    round = pmin(0.3, length / 2),
    tip = sqrt(pmax(0, 1 - pmax(0, (run - (length - round)) / round)^2)),
    half = drip_width / 2 * neck * bead * tip,
    left = centre - half,
    right = centre + half,
    y_left = pmin(top - s, limit(left, lower)),
    y_right = pmin(top - s, limit(right, lower))
  )

# how much of the next ink there is at a point of a drip: 0 before the
# border, 1 after it, and a soft passage in between, as when ink is diluted
soft <- function(run, border, before, after) {
  width <- pmax(pmin(0.8, 0.8 * before, 0.8 * after), 1e-6)
  if_else(after > 1e-9, pmin(pmax((run - border) / width + 0.5, 0), 1), 0)
}

mixed <- function(to_oil, to_gas, to_other) {
  parts <- col2rgb(ink_of) / 255
  channel <- function(c) {
    ((parts[c, "coal"] * (1 - to_oil) + parts[c, "oil"] * to_oil) * (1 - to_gas) + parts[c, "gas"] * to_gas) * (1 - to_other) +
      parts[c, "other"] * to_other
  }
  rgb(channel(1), channel(2), channel(3))
}

# a drip is drawn in thin slices, each one with its ink
slices <- outline |>
  group_by(drip) |>
  mutate(
    next_left = lead(left), next_right = lead(right), next_y_left = lead(y_left), next_y_right = lead(y_right),
    here = (run + lead(run)) / 2
  ) |>
  ungroup() |>
  filter(!is.na(next_left)) |>
  mutate(
    colour = mixed(
      soft(here, end_coal, end_coal, length - end_coal),
      soft(here, end_oil, end_oil - end_coal, length - end_oil),
      soft(here, end_gas, end_gas - end_oil, length - end_gas)
    ),
    slice = row_number(),
    # the slices overlap a little, to leave no gaps
    low_left = next_y_left - 0.3 * (y_left - next_y_left),
    low_right = next_y_right - 0.3 * (y_right - next_y_right)
  )

slices <- bind_rows(
  slices |> transmute(slice, colour, corner = 1, x = left, y = y_left),
  slices |> transmute(slice, colour, corner = 2, x = right, y = y_right),
  slices |> transmute(slice, colour, corner = 3, x = next_right, y = low_right),
  slices |> transmute(slice, colour, corner = 4, x = next_left, y = low_left)
) |>
  arrange(slice, corner)

# the wet ink spreads into the paper: a soft edge around the drips, stronger
# when more CO2 has been emitted
wet <- expand_grid(outline |> filter(s >= 0), tibble(wider = c(1.7, 2.6), strength = c(0.09, 0.05)))
wet <- bind_rows(
  wet |> transmute(drip, lower, wider, alpha = strength * lost, order = k, x = centre - half * wider, y = top - s),
  wet |> transmute(drip, lower, wider, alpha = strength * lost, order = 400 - k, x = centre + half * wider, y = top - s)
) |>
  mutate(y = pmin(y, limit(x, lower))) |>
  arrange(drip, wider, order)

# the stroke: many bristles one next to the other, that follow the circle
steps <- tibble(t = seq(0, years, by = 0.2)) |>
  mutate(
    angle = angle_at(t),
    lost = approx(0:years, c(0, world$cumulative_co2 / total), xout = t)$y
  )

bristles <- tibble(
  bristle = 1:150,
  offset = seq(-thick / 2 + 0.08, thick / 2 - 0.08, length.out = 150),
  side = abs(offset) / (thick / 2),          # 0 in the middle of the stroke, 1 at its edges
  ink_left = rnorm(150, 0, 0.5),             # some bristles carry less ink
  # each bristle leaves its own tone, and the bristles that are close leave a similar one
  shade = 0.05 * sin(5.1 * offset + 1.3) + 0.035 * sin(12.7 * offset + 0.4) + 0.05 * (runif(150) - 0.5),
  # years after which the bristle touches the paper: the brush lands with its
  # middle first, so the beginning of the stroke is round
  late = 4 * side^2.5 + runif(150, 0, 0.8),
  lift = 8 * runif(150)^1.5                  # years before the end at which it leaves the paper
)

brush <- expand_grid(bristles, steps) |>
  mutate(
    # the dry streaks: long, thin, more frequent where the ink is pale and at the edges
    dry = sin(3 * angle + 4 * offset + 1) + sin(7 * angle - 9 * offset + 2) + 0.6 * sin(17 * angle + 23 * offset) + ink_left <
      -2.9 + 0.8 * (1 - lost) + 0.6 * side^6,
    inked = !dry & t >= late & t <= years - lift,
    # where the brush touches the paper the stroke is a little wider
    spread = 1 + 0.22 * exp(-(t / 5)^2),
    r = radius + offset * spread + 0.04 * sin(9 * angle + 5 * offset),
    x = centre_x + r * cos(angle),
    y = centre_y + r * sin(angle),
    colour = grey(pmin(pmax(tone(lost) + shade * (0.3 + tone(lost)), 0.02), 0.8))
  ) |>
  group_by(bristle) |>
  mutate(piece = cumsum(!inked)) |>
  ungroup() |>
  filter(inked)

# the soft edge of the stroke
halo <- expand_grid(steps, tibble(out = c(0.15, 0.45, 0.8, -0.15, -0.45, -0.8), strength = rep(c(0.16, 0.09, 0.045), 2))) |>
  mutate(
    r = radius + sign(out) * thick / 2 + out,
    x = centre_x + r * cos(angle),
    y = centre_y + r * sin(angle),
    alpha = strength * lost
  )

# the red sun: the last value of the warming is of 2024
warming <- burnt |> filter(!is.na(warming)) |> slice_tail(n = 1)
circle <- tibble(a = seq(0, 2 * pi, length.out = 181))
sun <- expand_grid(circle, tibble(wider = c(1.12, 1.06, 1), alpha = c(0.12, 0.25, 1))) |>
  mutate(x = centre_x + sun_radius * wider * cos(a), y = centre_y + sun_radius * wider * sin(a))

# the years written inside the circle: the red ones are the half and today
marks <- world |>
  mutate(i = row_number() - 1) |>
  filter(year %in% c(1750, 1800, 1850, 1900, 1950, half_year, last_year)) |>
  mutate(
    angle = (first_angle - turn * (i + 0.5) / years) * pi / 180,
    r = radius - thick / 2 - 2.5,
    colour = if_else(year %in% quarters$year, vermilion, "grey45")
  )

# a small red mark on the inner edge of the stroke at a quarter, a half,
# three quarters and all the CO2 of today
red_marks <- quarters |>
  mutate(angle = angle_at(i + 0.5), from = radius - thick / 2 - 0.35, to = from - 0.8)

scale_co2 <- 10000                                    # million tonnes per year of the drip of the legend
scale_length <- unit * scale_co2
legend <- tibble(ink = names(ink_of), colour = ink_of, y = 68 - 3 * (0:3),
                 label = if (by_place) c("Europe", "North America", "Asia", "rest of the world") else c("coal", "oil", "gas", "cement and flaring"))

ggplot() +
  # the scroll: the cord, the nail, the paper and its two rods (decoration)
  annotate("path", x = c(40, 50, 60), y = c(79, 82, 79), color = "#7A6657", linewidth = 0.25) +
  annotate("point", x = 50, y = 82.05, color = "#3A2D26", size = 0.9) +
  annotate("rect", xmin = 30, xmax = 70, ymin = 2, ymax = 78.4, fill = "#FAF7F0", color = "#E4DDCC", linewidth = 0.2) +
  annotate("rect", xmin = 29, xmax = 71, ymin = 78, ymax = 79, fill = "#4A3B32") +
  annotate("rect", xmin = 28.6, xmax = 71.4, ymin = 1, ymax = 2.5, fill = "#4A3B32") +
  # the sun
  geom_polygon(data = sun, aes(x, y, group = wider, alpha = alpha), fill = vermilion) +
  annotate("text", x = centre_x, y = centre_y, label = paste0("+", format(round(warming$warming, 1), nsmall = 1), " °C"),
           size = 2.3, fontface = "bold", color = "white") +
  # the ink
  geom_path(data = halo, aes(x, y, group = out, alpha = alpha), color = "black", linewidth = 0.55) +
  geom_polygon(data = wet, aes(x, y, group = interaction(drip, wider), alpha = alpha), fill = "black") +
  geom_polygon(data = slices, aes(x, y, group = slice, fill = colour)) +
  geom_path(data = brush, aes(x, y, group = interaction(bristle, piece), color = colour), linewidth = 0.13, lineend = "round") +
  geom_text(data = marks, aes(centre_x + r * cos(angle), centre_y + r * sin(angle), label = year, color = colour), size = 1.9) +
  geom_segment(data = red_marks, aes(x = centre_x + from * cos(angle), y = centre_y + from * sin(angle),
                                     xend = centre_x + to * cos(angle), yend = centre_y + to * sin(angle)),
               color = vermilion, linewidth = 0.26) +
  # the writing and the seal of the painter: "carbon dioxide" and "sumi", ink
  annotate("text", x = 64.5, y = 17.5, label = "二\n酸\n化\n炭\n素", family = "Yu Gothic", size = 2.3, color = "grey35", lineheight = 1.05) +
  annotate("tile", x = 64.5, y = 7.6, width = 4, height = 4, fill = vermilion) +
  annotate("text", x = 64.5, y = 7.5, label = "墨", family = "Yu Gothic", fontface = "bold", size = 4.5, color = "white") +
  # the legend: the inks and the length
  annotate("text", x = 5, y = 72, label = if (by_place) "Inks: where it was burnt" else "Inks: what was burnt", hjust = 0, size = 2.1, color = "grey35") +
  geom_segment(data = legend, aes(x = 5, xend = 8, y = y, yend = y, color = colour), linewidth = drip_width * 1.877, lineend = "round") +
  geom_text(data = legend, aes(x = 9.5, y = y, label = label), hjust = 0, size = 2.1, color = "grey35") +
  annotate("segment", x = 6.5, xend = 6.5, y = 14 + scale_length, yend = 14 + drip_width / 2, color = "#111111",
           linewidth = drip_width * 1.877, lineend = "round") +
  annotate("text", x = 8.2, y = 14 + scale_length / 2, label = "10 billion tonnes\nof CO₂ in a year",
           hjust = 0, size = 2.1, color = "grey35", lineheight = 1.25) +
  scale_colour_identity() +
  scale_fill_identity() +
  scale_alpha_identity() +
  coord_equal(xlim = c(0, 100), ylim = c(0, 80), expand = FALSE, clip = "off") +
  labs(
    title = "Sumi",
    subtitle = paste0("CO₂ emissions of the world (", min(world$year), "–", last_year, ")"),
    caption = paste0(
      "Brush: one year, one arc. Tone: the CO₂ emitted so far. Red marks: the quartiles of today’s CO₂ (half in ", half_year, ")\n",
      "Drips: the average CO₂ per year of the years until the next drip. Inks: ", if (by_place) "where it was burnt" else "what was burnt", ". Red sun: the warming so far (estimate, ", warming$year, ")\n",
      "The writing says carbon dioxide, the seal says sumi: Japanese ink, made of soot. Data: Our World in Data"
    )
  ) +
  theme_art()

ggsave(if (by_place) "sumi-place.png" else "sumi.png", width = 8, height = 8, dpi = 300)
