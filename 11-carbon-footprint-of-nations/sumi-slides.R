# SUMI, THE PRESENTATION
# The slides for the class (slides.html), made from slides-template.html.
# The numbers and the charts of the slides are computed here from the data,
# so that they are the same of the piece. The piece (sumi.html, made before
# by sumi-sound.R) and the images are written inside slides.html in base64,
# so that the slides work alone, without the other files.

source("sumi.R")

# the seconds of the history in the piece, as in sumi-sound.R
duration <- 120

# the year of birth of the slide "Born in ...?"
born <- 2000

# ---------- the scroll alone, for the first and the last slide ----------

# the same plot of the image, cut around the scroll: the cord and the nail
# are inside, the title, the legend and the caption are outside
scroll <- last_plot() +
  coord_equal(xlim = c(27, 73), ylim = c(-1, 83), expand = FALSE) +
  labs(title = NULL, subtitle = NULL, caption = NULL) +
  theme(plot.margin = margin(0, 0, 0, 0))
scroll_file <- tempfile(fileext = ".png")
ggsave(scroll_file, scroll, width = 46 * 0.0739, height = 84 * 0.0739, dpi = 300)

# the same scroll with the inks of the places, for the slide that shows both:
# the image is made again with the other inks, and then the fuels come back
inks_show <- "place"
source("sumi.R")
unlink("sumi-place.png")                              # of this image only the scroll is used, inside the slides
scroll_place <- last_plot() +
  coord_equal(xlim = c(27, 73), ylim = c(-1, 83), expand = FALSE) +
  labs(title = NULL, subtitle = NULL, caption = NULL) +
  theme(plot.margin = margin(0, 0, 0, 0))
scroll_place_file <- tempfile(fileext = ".png")
ggsave(scroll_place_file, scroll_place, width = 46 * 0.0739, height = 84 * 0.0739, dpi = 300)
inks_show <- "fuel"
source("sumi.R")

# ---------- the conventional chart: the CO2 of each year ----------

# the chart is drawn on a sheet 1000 wide: the years from left to right, and
# the CO2 from the line of the base (300) up to the highest year (30)
chart <- world |>
  mutate(
    i = row_number(),
    x = (i - 0.5) / years * 1000,
    y = 300 - 270 * co2 / max(co2)
  )
point <- function(x, y) paste0(round(x, 1), ",", round(y, 1))
curve <- paste0("M", paste(point(chart$x, chart$y), collapse = " L"))

# the years written under the base
labels <- tibble(year = c(1750, 1800, 1850, 1900, 1950, 2000, last_year)) |>
  mutate(
    x = (year - min(world$year) + 0.5) / years * 1000,
    anchor = case_when(year == min(year) ~ "start", year == max(year) ~ "end", TRUE ~ "middle")
  )
axis <- paste0('<text x="', round(labels$x, 1), '" y="322" text-anchor="', labels$anchor, '">', labels$year, "</text>", collapse = "\n      ")

# ---------- the same chart cut in four parts of the same area ----------

# each part goes from the year after a quartile to the next quartile
parts <- quarters |>
  mutate(
    from = lag(i, default = -1) + 2,
    to = i + 1,
    gap = to - from + 1,
    left = (from - 1) / years * 1000,
    right = to / years * 1000,
    shade = rep(c(0.07, 0.2), 2)
  )

band <- function(from, to, left, right, shade) {
  inside <- chart |> filter(i >= from, i <= to)
  points <- c(point(left, 300), point(left, inside$y[1]), point(inside$x, inside$y), point(right, tail(inside$y, 1)), point(right, 300))
  paste0('<polygon class="band" opacity="', shade, '" points="', paste(points, collapse = " "), '"/>')
}
bands <- paste(pmap_chr(list(parts$from, parts$to, parts$left, parts$right, parts$shade), band), collapse = "\n      ")

# under each part: how many years it lasted, and a red mark where it ends
gaps <- parts |>
  mutate(label = if_else(row_number() == 1, paste(gap, "years"), as.character(gap)))
gaps <- paste0(
  '<text class="gap" x="', round((gaps$left + gaps$right) / 2, 1), '" y="326" text-anchor="middle">', gaps$label, "</text>",
  '<line class="mark" x1="', round(gaps$right, 1), '" y1="291" x2="', round(gaps$right, 1), '" y2="309"/>',
  collapse = "\n      "
)

# the seconds between two strokes of the gong in the piece
waits <- round(diff(c(0, quarters$i / years * duration)))

# ---------- the numbers of the other slides ----------

# after one minute, half of the piece: the year of the brush and the CO2 emitted until then
middle <- years / 2
middle_year <- min(world$year) + middle
middle_share <- world$cumulative_co2[middle] / total * 100

# who was born in a year: the CO2 emitted from that year to today
born_share <- (total - world$cumulative_co2[world$year == born - 1]) / total * 100

# who held the brush: the five countries that emitted the most since the first year, and all the others together
holders <- countries |>
  filter(year == last_year) |>
  slice_max(cumulative_co2, n = 5) |>
  transmute(country = if_else(country == "United Kingdom", "UK", country), share = cumulative_co2 / total)
holders <- bind_rows(holders, tibble(country = "all the others", share = 1 - sum(holders$share))) |>
  mutate(
    right = cumsum(share) * 1000,
    left = lag(right, default = 0),
    shade = c(0.85, 0.6, 0.42, 0.3, 0.2, 0.07),
    y = rep(c(134, 32), 3)                            # the names are written one under the bar and one above
  )
brush_bar <- paste0(
  '<rect class="band" opacity="', holders$shade, '" x="', round(holders$left, 1), '" y="50" width="', round(holders$right - holders$left - 2, 1), '" height="46"/>',
  '<text class="name" x="', round((holders$left + holders$right) / 2, 1), '" y="', holders$y, '" text-anchor="middle">', holders$country, " ", round(holders$share * 100), "%</text>",
  collapse = "\n      "
)

# ---------- the file ----------

fill <- function(page, key, value) gsub(key, as.character(value), page, fixed = TRUE)

# a file written in base64, to be put inside the page
inside <- function(file) str_remove_all(jsonlite::base64_enc(read_file_raw(file)), "\\s")

# the image of the video of the ensō: inside the page if it can be downloaded, otherwise from YouTube
thumbnail <- "https://i.ytimg.com/vi/iu50_rS_Y7M/hqdefault.jpg"
thumbnail_file <- tempfile(fileext = ".jpg")
if (!inherits(try(download.file(thumbnail, thumbnail_file, mode = "wb", quiet = TRUE), silent = TRUE), "try-error")) {
  thumbnail <- paste0("data:image/jpeg;base64,", inside(thumbnail_file))
}

read_file("slides-template.html") |>
  fill("__RED__", vermilion) |>
  fill("__COAL__", ink_of[["coal"]]) |>
  fill("__OIL__", ink_of[["oil"]]) |>
  fill("__GAS__", ink_of[["gas"]]) |>
  fill("__OTHER__", ink_of[["other"]]) |>
  fill("__FIRST__", min(world$year)) |>
  fill("__LAST_VALUE__", format(round(max(world$co2) / 1000, 1), nsmall = 1)) |>
  fill("__LAST__", last_year) |>
  fill("__YEARS__", years) |>
  fill("__HALF__", half_year) |>
  fill("__CURVE__", curve) |>
  fill("__AXIS__", axis) |>
  fill("__BANDS__", bands) |>
  fill("__GAPS__", gaps) |>
  fill("__GAP1__", parts$gap[1]) |>
  fill("__GAP4__", parts$gap[4]) |>
  fill("__WAIT1__", waits[1]) |>
  fill("__WAIT2__", waits[2]) |>
  fill("__WAIT3__", waits[3]) |>
  fill("__WAIT4__", waits[4]) |>
  fill("__MIDDLE_YEAR__", middle_year) |>
  fill("__MIDDLE_SHARE__", format(round(middle_share, 1), nsmall = 1)) |>
  fill("__BRUSH__", brush_bar) |>
  fill("__HOLDER1__", holders$country[1]) |>
  fill("__SHARE1__", round(holders$share[1] * 100)) |>
  fill("__BORN_SHARE__", round(born_share)) |>
  fill("__BORN__", born) |>
  fill("__SCROLL_PLACE__", paste0("data:image/png;base64,", inside(scroll_place_file))) |>
  fill("__SCROLL__", paste0("data:image/png;base64,", inside(scroll_file))) |>
  fill("__THUMBNAIL__", thumbnail) |>
  fill("__PIECE__", inside("sumi.html")) |>
  write_file("slides.html")
