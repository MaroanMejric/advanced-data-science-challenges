# SUMI, THE SOUND AND THE PAGE
# While the brush of sumi.R paints the circle and the ink runs down, the
# sound tells the same story. All the notes are in the Japanese "in" scale
# (A, B flat, D, E, F), dark and sad.
#   - CHORD: each ink has its own long note, and the note is as loud as the
#     CO2 that the ink emits in the year: coal is the low A, oil is E, gas is
#     B flat, cement and flaring are D. At the beginning there is only coal;
#   - KOTO: one note per year, and the note is the change from the year
#     before. The home note (A) means that the world emitted as much as the
#     year before; for every 3% more the note is one step higher in the
#     scale, for every 3% less one step lower. So the crises are low notes
#     and the years of fast growth are high notes;
#   - GONG: it sounds every time another quarter of the CO2 of today has
#     been emitted. The strokes get closer and closer;
#   - HIGH NOTE: the voice of the red sun. It is as loud as the warming
#     caused by the CO2 emitted so far.
# The history lasts two minutes. After the last year there are no data: the
# gong rings out and the sound fades slowly.
# The page can also go back, from the last year to the first one: for that
# way there is a second sound, with the same notes in the opposite order.
# Decorations: the echo of the room, the softer repeated notes of the koto,
# and the other sounds that step back for a moment when the gong is struck.

source("sumi.R")

# ---------- the time and the tools ----------

duration <- 120     # seconds of the history: every year lasts the same
rate <- 22050L      # samples per second

# the sample at which a year begins
onset <- function(year_number) as.integer(round((year_number - 1) / years * duration * rate)) + 1L

# add a sound to a track, starting from a sample
mix <- function(track, sound, from) {
  to <- min(from + length(sound) - 1L, length(track))
  if (to >= from) track[from:to] <- track[from:to] + sound[seq_len(to - from + 1L)]
  track
}

# write whole numbers between -32768 and 32767 in a WAV file (mono, 16 bit)
save_wav <- function(values, file) {
  wav <- file(file, "wb")
  writeBin(charToRaw("RIFF"), wav)
  writeBin(as.integer(36 + 2 * length(values)), wav, size = 4, endian = "little")
  writeBin(charToRaw("WAVEfmt "), wav)
  writeBin(16L, wav, size = 4, endian = "little")
  writeBin(c(1L, 1L), wav, size = 2, endian = "little")
  writeBin(as.integer(c(rate, 2 * rate)), wav, size = 4, endian = "little")
  writeBin(c(2L, 16L), wav, size = 2, endian = "little")
  writeBin(charToRaw("data"), wav)
  writeBin(as.integer(2 * length(values)), wav, size = 4, endian = "little")
  writeBin(values, wav, size = 2, endian = "little")
  close(wav)
}

# after the last year the sound fades in fourteen seconds
ending <- 14
samples <- as.integer(rate * (duration + ending))
time <- (seq_len(samples) - 1) / rate
eight <- (seq_len(8 * rate) - 1) / rate          # eight seconds, to measure the strength of a note

# the value of the current year at each instant: after the last year it stays
hold <- function(values) {
  approx(seq_len(years) - 0.5, values, xout = pmin(time / duration, 1) * years, rule = 2)$y
}

# ---------- the chord of the inks ----------

# a pure sound. Each frequency begins at a different point of its wave, so
# that many pure sounds together never rise all at the same instant
pure <- function(freq, t) sin(2 * pi * (freq * t + (0.618 * freq) %% 1))

# a long soft note: three voices that are almost in tune, as in a choir, so
# that the note moves a little but never goes away, and some overtones that
# make it warm
voice <- function(freq, apart, overtones, t) {
  sound <- numeric(length(t))
  for (h in seq_along(overtones)) {
    sound <- sound + overtones[h] * (
      pure(h * freq, t) + 0.35 * pure(h * (freq + apart), t) + 0.25 * pure(h * (freq - apart - 0.125), t)
    )
  }
  sound
}

# the four notes. Coal is the lowest and the heaviest: it has more overtones
notes <- list(
  coal = \(t) 0.5 * voice(55, 0.125, 1, t) + voice(110, 0.25, c(1, 0.5, 0.28, 0.14, 0.07), t),
  oil = \(t) voice(164.75, 0.375, c(1, 0.4, 0.15, 0.06), t),
  gas = \(t) voice(233.125, 0.5, c(1, 0.3, 0.1), t),
  other = \(t) voice(293.625, 0.625, c(1, 0.25, 0.08), t)
)
# the strength of each note, to give the same loudness to the same CO2
strength <- map_dbl(notes, \(note) sqrt(mean(note(eight)^2)))

# the CO2 of each ink in each year, on the same scale
levels <- burnt |> transmute(across(c(coal, oil, gas, other), \(x) x / max(world$co2)))

breath <- function(t) 1 + 0.1 * sin(2 * pi * 0.25 * t)

# ---------- the high note of the sun ----------

# the warming begins in 1851, and the last year repeats the value of the year before
last_warming <- warming
degrees <- burnt |>
  mutate(warming = coalesce(warming, if_else(year > last_warming$year, last_warming$warming, 0))) |>
  pull(warming)

# a thin note above all the others (an E, three octaves above the note of
# oil), made of three voices almost in tune: it shimmers as hot air
shimmer <- function(t) (pure(1318.5, t) + 0.5 * pure(1319.25, t) + 0.5 * pure(1317.375, t)) / 2

# ---------- the koto ----------

# the "in" scale: step 0 is the A of 110 Hz
japanese <- c(0, 1, 5, 7, 8)
key <- function(step) 110 * 2^((12 * (step %/% 5) + japanese[step %% 5 + 1]) / 12)

# a plucked string (the method of Karplus and Strong): the string is pulled
# near one of its ends and left, and at every wave its shape becomes a
# little smoother and weaker
pluck <- function(freq, seconds = 4) {
  wave <- round(rate / freq)                           # the samples of one wave
  place <- seq_len(wave) / wave
  shape <- if_else(place < 0.15, place / 0.15, (1 - place) / 0.85)
  width <- max(2, round(wave / 16))                    # the finger is soft: the corner is smoothed
  shape <- as.numeric(stats::filter(shape, rep(1 / width, width), circular = TRUE))
  shape <- shape - mean(shape)
  keep <- min(1, 10^(-3 / (freq * seconds)) / cos(pi * freq / rate))
  string <- as.numeric(stats::filter(
    c(shape, numeric(as.integer(1.1 * seconds * rate))),
    c(numeric(wave - 1), keep / 2, keep / 2),
    method = "recursive"
  ))
  # the string is read at the speed that gives the right note, a little
  # faster at the beginning, when the finger pulls it
  t <- seq(0, seconds, by = 1 / rate)
  speed <- freq * (wave + 0.5) / rate * (1 + 0.01 * exp(-t / 0.04))
  sound <- approx(seq_along(string), string, xout = 1 + cumsum(speed))$y
  sound <- sound * pmin(t / 0.002, 1) * pmin((seconds - t) / 0.3, 1)
  sound / max(abs(sound))
}

# The melody of the data: one note per year. Step 10 is the home note, the A
# of 440 Hz: the world emits as much as the year before. Every 3% more is one
# step up, every 3% less is one step down. A note that repeats the note of
# the year before is softer, so that the ear follows the changes (decoration)
home <- 10
change <- world$co2 / lag(world$co2) - 1
score <- tibble(year_number = seq_len(years), step = home + coalesce(round(change / 0.03), 0)) |>
  mutate(loud = if_else(step == lag(step, default = -1), 0.6, 1))

# ---------- the gong ----------

# a bronze bell: a low sound with overtones that are not in tune. Each
# overtone has a twin that is almost equal, and the two together beat slowly.
# The first instant is the blow of the wooden beam
gong <- function(seconds = 14) {
  set.seed(4)
  t <- seq(0, seconds, by = 1 / rate)
  freq <- 110 * c(1, 2, 2.4, 3, 4, 5.2, 6.6, 8.3)
  loud <- c(0.5, 1, 0.8, 0.7, 0.6, 0.45, 0.3, 0.2)
  fade <- c(8, 6.5, 5.5, 4.5, 3.5, 2.6, 1.9, 1.3)
  twin <- c(0.4, 0.5, 0.7, 0.9, 1.1, 1.3, 1.6, 2)
  sound <- numeric(length(t))
  for (k in seq_along(freq)) {
    sound <- sound + loud[k] * exp(-t / fade[k]) * (sin(2 * pi * freq[k] * t) + 0.6 * sin(2 * pi * (freq[k] + twin[k]) * t))
  }
  blow <- as.numeric(stats::filter(runif(length(t), -1, 1), rep(1 / 8, 8), circular = TRUE)) * exp(-t / 0.04)
  sound <- (sound / max(abs(sound)) + 1.5 * blow) * pmin(t / 0.006, 1) * pmin((seconds - t) / 2, 1)
  sound / max(abs(sound))
}

# ---------- the room ----------

# the koto and the gong sound in a large room: every sound comes back from
# the walls for about three seconds, weaker and darker (decoration). The
# walls are random: I tried some rooms and I kept the one that gives about
# the same strength to all the notes of the koto
set.seed(1)
room <- local({
  t <- seq(0, 3.2, by = 1 / rate)
  walls <- as.numeric(stats::filter(rnorm(length(t)), rep(1 / 6, 6), circular = TRUE)) * exp(-t / 0.42)
  walls <- c(numeric(as.integer(0.025 * rate)), walls)
  # on average a long sound comes back from the walls as loud as it is
  walls / sqrt(6 * sum(walls^2))
})
resound <- function(sound) {
  size <- nextn(length(sound) + length(room))
  back <- fft(fft(c(sound, numeric(size - length(sound)))) * fft(c(room, numeric(size - length(room)))), inverse = TRUE)
  Re(back)[seq_along(sound)] / size
}

# ---------- the music ----------

chord_level <- 0.4
heat_level <- 0.06
koto_level <- 0.28
gong_level <- 1
room_level <- 0.35

# The piece, in one of the two ways of the page. Forward the years are
# played from the first one to the last one. Going back they are played from
# the last one to the first one: the chord and the high note follow the
# years in that order, each note of the koto and each stroke of the gong
# sound when the brush arrives at their year
compose <- function(back) {
  played <- function(values) if (back) rev(values) else values
  # the sample at which the brush arrives at a year
  begins <- function(year_number) onset(if (back) years - year_number + 1 else year_number)

  # the chord of the inks and the high note of the sun
  chord <- numeric(samples)
  for (ink in names(notes)) {
    chord <- chord + hold(played(levels[[ink]])) * notes[[ink]](time) / strength[[ink]]
  }
  chord <- chord * breath(time)
  heat <- hold(played(degrees / last_warming$warming)) * shimmer(time)

  # the koto
  melody <- numeric(samples)
  for (i in seq_len(nrow(score))) {
    melody <- mix(melody, score$loud[i] * pluck(key(score$step[i])), begins(score$year_number[i]))
  }

  # the gong is struck at the year in which a quarter is completed
  struck <- numeric(samples)
  aside <- rep(1, samples)
  for (i in quarters$i) {
    struck <- mix(struck, gong(), begins(i + 1))
    # the other sounds step back for a moment, to let the gong be heard (decoration)
    since <- time - (begins(i + 1) - 1) / rate
    aside <- aside * (1 - 0.55 * pmin(pmax(since, 0) / 0.03, 1) * exp(-pmax(since, 0) / 2.5))
  }

  near <- koto_level * melody * aside + gong_level * struck
  music <- (chord_level * chord + heat_level * heat) * aside + near + room_level * resound(near)
  # after the last year of the way there are no data: the sound fades slowly
  music * cos(pi / 2 * pmin(pmax((time - duration) / ending, 0), 1))^2
}

music <- compose(back = FALSE)
music_back <- compose(back = TRUE)
volume <- 26000 / max(abs(c(music, music_back)))
save_wav(as.integer(round(music * volume)), "sumi.wav")
save_wav(as.integer(round(music_back * volume)), "sumi-back.wav")

# the numbers that the page needs to draw the same picture of the image
piece <- list(
  turn = turn, first_angle = first_angle, centre_x = centre_x, centre_y = centre_y,
  radius = radius, thick = thick, drip_width = drip_width, sun_radius = sun_radius,
  unit = unit,
  inks = unname(ink_of),
  fuels = list(coal = round(burnt$coal, 1), oil = round(burnt$oil, 1), gas = round(burnt$gas, 1), other = round(burnt$other, 1)),
  places = list(europe = round(places$europe, 1), america = round(places$america, 1), asia = round(places$asia, 1), rest = round(places$rest, 1)),
  warming = round(degrees, 4),
  warming_max = last_warming$warming,
  # the drips: where each one hangs, its years, and the CO2 per year of each ink in those years
  drips = list(
    x = round(drips$x, 4), lower = drips$lower,
    from = round(drips$from, 4), anchor = round(drips$anchor, 4), to = round(drips$to, 4),
    coal = round(drips$coal, 2), oil = round(drips$oil, 2), gas = round(drips$gas, 2), other = round(drips$other, 2),
    europe = round(drips$europe, 2), america = round(drips$america, 2), asia = round(drips$asia, 2), rest = round(drips$rest, 2),
    wave = round(drips$wave, 4), phase = round(drips$phase, 4)
  ),
  bristles = list(
    offset = round(bristles$offset, 4), ink_left = round(bristles$ink_left, 4), shade = round(bristles$shade, 4),
    late = round(bristles$late, 3), lift = round(bristles$lift, 3)
  ),
  marks = list(index = marks$i, year = marks$year, red = marks$year %in% quarters$year),
  # the years of the gong: a quarter, a half, three quarters and all the CO2 of today
  gongs = list(index = quarters$i, year = quarters$year)
)

# The page is one file that works on every computer, also without the
# internet: the two sounds are written inside it (in base 64), and the
# Japanese signs too, as images, because not every computer has the same
# Japanese font. The images have the same scale of the image of sumi.R
inside <- function(file) str_remove_all(jsonlite::base64_enc(read_file_raw(file)), "\\s")

sign_image <- function(plot, width, height) {
  file <- tempfile(fileext = ".png")
  ggsave(file, plot, width = width * 7.39 / 100, height = height * 7.39 / 100, dpi = 1200, bg = "transparent")
  inside(file)
}

writing_image <- sign_image(
  ggplot() +
    annotate("text", x = 1.5, y = 4.5, label = "二\n酸\n化\n炭\n素", family = "Yu Gothic", size = 2.3, color = "grey35", lineheight = 1.05) +
    coord_equal(xlim = c(0, 3), ylim = c(0, 9), expand = FALSE) +
    theme_void(),
  width = 3, height = 9
)

seal_image <- sign_image(
  ggplot() +
    annotate("tile", x = 2, y = 2, width = 4, height = 4, fill = vermilion) +
    annotate("text", x = 2, y = 1.9, label = "墨", family = "Yu Gothic", fontface = "bold", size = 4.5, color = "white") +
    coord_equal(xlim = c(0, 4), ylim = c(0, 4), expand = FALSE) +
    theme_void(),
  width = 4, height = 4
)

fill <- function(page, key, value) gsub(key, value, page, fixed = TRUE)

read_file("sumi-template.html") |>
  fill("__FIRST__", as.character(min(world$year))) |>
  fill("__LAST__", as.character(last_year)) |>
  fill("__GONGS__", paste(quarters$year, collapse = ", ")) |>
  fill("__DURATION__", as.character(duration)) |>
  fill("__RED__", vermilion) |>
  fill("__WRITING__", writing_image) |>
  fill("__SEAL__", seal_image) |>
  fill("__ENDING__", as.character(ending)) |>
  fill("__DRIPS__", as.character(nrow(drips))) |>
  fill("__HISTORY__", inside("sumi.wav")) |>
  fill("__BACK__", inside("sumi-back.wav")) |>
  fill("__WORLD__", paste(round(world$cumulative_co2), collapse = ",")) |>
  fill("__COAL__", ink_of[["coal"]]) |>
  fill("__OIL__", ink_of[["oil"]]) |>
  fill("__GAS__", ink_of[["gas"]]) |>
  fill("__OTHER__", ink_of[["other"]]) |>
  fill("__DATA__", as.character(jsonlite::toJSON(piece, auto_unbox = TRUE, digits = NA))) |>
  write_file("sumi.html")
