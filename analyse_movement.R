#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# analyse_movement.R -- how much does a club's table position still move?
# ---------------------------------------------------------------------------
# Calibrates CONFIG$reach_breaks / CONFIG$reach_values, which drive the
# "Within reach" column on the leaderboard. That column asks how many points
# would come back if every club drifted a few places toward where it was
# picked, and the honest size of "a few" shrinks as the season runs down.
#
# Method: for every completed season, order each club's own matches by date and
# rebuild the table as it stood once every club had played exactly N games.
# Compare to the table after 38 games and record |position change|. Using
# "after N games each" rather than calendar matchweek sidesteps postponements
# and matches how the live table is read mid-season.
#
# Source: football-data.co.uk per-season match CSVs, free and key-less, which
# is why this reaches 2010-11 rather than the three seasons a free
# football-data.org key allows. The three overlapping seasons were checked
# against that API: 111 matchweek x season cells, zero differences in the
# movement distribution, so the two sources agree exactly.
#
# Known limitation: the rebuilt final table comes from results alone, so it
# excludes administrative points deductions -- in this window that is Everton
# -8 and Nottingham Forest -4 in 2023-24. Measured against the recorded final
# table instead, every figure moves by less than 0.1 of a place, so the
# calibration does not turn on it.
#
# Writes data/model/position_movement.csv. Run from the project root.

suppressPackageStartupMessages({
  library(dplyr); library(purrr); library(readr); library(tidyr)
})
source("R/config.R")

## Season codes as football-data.co.uk names them: "1011" is 2010-11.
## Completed seasons only -- the season in progress has no final table.
SEASONS   <- c("1011","1112","1213","1314","1415","1516","1617","1718",
               "1819","1920","2021","2122","2223","2324","2425","2526")
BASE_URL  <- "https://football-data.co.uk/mmz4281/%s/E0.csv"
CACHE_DIR <- file.path("data", "model", "matches")
OUT       <- file.path("data", "model", "position_movement.csv")
## Tracked, unlike data/model/, because the site itself reads it at build time
## to project final scores. One row per (season, N, position): where a club
## sitting in `position` after N games actually finished.
TRANSITIONS <- file.path("data", "position_transitions.csv")

season_label <- function(code) {
  sprintf("20%s-%s", substr(code, 1, 2), substr(code, 3, 4))
}

## Dates come as dd/mm/yy in the older files and dd/mm/yyyy in the newer ones.
## Built explicitly rather than via two as.Date() formats, because "%Y" will
## happily read "10" as the year 10 AD instead of failing over to "%y".
.parse_fdco_date <- function(x) {
  p  <- do.call(rbind, strsplit(trimws(x), "/", fixed = TRUE))
  yr <- as.integer(p[, 3])
  yr <- ifelse(yr < 100, 2000L + yr, yr)
  as.Date(sprintf("%04d-%02d-%02d", yr, as.integer(p[, 2]), as.integer(p[, 1])))
}

#' Every finished match of one season, cached so a rerun costs no requests.
season_matches <- function(code) {
  dir.create(CACHE_DIR, showWarnings = FALSE, recursive = TRUE)
  cache <- file.path(CACHE_DIR, sprintf("E0_%s.csv", code))
  if (!file.exists(cache)) {
    url <- sprintf(BASE_URL, code)
    message("fetching ", url)
    ok <- try(download.file(url, cache, quiet = TRUE), silent = TRUE)
    if (inherits(ok, "try-error") || !file.exists(cache) ||
        file.info(cache)$size == 0) {
      unlink(cache)
      stop("Could not fetch ", url, call. = FALSE)
    }
  }
  raw <- suppressWarnings(read_csv(
    cache, show_col_types = FALSE, name_repair = "unique_quiet",
    col_types = cols(Date = col_character(), HomeTeam = col_character(),
                     AwayTeam = col_character(), FTHG = col_integer(),
                     FTAG = col_integer(), .default = col_skip())
  ))
  raw |>
    filter(!is.na(FTHG), !is.na(FTAG), !is.na(HomeTeam), !is.na(AwayTeam)) |>
    transmute(when = .parse_fdco_date(Date),
              home = trimws(HomeTeam), away = trimws(AwayTeam),
              hg = FTHG, ag = FTAG)
}

#' One row per club per match, from that club's point of view, in date order.
#' Club spellings only have to be consistent within a season, which they are,
#' because movement is always measured inside one season.
club_games <- function(matches) {
  bind_rows(
    matches |> transmute(when, club = home, gf = hg, ga = ag),
    matches |> transmute(when, club = away, gf = ag, ga = hg)
  ) |>
    mutate(pts = if_else(gf > ga, 3L, if_else(gf == ga, 1L, 0L))) |>
    arrange(club, when) |>
    group_by(club) |>
    mutate(game_no = row_number()) |>
    ungroup()
}

#' The table once every club has played exactly `n` games.
#' Premier League order: points, then goal difference, then goals for.
table_after <- function(games, n) {
  games |>
    filter(game_no <= n) |>
    group_by(club) |>
    summarise(pts = sum(pts), gd = sum(gf - ga), gf = sum(gf), .groups = "drop") |>
    arrange(desc(pts), desc(gd), desc(gf), club) |>
    mutate(position = row_number()) |>
    select(club, position)
}

movement <- map_dfr(SEASONS, function(code) {
  games <- club_games(season_matches(code))
  ## A season that fails these is malformed, not merely unusual, and silently
  ## averaging it in would bias every figure below.
  stopifnot(n_distinct(games$club) == 20,
            all(table(games$club) == 38),
            nrow(games) == 760)
  final <- table_after(games, 38) |> rename(final_pos = position)
  map_dfr(1:37, function(n) {
    table_after(games, n) |>
      mutate(N = n, season = season_label(code)) |>
      left_join(final, by = "club")
  })
})

## Each (season, N) pair is a permutation of 1..20 -- a complete, legal shape
## of "who climbed and who collapsed" from this stage of a real season. The
## projection on the leaderboard replays these against today's table, which is
## why it reproduces the real skew: most clubs barely move, a few move a long
## way, and the two are not independent because positions cannot collide.
transitions <- movement |>
  transmute(season, N, position, final_position = final_pos) |>
  arrange(season, N, position)
stopifnot(!anyNA(transitions$final_position))
write_csv(transitions, TRANSITIONS)
cat("wrote ", TRANSITIONS, " -- ", nrow(transitions), " rows, ",
    n_distinct(paste(transitions$season, transitions$N)), " scenarios\n", sep = "")

curve <- movement |>
  mutate(move = abs(position - final_pos)) |>
  group_by(N) |>
  summarise(
    mean    = round(mean(move), 3),
    median  = median(move),
    p75     = quantile(move, .75, names = FALSE),
    p90     = quantile(move, .90, names = FALSE),
    max     = max(move),
    pct_eq0 = round(mean(move == 0) * 100),
    pct_le1 = round(mean(move <= 1) * 100),
    pct_le2 = round(mean(move <= 2) * 100),
    pct_ge5 = round(mean(move >= 5) * 100),
    n       = dplyr::n(),
    .groups = "drop"
  )

write_csv(curve, OUT)
cat("wrote ", OUT, " -- ", length(SEASONS), " seasons, ",
    nrow(movement) / 37, " team-seasons per matchweek\n\n", sep = "")
print(as.data.frame(curve), row.names = FALSE)

## CONFIG$reach_curve is this, monotonised: paste the printed vector in when
## the history changes. A running minimum keeps the ceiling from widening as
## the season runs down.
mono <- cummin(curve$mean[order(curve$N)])
cat("\nCONFIG$reach_curve <- c(\n")
idx <- seq_along(mono)
for (i in seq(1, length(mono), by = 8)) {
  j <- intersect(idx, i:(i + 7))
  cat("    ", paste(sprintf("%.2f", mono[j]), collapse = ", "),
      if (max(j) < length(mono)) "," else ", 0.00", "\n", sep = "")
}
cat("  )\n")

cat("\nreach_places() in force, against the measured mean it stands in for:\n")
curve |>
  filter(N %in% c(1, 8, 12, 16, 20, 24, 28, 32, 36)) |>
  mutate(reach_in_config = vapply(N, reach_places, numeric(1))) |>
  select(games_played = N, measured_mean = mean, reach_in_config) |>
  as.data.frame() |>
  print(row.names = FALSE)
