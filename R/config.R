# ---------------------------------------------------------------------------
# config.R -- single place to change how the competition behaves
# ---------------------------------------------------------------------------

CONFIG <- list(

  ## Competition -----------------------------------------------------------
  season_label   = "2026-27",

  ## Where the live table comes from. The primary source is tried first and
  ## the other is the automatic fallback, so a bad key or an outage degrades
  ## rather than breaking the build.
  ##   "football-data"  api.football-data.org v4 -- documented, needs a key
  ##   "espn"           ESPN's public endpoint  -- undocumented, no key
  data_source    = "football-data",
  fd_competition = "PL",              # football-data.org competition code
  fd_key_env     = "FOOTBALL_DATA_API_KEY",
  espn_league    = "eng.1",           # ESPN league slug for the Premier League

  ## Two different instants, deliberately.
  ##
  ## submission_deadline is the one entrants are held to and the only one the
  ## site ever shows them: get your code to the commissioner by here.
  ##
  ## lock_time is when the build stops accepting changes to predictions.csv.
  ## It sits later purely so the commissioner has a window to ingest the last
  ## codes, rebuild and check the result before anything is frozen. It is
  ## never displayed; it is not an extension, and entrants are not told about
  ## it because it is not theirs to use.
  submission_deadline = as.POSIXct("2026-08-20 23:59:00", tz = "America/New_York"),
  lock_time           = as.POSIXct("2026-08-21 10:00:00", tz = "America/New_York"),

  ## Scoring ---------------------------------------------------------------
  ## Which scoring rule to use. See R/scoring.R for the implementations.
  ##   "proximity5"   5 points for an exact call, -1 per place out, floor 0
  ##                  (high = good) -- THE COMPETITION'S RULE
  ##   "abs_diff"     sum of |predicted position - actual position|  (low = good)
  ##   "squared_diff" sum of (predicted - actual)^2                  (low = good)
  ##   "banded"       arbitrary points per closeness band, see banded_points
  scoring_method = "proximity5",

  ## Used only by the "banded" method: points for being off by N places.
  ## Anything further out than the last band scores `banded_floor`.
  banded_points  = c("0" = 10, "1" = 6, "2" = 4, "3" = 2, "4" = 1),
  banded_floor   = 0,

  ## When scoring starts. Everyone shows 0 until this instant, however the
  ## league table looks. 5pm Eastern on Monday 24 August 2026.
  scoring_start  = as.POSIXct("2026-08-24 17:00", tz = "America/New_York"),

  ## When bonuses start counting. Set in UTC deliberately: 18:00 UTC on
  ## Sunday 30 May 2027, which is 14:00 Eastern the same day. That is safely
  ## after the final round (expected 23 May 2027), so bonuses are only ever
  ## computed against a finished table.
  bonus_start    = as.POSIXct("2027-05-30 18:00", tz = "UTC"),

  ## Bonus values.
  bonus_champion        = 5,  # predicted the champion exactly
  bonus_relegation_set  = 5,  # named the relegated three, any order
  bonus_ucl_each        = 1,  # per club correctly placed inside the top 4
  bonus_relegation_each = 1,  # per club correctly placed inside the bottom 3

  ## Headroom, for the "Within reach" column -- a pseudo-ceiling. Every club
  ## is drifted `reach_places()` toward where it was picked and the prediction
  ## re-scored; the gain is what is still recoverable. It is a ceiling because
  ## it assumes every club moves the entrant's way, and empirically a tight
  ## one: across 16 seasons the eventual score beat it only 1% of the time,
  ## because per-club luck averages out over 20 clubs.
  ##
  ## The drift is the measured mean places a club moves between the table after
  ## N games and the final table, over 2010-11..2025-26 -- not a round number
  ## chosen by hand. Indexed by games played, 1 to 38, and fractional on
  ## purpose: the honest figure is 2.50 at matchweek 12, 1.68 at 24, 1.14 at
  ## 32, and rounding those to 2/1.5/1 would throw away a quarter of the value
  ## at the stage entrants look at it most.
  ##
  ## Monotonised with a running minimum, so the ceiling can never widen as the
  ## season runs down -- the raw series ticks up at a few matchweeks, which is
  ## sampling noise on 320 team-seasons, not a league that gets less settled.
  ## Regenerate with analyse_movement.R, which prints this vector.
  reach_curve = c(
    4.84, 4.65, 4.30, 3.79, 3.61, 3.44, 3.18, 2.95,
    2.81, 2.66, 2.66, 2.50, 2.46, 2.44, 2.34, 2.22,
    2.09, 2.06, 1.99, 1.99, 1.93, 1.83, 1.72, 1.68,
    1.68, 1.61, 1.52, 1.41, 1.41, 1.38, 1.26, 1.14,
    1.09, 1.02, 0.82, 0.69, 0.44, 0.00
  ),

  ## How many places count as "Champions League" and "relegation".
  ucl_places        = 4,
  relegation_places = 3,

  ## Presentation ----------------------------------------------------------
  site_title     = "EPL Table Battle",
  timezone       = "America/New_York"
)

## Secrets ------------------------------------------------------------------
## The API key lives in .Renviron in the project root, which is gitignored and
## never read by any page. R loads that file automatically when it starts in
## this directory; this line covers the case where the project is sourced from
## somewhere else.
if (file.exists(".Renviron")) readRenviron(".Renviron")

#' The football-data.org key, or "" if none is set. Never print this.
fd_api_key <- function() Sys.getenv(CONFIG$fd_key_env, "")

has_fd_key <- function() nzchar(fd_api_key())

## Derived -----------------------------------------------------------------
## TRUE once entrants may no longer submit. This is what every page shows.
submissions_closed <- function(now = Sys.time()) now >= CONFIG$submission_deadline

## TRUE once the build itself stops accepting edits to predictions.csv.
## Used by enforce_lock() only -- never for anything an entrant reads.
is_locked <- function(now = Sys.time()) now >= CONFIG$lock_time

## TRUE once per-club points count. Before this, every total reads 0.
scoring_active <- function(now = Sys.time()) now >= CONFIG$scoring_start

## TRUE once end-of-season bonuses are added on top.
bonuses_active <- function(now = Sys.time()) now >= CONFIG$bonus_start

## How many places a club might still move, given how far the season has run.
## Drives the "Within reach" column; see CONFIG$reach_breaks above. Takes the
## live table's `played` column, so it tracks the season automatically and
## nobody has to remember to turn a dial.
reach_places <- function(played = 38L, method = CONFIG$scoring_method) {
  played <- suppressWarnings(as.integer(round(stats::median(played, na.rm = TRUE))))
  if (is.na(played) || played < 1L) played <- 1L
  k <- CONFIG$reach_curve[min(played, length(CONFIG$reach_curve))]
  ## The banded rule looks its points up by an exact integer gap, so a
  ## fractional drift would miss every band and silently score zero.
  if (identical(method, "banded")) round(k) else k
}

## "lower score wins" vs "higher score wins", derived from the method.
score_direction <- function(method = CONFIG$scoring_method) {
  if (method %in% c("abs_diff", "squared_diff")) "lower" else "higher"
}
