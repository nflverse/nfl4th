# Calibration of the win probability of the choice each team made on 4th down,
# for the chart in vignettes/articles/how-nfl4th-works.Rmd: going for it
# (go_wp) and kicking (punt_wp or fg_wp, whichever kick the team chose),
# against how often the offense won the game, by yards to go.
#
# Out of sample, leaving one season out: each season's 4th downs are valued
# with the two models nfl4th fits on game results, the 1st down win
# probability model (data-raw/_wp_model.R) and the go for it model
# (data-raw/_go_for_it_model.R), refit on every other season, through the same
# hooks as the bootstrap (data-raw/_bootstrap_models.R, R/bootstrap.R). The
# punt, field goal, pick six and clock tables and nflfastR's overtime model
# stay as shipped: they are fit on what happened on the play, not on who won.
#
# Writes data-raw/calibration/season_<s>.rds as it goes (rerunning skips the
# seasons already there, and skips loading the training data if every season
# is there), then vignettes/articles/decision_calibration.csv (the bins) and
# decision_calibration_line.csv (each panel's line and its band).
# Needs the nflfastR that repairs the broken games (see
# data-raw/repair_games.R). Run from the package root; about a minute per
# season.

library(dplyr)
library(mgcv)
library(xgboost)
WP_FUNCTIONS_ONLY <- TRUE
source("data-raw/_wp_model.R")
FD_FUNCTIONS_ONLY <- TRUE
source("data-raw/_go_for_it_model.R")

seasons <- 2014:nflreadr::most_recent_season()
out_dir <- "data-raw/calibration"
dir.create(out_dir, showWarnings = FALSE)
season_file <- function(s) file.path(out_dir, sprintf("season_%d.rds", s))
to_fit <- seasons[!file.exists(season_file(seasons))]

# ---- data: both models' training rows, with the broken games repaired -------
if (length(to_fit) > 0) {
  pbp <- purrr::map(
    1999:nflreadr::most_recent_season(),
    \(s) nflreadr::load_pbp(s) |> select(any_of(union(cols, fd_cols)))
  ) |>
    bind_rows()
  source("data-raw/repair_games.R")
  pbp <- repair_broken_games(pbp)
  wp_rows <- wp_model_data(pbp)
  go_rows <- fd_model_data(pbp)
  rm(pbp)
  gc()
  stopifnot("season" %in% names(wp_rows), "season" %in% names(go_rows))
}

# ---- each season, valued by models fit on the others ------------------------
for (s in to_fit) {
  f <- season_file(s)
  t0 <- proc.time()[["elapsed"]]
  wp <- wp_fit(wp_rows[wp_rows$season != s, , drop = FALSE])
  # the go for it model's late flag uses this fit's WP model, as the shipped
  # fit uses the shipped one
  go <- go_rows[go_rows$season != s, , drop = FALSE]
  go$late_wp <- fd_state_wp(go, wp)
  fd <- fd_tabulate(fd_fit(go))
  rm(go)

  scored <- with_active(
    list(wp = wpfd_cached(wp), fd = fd),
    load_4th_pbp(s)
  ) |>
    filter(down == 4) |>
    select(
      game_id,
      play_id,
      season,
      posteam,
      home_team,
      result,
      ydstogo,
      play_type,
      play_type_nfl,
      desc,
      qtr,
      game_seconds_remaining,
      score_differential,
      yardline_100,
      go,
      go_boost,
      first_down_prob,
      wp_succeed,
      wp_fail,
      go_wp,
      punt_wp,
      fg_wp
    )
  saveRDS(scored, f)
  rm(scored)
  gc()
  cat(sprintf("season %d: %.0f s\n", s, proc.time()[["elapsed"]] - t0))
}

# ---- calibration -----------------------------------------------------------
plays <- purrr::map(seasons, \(s) readRDS(season_file(s))) |>
  bind_rows() |>
  filter(!is.na(result)) |>
  mutate(
    # went for it as in load_4th_pbp() (go is 100 or 0); a kick only if a kick
    # was snapped. Pre-snap penalties, aborted snaps and kneels are left out,
    # and so are fake punts and field goals, as in the go for it model's
    # training data (fd_kick_formation()): the team calls a fake when it
    # expects it to work, and nfl4th can't recommend one
    decision = dplyr::case_when(
      go == 100 & fd_kick_formation(desc, play_type_nfl) ~ NA_character_,
      go == 100 ~ "Went for it",
      play_type %in% c("punt", "field_goal") ~ "Kicked"
    ),
    predicted = dplyr::case_when(
      decision == "Went for it" ~ go_wp,
      play_type == "punt" ~ punt_wp,
      play_type == "field_goal" ~ fg_wp
    ),
    # result is home score minus away score; a tie is half a win
    won = dplyr::case_when(
      result == 0 ~ 0.5,
      (posteam == home_team) == (result > 0) ~ 1,
      .default = 0
    ),
    distance = cut(
      ydstogo,
      breaks = c(0, 3, Inf),
      labels = c("4th & 1-3", "4th & 4+")
    )
  ) |>
  filter(!is.na(decision), !is.na(predicted))

# 5 point bins of predicted WP, rounded to the nearest 0.05, as in the
# calibration plots of nflfastR's models
calibration <- plays |>
  mutate(bin = round(predicted / 0.05) * 0.05) |>
  summarize(
    plays = n(),
    predicted = round(mean(predicted), 4),
    actual = round(mean(won), 4),
    .by = c(decision, distance, bin)
  ) |>
  arrange(desc(decision), distance, bin)

write.csv(
  calibration,
  "vignettes/articles/decision_calibration.csv",
  row.names = FALSE
)

# The line in each panel and its band: a loess fit to the bins weighted by
# plays (what geom_smooth() draws), and the 2.5th and 97.5th percentiles of
# that line refit on whole games resampled with replacement, so that plays
# from the same game, which share its result, move together
calibration_bins <- function(d) {
  d |>
    mutate(bin = round(predicted / 0.05) * 0.05) |>
    summarize(
      plays = n(),
      predicted = mean(predicted),
      actual = mean(won),
      .by = bin
    )
}
calibration_line <- function(bins, x) {
  fit <- suppressWarnings(
    stats::loess(actual ~ predicted, data = bins, weights = plays)
  )
  suppressWarnings(stats::predict(fit, data.frame(predicted = x)))
}
clamp <- function(p) round(pmin(pmax(p, 0), 1), 4)
set.seed(2014)
n_boot <- 400
line <- split(plays, list(plays$decision, plays$distance), drop = TRUE) |>
  lapply(function(d) {
    bins <- calibration_bins(d)
    # from the lowest bin to the highest, as geom_smooth() draws it
    x <- seq(min(bins$predicted), max(bins$predicted), length.out = 80)
    games <- split(seq_len(nrow(d)), d$game_id)
    boot <- replicate(n_boot, {
      i <- unlist(games[sample(length(games), replace = TRUE)])
      calibration_line(calibration_bins(d[i, , drop = FALSE]), x)
    })
    data.frame(
      decision = d$decision[1],
      distance = d$distance[1],
      predicted = round(x, 4),
      fit = clamp(calibration_line(bins, x)),
      lo = clamp(apply(boot, 1, quantile, 0.025, na.rm = TRUE)),
      hi = clamp(apply(boot, 1, quantile, 0.975, na.rm = TRUE))
    )
  }) |>
  bind_rows() |>
  arrange(desc(decision), distance, predicted)

write.csv(
  line,
  "vignettes/articles/decision_calibration_line.csv",
  row.names = FALSE
)

# overall, by decision and distance
plays |>
  summarize(
    plays = n(),
    predicted = mean(predicted),
    actual = mean(won),
    .by = c(decision, distance)
  ) |>
  arrange(desc(decision), distance) |>
  print()
