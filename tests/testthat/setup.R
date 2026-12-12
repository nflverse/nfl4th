## Limit data.table and xgboost to two CPU cores for test purposes. CRAN
## flags tests whose CPU time is more than 2.5 times their elapsed time.
# https://github.com/Rdatatable/data.table/issues/5658

current_threads <- data.table::getDTthreads()
data.table::setDTthreads(2)
withr::defer(
  data.table::setDTthreads(current_threads),
  testthat::teardown_env()
)

# The models predict with xgboost, which uses all cores by default. The global
# setting can't be reset to all cores, so it stays at 2 for this R process.
xgboost::xgb.set.config(nthread = 2)

play <-
  tibble::tibble(
    # things to help find the right game (use "reg" or "post")
    home_team = "GB",
    away_team = "TB",
    posteam = "GB",
    type = "post",
    season = 2020,

    # information about the situation
    qtr = 4,
    quarter_seconds_remaining = 129,
    ydstogo = 8,
    yardline_100 = 8,
    score_differential = -8,

    home_opening_kickoff = 0,
    posteam_timeouts_remaining = 3,
    defteam_timeouts_remaining = 3
  )
