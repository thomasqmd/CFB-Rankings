test_that("ESPN postseason games with both teams set become games rows", {
  ev <- function(id, h, a, note, done = FALSE, hs = "0", as = "0") list(
    id = id, date = "2026-12-19T01:00Z", name = "x",
    competitions = list(list(neutralSite = FALSE, notes = list(list(headline = note)),
      status = list(type = list(completed = done)),
      competitors = list(list(homeAway = "home", score = hs, team = list(id = h, location = "H")),
                         list(homeAway = "away", score = as, team = list(id = a, location = "A"))))))
  x <- list(events = list(ev("1", "61", "68", "College Football Playoff First Round Game"),
                          ev("2", "-1", "-2", "Some Bowl"),
                          ev("3", "61", "99", "Other Bowl", done = TRUE, hs = "21", as = "14")))
  games <- tibble::tibble(season_type = "regular", start_date = "2026-11-01T17:00:00.000Z",
    home_id = 61L, home_team = "Georgia", home_conference = "SEC", home_class = "fbs",
    away_id = 68L, away_team = "Boise State", away_conference = "Pac-12", away_class = "fbs")
  g <- parse_espn_postseason(x, 2026, games)
  expect_equal(g$game_id, c("1", "3"))                      # TBD sides are skipped
  expect_equal(g$home_team[1], "Georgia"); expect_equal(g$away_conference[1], "Pac-12")
  expect_equal(g$away_team[2], "A")                         # unknown team falls back on ESPN's name
  expect_equal(g$start_date[1], "2026-12-19T01:00:00.000Z")
  expect_equal(cfp_round(g$notes[1]), 1L)
  expect_equal(c(g$home_points[2], g$away_points[2]), c(21L, 14L))
  expect_true(is.na(g$home_points[1]))
})
