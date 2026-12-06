cfp_fixture <- function() {
  ids <- 101:112                                  # team_id of seed k is 100 + k
  games <- tibble::tibble(
    game_id = as.character(1:5), season_type = "postseason", week_seq = c(18L, 18L, 18L, 18L, 19L),
    notes = c(rep("College Football Playoff First Round Game", 4), "College Football Playoff Quarterfinal at the Rose Bowl"),
    home_id = c(108L, 105L, 107L, 106L, 101L), away_id = c(109L, 112L, 110L, 111L, NA),
    neutral_site = c(FALSE, FALSE, FALSE, FALSE, TRUE))
  polls <- tibble::tibble(poll = "Playoff Committee Rankings", season_type = "regular", week = 16L,
                          team_id = c(102L, 101L, 103L, 104L, 106L, 105L, 107L, 108L, 109L, 110L, 111L),
                          rank = 1:11)
  list(games = games, polls = polls)
}

test_that("seeds come from the first-round hosts and the committee's ranking", {
  f <- cfp_fixture()
  b <- cfp_bracket(f$games, f$polls)
  # Byes in rank order (102 is ranked first); hosts in rank order (106 is ranked above 105);
  # each visitor takes seed 17 - its host's
  expect_equal(b$team_id, c(102L, 101L, 103L, 104L, 106L, 105L, 107L, 108L, 109L, 110L, 112L, 111L))
  # No first round scheduled yet: no bracket
  expect_null(cfp_bracket(f$games[5, ], f$polls))
})

test_that("bracket odds add up and keep results already played", {
  f <- cfp_fixture()
  b <- cfp_bracket(f$games, f$polls)
  bi <- list(seeds = b |> dplyr::mutate(idx = team_id - 100L),
             games = tibble::tibble(game_id = f$games$game_id, round = cfp_round(f$games$notes), week_seq = f$games$week_seq,
                                    home = f$games$home_id - 100L, away = f$games$away_id - 100L,
                                    home_adv = ifelse(f$games$neutral_site, 0, 1)))
  S <- 400
  draws <- list(r = matrix(rep(seq(20, 9), each = S), S) + matrix(rnorm(S * 12), S),
                par = data.frame(hfa = rep(2.5, S), tau_r = 1, sigma_marg = 14, nu = 30), family = "t")
  set.seed(1)
  none <- tibble::tibble(game_id = character(), home_points = integer(), away_points = integer())
  out <- simulate_cfp(draws, bi, none, 17L, reps = 5L)
  expect_equal(sum(out$p_qf), 8); expect_equal(sum(out$p_sf), 4)
  expect_equal(sum(out$p_final), 2); expect_equal(sum(out$p_champ), 1)
  expect_true(all(diff(out$p_champ[1:4]) < 0.05))
  # Game 2: seed 11 (112) won at seed 6 (105); the upset stands in every simulation
  played <- tibble::tibble(game_id = "2", home_points = 10L, away_points = 24L)
  out2 <- simulate_cfp(draws, bi, played, 18L, reps = 5L)
  expect_equal(out2$p_qf[c(6, 11)], c(0, 1))
})
