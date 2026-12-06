# ==============================================================================
# R/09_postseason.R
# The 12-team College Football Playoff (2024 on): the bracket the committee seeded, and each
# team's chance to reach every round, simulated from a snapshot's posterior draws.
# ==============================================================================

#' Bracket slots of the 12-team playoff, in order. First round: the higher seed hosts; later rounds
#' are neutral. a / b name a seed ("s5") or the winner of an earlier slot ("w1").
cfp_slots <- function() {
  tibble::tribble(
    ~slot, ~round, ~a,    ~b,
    1L,    1L,     "s8",  "s9",
    2L,    1L,     "s5",  "s12",
    3L,    1L,     "s7",  "s10",
    4L,    1L,     "s6",  "s11",
    5L,    2L,     "s1",  "w1",
    6L,    2L,     "s4",  "w2",
    7L,    2L,     "s2",  "w3",
    8L,    2L,     "s3",  "w4",
    9L,    3L,     "w5",  "w6",
    10L,   3L,     "w7",  "w8",
    11L,   4L,     "w9",  "w10"
  )
}

CFP_ROUND_NAMES <- c("First round", "Quarterfinal", "Semifinal", "National Championship")

#' The CFP round of each game, from CFBD's notes (NA for other games)
cfp_round <- function(notes) {
  dplyr::case_when(
    !grepl("College Football Playoff|\\bCFP\\b", notes, ignore.case = TRUE) ~ NA_integer_,
    grepl("First Round", notes, ignore.case = TRUE) ~ 1L,
    grepl("Quarterfinal", notes, ignore.case = TRUE) ~ 2L,
    grepl("Semifinal", notes, ignore.case = TRUE) ~ 3L,
    grepl("National Championship", notes, ignore.case = TRUE) ~ 4L,
    TRUE ~ NA_integer_
  )
}

#' The committee's seeds, read from the schedule and the final CFP ranking. Seeding is by
#' committee rank in both formats so far: the four bye teams (2024: the top four conference
#' champions; 2025 on: the top four teams) are seeds 1-4 in rank order, and the four first-round
#' hosts are seeds 5-8 in rank order, each facing seed 17 - its own.
#' The bye teams are the quarterfinalists who play no first-round game; before the quarterfinals are
#' scheduled, they are the four best-ranked teams outside the first round (the 2025 rule).
#' @return tibble(seed, team_id), or NULL when the season has no 12-team first round yet
cfp_bracket <- function(games, polls) {
  rd <- cfp_round(games$notes)
  fr <- games[rd %in% 1L & games$season_type == "postseason", ]
  if (nrow(fr) != 4 || anyNA(c(fr$home_id, fr$away_id))) return(NULL)
  cfp <- polls[polls$poll == "Playoff Committee Rankings" & polls$season_type == "regular", ]
  if (nrow(cfp) == 0) return(NULL)
  final <- cfp[cfp$week == max(cfp$week), ]
  rank_of <- function(id) final$rank[match(id, final$team_id)]
  # A first-round host is always ranked; an unranked visitor can only be a low auto-bid seed
  hosts <- fr$home_id[order(rank_of(fr$home_id))]
  if (anyNA(rank_of(hosts))) return(NULL)
  visitors <- fr$away_id[match(hosts, fr$home_id)]
  qf <- games[rd %in% 2L, ]
  bye <- setdiff(stats::na.omit(c(qf$home_id, qf$away_id)), c(fr$home_id, fr$away_id))
  if (length(bye) != 4) {
    out <- final[!final$team_id %in% c(fr$home_id, fr$away_id), ]
    bye <- out$team_id[order(out$rank)][1:4]
  }
  bye <- bye[order(rank_of(bye))]
  tibble::tibble(seed = 1:12, team_id = c(bye, hosts, rev(visitors)))
}

#' The Group of 6 team in the field, by season, when the committee's final ranking leaves it out of
#' the top 25 (the ranking alone then can't name it). Only needed until CFBD lists the first round.
CFP_G6_PICK <- c("2026" = "Boise State")

#' The 12-team field and seeds from the committee's final ranking under the 2026 rule, for the hours
#' between selection and CFBD listing the first-round games: the power-conference champions, the
#' highest-ranked Group of 6 team (CFP_G6_PICK when none is ranked), Notre Dame if ranked in the top
#' 12, and the highest-ranked others; seeded straight by rank, an unranked team last.
#' @return tibble(seed, team_id), or NULL when the final ranking isn't out or the field can't be named
cfp_bracket_from_ranking <- function(games, polls) {
  season <- games$season[1]
  if (season < 2026L) return(NULL)
  ccg <- is_title_game(games)
  if (!any(ccg) || !all(games$completed[ccg])) return(NULL)
  cfp <- polls[polls$poll == "Playoff Committee Rankings" & polls$season_type == "regular", ]
  if (nrow(cfp) == 0 || max(cfp$week) <= max(games$week[ccg])) return(NULL)   # the ranking after title games
  final <- cfp[cfp$week == max(cfp$week), ]
  final <- final[order(final$rank), ]
  reg <- games[games$season_type == "regular", ]
  teams <- dplyr::distinct(dplyr::bind_rows(
    tibble::tibble(team_id = reg$home_id, team = reg$home_team, conference = reg$home_conference),
    tibble::tibble(team_id = reg$away_id, team = reg$away_team, conference = reg$away_conference)), team_id, .keep_all = TRUE)
  conf_of <- function(id) teams$conference[match(id, teams$team_id)]
  champs <- conference_champions(games)$team_id
  power <- champs[conf_of(champs) %in% POWER_CONFERENCES]
  g6_ranked <- final$team_id[!conf_of(final$team_id) %in% c(POWER_CONFERENCES, "FBS Independents")]
  g6 <- if (length(g6_ranked)) g6_ranked[1] else teams$team_id[match(CFP_G6_PICK[as.character(season)], teams$team)]
  if (length(power) != length(POWER_CONFERENCES) || is.na(g6)) return(NULL)
  auto <- unique(c(power, g6))
  others <- setdiff(final$team_id, auto)
  at_large <- others[seq_len(12 - length(auto))]
  nd <- teams$team_id[match("Notre Dame", teams$team)]
  rk <- function(id) final$rank[match(id, final$team_id)]
  if (!is.na(nd) && !nd %in% c(auto, at_large) && isTRUE(rk(nd) <= 12)) {
    drop <- at_large[at_large != nd][which.max(rk(at_large[at_large != nd]))]
    at_large <- c(setdiff(at_large, drop), nd)
  }
  field <- c(auto, at_large)
  r <- rk(field); r[is.na(r)] <- 100L
  tibble::tibble(seed = 1:12, team_id = field[order(r)])
}

#' A season's bracket: seeds plus the CFP games scheduled so far with any scores (to fix results
#' already played and to place each round on the week scale); `from_week`, the week of the conference
#' title games, after which the field is set; and `latest`, the last concluded week, whose odds also
#' take in CFP results from later in its round. NULL before the field is set or in a season without a
#' 12-team field.
season_bracket <- function(season_data, weeks = integer(0)) {
  g <- season_data$games
  b <- cfp_bracket(g, season_data$polls) %||% cfp_bracket_from_ranking(g, season_data$polls)
  if (is.null(b)) return(NULL)
  ccg <- is_title_game(g)
  rd <- cfp_round(g$notes)
  cg <- g[!is.na(rd) & g$season_type == "postseason", ]
  list(
    seeds = b,
    from_week = if (any(ccg)) max(g$week_seq[ccg]) else max(g$week_seq[g$season_type == "regular"]),
    latest = if (length(weeks)) max(weeks) else NA_integer_,
    games = tibble::tibble(game_id = cg$game_id, round = cfp_round(cg$notes), week_seq = cg$week_seq,
                           home_id = cg$home_id, away_id = cg$away_id, home_adv = ifelse(cg$neutral_site, 0, 1),
                           home_points = cg$home_points, away_points = cg$away_points)
  )
}

#' Bracket odds at one snapshot week: refits that week (snapshots keep summaries, not draws) with
#' the published configuration and seed, and simulates the bracket from its draws. NULL for weeks
#' before the field is set.
run_cfp_week <- function(input, bracket, cfg = model_config(), n_draws = 1000L) {
  if (is.null(bracket) || input$week < bracket$from_week) return(NULL)
  f <- fit_power(input, cfg)
  draws <- extract_draws(f$fit, family = cfg$margin_family)
  unlink(f$fit$output_files())
  thin <- unique(round(seq(1, nrow(draws$r), length.out = min(n_draws, nrow(draws$r)))))
  draws <- list(r = draws$r[thin, , drop = FALSE], par = draws$par[thin, ], family = draws$family)
  idx <- function(id) match(id, input$teams$team_id)
  bi <- list(seeds = bracket$seeds |> dplyr::mutate(idx = idx(team_id)),
             games = bracket$games |> dplyr::mutate(home = idx(home_id), away = idx(away_id)))
  played <- input$played
  # The latest week's odds are the live ones: they take in CFP games already played in the next round
  if (identical(input$week, as.integer(bracket$latest))) {
    late <- bracket$games[!is.na(bracket$games$home_points) & !bracket$games$game_id %in% played$game_id, ]
    played <- dplyr::bind_rows(played[, c("game_id", "home_points", "away_points")],
                               late[, c("game_id", "home_points", "away_points")])
  }
  out <- withr::with_seed(input$week, simulate_cfp(draws, bi, played, input$week))
  if (is.null(out)) return(NULL)
  out |> dplyr::mutate(season = input$season, week = input$week, .before = 1)
}

#' Each seed's chance to win each round, from posterior rating draws (r: draws x teams).
#' Results already in `played` (by game_id) are kept; every other game is drawn from the margin
#' law, with the ratings drifting by the random walk between the snapshot week and each round.
#' @return tibble(seed, team_id, p_qf, p_sf, p_final, p_champ): the chance to reach the
#'   quarterfinals (1 for a bye), the semifinals and the final, and to win the title
simulate_cfp <- function(draws, bracket, played, week, reps = 20L) {
  if (is.null(bracket) || anyNA(bracket$seeds$idx)) return(NULL)
  family <- draws$family %||% "t"
  pick <- rep(seq_len(nrow(draws$r)), reps)
  r <- draws$r[pick, , drop = FALSE]
  par <- draws$par[pick, , drop = FALSE]
  S <- nrow(r)
  seed_idx <- bracket$seeds$idx
  bg <- bracket$games
  # Week of each round: its scheduled games, else one week after the round before
  rw <- integer(4)
  for (k in 1:4) {
    w <- bg$week_seq[bg$round == k]
    rw[k] <- if (length(w)) max(w) else if (k == 1) week + 1L else rw[k - 1] + 1L
  }
  steps <- pmax(rw - max(week, 1L), 0)
  # One random-walk path per team in the field: its rating offset in each round
  walk <- array(0, c(S, 12, 4))
  cur <- matrix(0, S, 12)
  prev <- 0
  for (k in 1:4) {
    cur <- cur + sqrt(steps[k] - prev) * par$tau_r * matrix(stats::rnorm(S * 12), S)
    walk[, , k] <- cur
    prev <- steps[k]
  }
  done <- bg[bg$game_id %in% played$game_id, ]
  res <- played[match(done$game_id, played$game_id), ]
  won_by <- ifelse(res$home_points > res$away_points, done$home, done$away)
  pair <- function(x, y) paste(pmin(x, y), pmax(x, y))
  known <- stats::setNames(won_by, pair(done$home, done$away))

  slots <- cfp_slots()
  win <- matrix(NA_integer_, S, nrow(slots))      # winning seed per simulation and slot
  side <- function(code) {
    n <- as.integer(substring(code, 2))
    if (substr(code, 1, 1) == "s") rep(n, S) else win[, n]
  }
  for (i in seq_len(nrow(slots))) {
    sa <- side(slots$a[i]); sb <- side(slots$b[i]); k <- slots$round[i]
    ta <- seed_idx[sa]; tb <- seed_idx[sb]
    # First round at the higher seed's stadium unless the schedule says neutral
    adv <- 0
    if (k == 1) {
      g <- bg[bg$round == 1 & bg$home %in% ta[1], ]
      adv <- if (nrow(g)) g$home_adv[1] else 1
    }
    mu <- r[cbind(seq_len(S), ta)] + walk[cbind(seq_len(S), sa, k)] -
      r[cbind(seq_len(S), tb)] - walk[cbind(seq_len(S), sb, k)] + par$hfa * adv
    a_wins <- margin_rng(mu, par, family) > 0
    actual <- known[pair(ta, tb)]
    fixed <- !is.na(actual)
    a_wins[fixed] <- actual[fixed] == ta[fixed]
    win[, i] <- ifelse(a_wins, sa, sb)
  }
  share <- function(cols) vapply(1:12, \(s) mean(rowSums(win[, cols, drop = FALSE] == s) > 0), numeric(1))
  tibble::tibble(seed = 1:12, team_id = bracket$seeds$team_id,
                 p_qf = ifelse(1:12 <= 4, 1, share(1:4)), p_sf = share(5:8), p_final = share(9:10),
                 p_champ = share(11))
}
