# ==============================================================================
# R/01_ingest_espn.R
# ESPN fills two postseason gaps in the live season: the bowl and playoff schedule, which ESPN
# posts on selection day while CFBD can lag by a day or more, and the committee's playoff seeds.
# CFBD's game and team ids are ESPN's, so ESPN games line up with CFBD's once CFBD has them.
# ==============================================================================

ESPN_SCOREBOARD <- "https://site.api.espn.com/apis/site/v2/sports/football/college-football/scoreboard?seasontype=3&dates=%d&groups=80&limit=300"
ESPN_RANKINGS <- "https://site.api.espn.com/apis/site/v2/sports/football/college-football/rankings"

#' Fetch an ESPN JSON document, keeping the last good copy in `file`; NULL when there is neither
espn_fetch <- function(url, file) {
  body <- tryCatch(
    httr2::request(url) |> httr2::req_retry(max_tries = 3) |> httr2::req_timeout(30) |>
      httr2::req_perform() |> httr2::resp_body_string(),
    error = \(e) NULL)
  if (!is.null(body)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    writeLines(body, file)
  }
  if (file.exists(file)) jsonlite::read_json(file, simplifyVector = FALSE) else NULL
}

#' Postseason games on ESPN's scoreboard whose two teams are set, as rows of the games table.
#' Names, conferences and classifications come from the season's regular-season games (every
#' postseason team has played some), with ESPN's name as a fallback.
#' @param games the season's games (read_season()$games)
parse_espn_postseason <- function(x, season, games) {
  reg <- games[games$season_type == "regular", ]
  info <- dplyr::bind_rows(
    tibble::tibble(id = reg$home_id, team = reg$home_team, conference = reg$home_conference, class = reg$home_class, d = reg$start_date),
    tibble::tibble(id = reg$away_id, team = reg$away_team, conference = reg$away_conference, class = reg$away_class, d = reg$start_date)) |>
    dplyr::arrange(dplyr::desc(d)) |> dplyr::distinct(id, .keep_all = TRUE)
  rows <- lapply(x$events %||% list(), function(e) {
    cp <- e$competitions[[1]]
    side <- function(h) Filter(\(t) identical(t$homeAway, h), cp$competitors)[[1]]
    h <- side("home"); a <- side("away")
    hid <- suppressWarnings(as.integer(h$team$id)); aid <- suppressWarnings(as.integer(a$team$id))
    if (is.na(hid) || is.na(aid) || hid < 0 || aid < 0) return(NULL)
    done <- isTRUE(cp$status$type$completed)
    pts <- function(t) if (done) suppressWarnings(as.integer(t$score)) else NA_integer_
    look <- function(id, col, fallback = NA_character_) { v <- info[[col]][match(id, info$id)]; if (is.na(v)) fallback else v }
    utc <- as.POSIXct(e$date, format = "%Y-%m-%dT%H:%MZ", tz = "UTC")
    tibble::tibble(
      game_id = as.character(e$id), season = as.integer(season), week = 1L, season_type = "postseason",
      start_date = format(utc, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
      completed = done, neutral_site = isTRUE(cp$neutralSite), conference_game = FALSE,
      home_id = hid, home_team = look(hid, "team", h$team$location %||% NA_character_),
      home_conference = look(hid, "conference"), home_class = look(hid, "class"), home_points = pts(h),
      away_id = aid, away_team = look(aid, "team", a$team$location %||% NA_character_),
      away_conference = look(aid, "conference"), away_class = look(aid, "class"), away_points = pts(a),
      notes = (cp$notes[[1]]$headline %||% e$name) %||% NA_character_)
  })
  dplyr::bind_rows(rows)
}

#' The committee's seeds from ESPN's "College Football Playoff Seedings", NULL until all 12 are
#' out for `season`. Kept in <raw_dir>/espn_cfp_seeds_<season>.json once found, since ESPN's
#' rankings feed shows only the current season.
espn_cfp_seeds <- function(season, raw_dir = "data/raw") {
  keep <- file.path(raw_dir, sprintf("espn_cfp_seeds_%d.json", season))
  parse <- function(r) tibble::tibble(seed = vapply(r$ranks, \(x) as.integer(x$current), 1L),
                                      team_id = vapply(r$ranks, \(x) as.integer(x$team$id), 1L))
  if (file.exists(keep)) return(parse(jsonlite::read_json(keep, simplifyVector = FALSE)))
  x <- espn_fetch(ESPN_RANKINGS, file.path(raw_dir, "espn_rankings.json"))
  r <- Filter(\(r) identical(r$type, "tournament") && grepl("Playoff", r$name %||% "") &&
                grepl(as.character(season), r$headline %||% ""), x$rankings %||% list())
  if (length(r) != 1 || length(r[[1]]$ranks) != 12) return(NULL)
  jsonlite::write_json(r[[1]], keep, auto_unbox = TRUE)
  s <- parse(r[[1]])
  if (!setequal(s$seed, 1:12)) return(NULL)
  s
}

#' ESPN's postseason games that CFBD doesn't list yet, placed on the season's week scale, and the
#' committee's seeds. Kept apart from the season data so a schedule update never refits the weekly
#' snapshots: the games feed the bracket and the dashboard, priced by espn_predictions().
#' @return list(games, seeds); games has the games-table columns plus week_seq and week_label
espn_postseason <- function(season_data, raw_dir = "data/raw") {
  s <- season_data$season
  x <- espn_fetch(sprintf(ESPN_SCOREBOARD, s), file.path(raw_dir, sprintf("espn_post_%d.json", s)))
  extra <- if (is.null(x)) NULL else parse_espn_postseason(x, s, season_data$games)
  if (!is.null(extra) && nrow(extra)) extra <- extra[!extra$game_id %in% season_data$games$game_id, ]
  if (!is.null(extra) && nrow(extra)) {
    g <- dplyr::bind_rows(dplyr::select(season_data$games, -dplyr::any_of(c("week_seq", "week_label"))), extra) |> add_week_seq()
    extra <- g[g$game_id %in% extra$game_id, c(names(extra), "week_seq", "week_label")]
  } else extra <- NULL
  list(games = extra, seeds = espn_cfp_seeds(s, raw_dir))
}

#' Predictions for ESPN-only games from the latest snapshot: that week refit with the published
#' configuration and seed (snapshots keep summaries, not draws), as in run_snapshot()
#' @param inputs the season's snapshot inputs (inputs_<s>); `espn` from espn_postseason()
espn_predictions <- function(inputs, espn, cfg = model_config()) {
  g <- espn$games
  if (is.null(g) || !nrow(g)) return(NULL)
  input <- inputs[[which.max(vapply(inputs, \(x) x$week, 1L))]]
  fut <- tibble::tibble(game_id = g$game_id, week_seq = g$week_seq,
                        home = match(g$home_id, input$teams$team_id), away = match(g$away_id, input$teams$team_id),
                        home_adv = ifelse(g$neutral_site, 0, 1))
  fut <- fut[!is.na(fut$home) & !is.na(fut$away), ]
  if (!nrow(fut)) return(NULL)
  f <- fit_power(input, cfg)
  draws <- extract_draws(f$fit, family = cfg$margin_family)
  unlink(f$fit$output_files())
  pw <- summarise_power(draws, input$teams)
  thin <- unique(round(seq(1, nrow(draws$r), length.out = min(cfg$summary_draws, nrow(draws$r)))))
  thinned <- list(r = pw$r_centered[thin, , drop = FALSE], par = draws$par[thin, ], family = draws$family,
                  t = if (!is.null(draws$t)) draws$t[thin, , drop = FALSE])
  withr::with_seed(input$week, predict_games(thinned, fut, input$week)) |>
    dplyr::mutate(season = input$season, week = input$week, .before = 1)
}
