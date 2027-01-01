# ==============================================================================
# check_engine.R — compares stanli, which fits the model, with CmdStan, the reference engine.
# `Rscript check_engine.R` (1-3 minutes; needs CmdStan and a built pipeline) after upgrading
# stanli or editing stan/power.stan. On a pass it records the version in stanli_checked.txt,
# which sample_stan() (R/00_stan.R) requires; on a failure it exits non-zero.
# ==============================================================================

suppressMessages(library(targets))
invisible(lapply(list.files("R", full.names = TRUE, pattern = "[.]R$"), source))

# The model under every switch the pipeline uses, on the last complete season
inputs <- tar_read_raw(paste0("inputs_", last_complete_season()))
week <- vapply(inputs, `[[`, integer(1), "week")
at <- function(w) { d <- inputs[[which(week == w)]]$stan_data; d$compute_ll <- 1L; d }

cases <- function() {
  d <- at(5L)
  with_ <- function(...) utils::modifyList(d, list(...))
  list(
    "preseason" = at(0L), "week 1" = at(1L), "week 5" = d, "final week" = at(max(week)),
    "normal margins" = with_(margin_family = 1L), "t margins" = with_(margin_family = 2L),
    "mixture margins" = with_(margin_family = 3L), "scale-t margins" = with_(margin_family = 4L),
    "static ratings" = with_(dynamic = 0L), "no total model" = with_(use_total = 0L),
    "no conference effects" = with_(conf_level = 0L),
    "no efficiency" = with_(has_eff = 0L * d$has_eff, eff = 0 * d$eff, eff_sum = 0 * d$eff_sum),
    "no preseason terms" = with_(use_ret = 0L, use_tal = 0L, use_prev2 = 0L),
    "FCS carry-over and coaches" = with_(b_prev_tier = 1L, use_coach = 1L)
  )
}

# r and t add a random drift for teams that did not play in the snapshot week
random_quantities <- function(data) {
  drift <- if (data$dynamic == 1L) which(data$now_gap > 0) else integer(0)
  c(sprintf("r[%d]", drift), sprintf("t[%d]", drift))
}

sampling_case <- function() {
  cfg <- tar_read(cfg); d <- at(5L)
  list(args = list(data = d, chains = cfg$chains, iter_warmup = cfg$iter_warmup, iter_sampling = cfg$iter_sampling,
                   adapt_delta = cfg$adapt_delta, seed = 1),
       vars = c("r", "t", model_vars(d)))
}

# ---- The comparison (the same in CFB-Rankings and CBB-Rankings) -----------------------------

STAN_FILE <- "stan/power.stan"
TOL <- 1e-9
mod <- cmdstanr::cmdstan_model(STAN_FILE, quiet = TRUE)
tmp <- file.path(tempdir(), "engine"); dir.create(tmp, showWarnings = FALSE)
rel <- function(a, b) max(abs(a - b)) / max(abs(b), 1)

# Log density and gradient at six points (three from a short run, three random), then every
# deterministic generated quantity at the same draws
check_case <- function(data) {
  sm <- stanli::stanli_model(mir = stan_mir(STAN_FILE), data = data)
  fit <- stanli::sample_model(sm, chains = 1, warmup = 150, samples = 3, seed = 5, refresh = 0, show_messages = FALSE)
  set.seed(1)
  n <- dim(fit$unconstrained)[3]
  qs <- c(lapply(1:3, \(k) as.numeric(fit$unconstrained[k, 1, ])), lapply(1:3, \(k) stats::runif(n, -1, 1)))
  f <- file.path(tmp, c("data.json", "point.json", "out.csv"))
  cmdstanr::write_stan_json(data, f[1])
  ref <- lapply(qs, function(q) {
    writeLines(jsonlite::toJSON(list(params_r = q), digits = NA), f[2])
    unlink(f[3])
    system2(mod$exe_file(), c("log_prob", paste0("unconstrained_params=", f[2]), "jacobian=1", "data", paste0("file=", f[1]),
                              "output", paste0("file=", f[3]), "sig_figs=17"), stdout = FALSE, stderr = FALSE)
    as.numeric(as.matrix(utils::read.csv(f[3], comment.char = "#"))[1, ])
  })
  got <- lapply(qs, \(q) stanli::log_prob_grad(sm, q))
  # lp may differ by a constant (terms in the data alone), so it is compared across points
  lp <- vapply(got, `[[`, 0, "lp"); lp0 <- vapply(ref, `[`, 0, 1)
  lp_err <- max(abs((lp - lp[1]) - (lp0 - lp0[1])) / pmax(abs(lp0), 1))
  grad_err <- max(mapply(\(g, r) rel(g[[setdiff(names(g), "lp")[1]]], r[-1]), got, ref))

  dr <- posterior::as_draws_array(fit)
  utils::capture.output(gq <- mod$generate_quantities(fitted_params = dr, data = data, seed = 1, sig_figs = 17))
  a <- posterior::as_draws_matrix(gq$draws()); b <- posterior::as_draws_matrix(dr)
  vars <- intersect(colnames(a), colnames(b))
  vars <- setdiff(vars, random_quantities(data))
  gq_err <- if (length(vars)) max(abs(unclass(a)[, vars] - unclass(b)[, vars]) / pmax(abs(unclass(a)[, vars]), 1)) else NA_real_
  c(params = n, log_density = lp_err, gradient = grad_err, generated = gq_err, n_generated = length(vars))
}

cs <- cases()
res <- t(vapply(cs, check_case, numeric(5)))
ok <- res[, "log_density"] < TOL & res[, "gradient"] < TOL & (is.na(res[, "generated"]) | res[, "generated"] < 1e-8)
ok <- ok %in% TRUE
cat("== Relative differences from CmdStan\n")
print(data.frame(signif(res, 2), ok = ok))

# One production-length fit with each engine: posterior means within Monte Carlo error
post <- lapply(c(stanli = "stanli", cmdstan = "cmdstan"), function(e) {
  if (e == "stanli") check_stanli_version <<- function(...) NULL
  s <- sampling_case()
  secs <- system.time(fit <- do.call(sample_stan, c(list(STAN_FILE), s$args, engine = e)))[["elapsed"]]
  d <- fit$diagnostic_summary(quiet = TRUE)
  cat(sprintf("== %-7s %5.1f s, divergences %d, E-BFMI %.2f\n", e, secs, sum(d$num_divergent), min(d$ebfmi)))
  posterior::summarise_draws(fit$draws(variables = s$vars), "mean", "sd", "rhat", "ess_bulk")
})
z <- with(post, (stanli$mean - cmdstan$mean) / sqrt(stanli$sd^2 / stanli$ess_bulk + cmdstan$sd^2 / cmdstan$ess_bulk))
fit_ok <- stats::sd(z) < 1.25 && max(abs(z)) < 5
cat(sprintf("== Posterior means of %d parameters: sd of z %.2f (1 if the engines agree), largest |z| %.1f\n",
            length(z), stats::sd(z), max(abs(z))))

version <- as.character(utils::packageVersion("stanli"))
if (all(ok) && fit_ok) {
  writeLines(version, STANLI_CHECKED_FILE)
  cat("PASS: stanli", version, "recorded in", STANLI_CHECKED_FILE, "\n")
} else {
  cat("FAIL: stanli", version, "disagrees with CmdStan on", paste(c(names(cs)[!ok], if (!fit_ok) "the sampled posterior"), collapse = ", "), "\n")
  if (!interactive()) quit(status = 1)
}
