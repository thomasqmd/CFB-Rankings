# ==============================================================================
# R/00_stan.R
# The sampler behind every fit. Models run in stanli, which interprets Stan code (no C++
# compile) about five times as fast as CmdStan; CmdStan is kept as the reference engine.
# The same file is used in CFB-Rankings and CBB-Rankings.
#
#   STAN_ENGINE=cmdstan Rscript -e 'targets::tar_make()'    fits with CmdStan instead
#   Rscript check_engine.R                                  compares the two engines
# ==============================================================================

# stanli changes weekly and has had bugs that gave a wrong posterior without an error, so a fit
# stops under any version but the one check_engine.R last passed with, which it records in this
# file (read at run time: as an R constant, a new version would refit every snapshot). Run it
# after upgrading stanli, and after editing stan/power.stan.
STANLI_CHECKED_FILE <- "stanli_checked.txt"

stan_engine <- function() match.arg(Sys.getenv("STAN_ENGINE", "stanli"), c("stanli", "cmdstan"))

#' Sample a Stan model with the chosen engine.
#' @return an object with CmdStanR's methods ($draws(), $diagnostic_summary(), $loo(), ...)
#'   Under stanli, $draws(format = ) needs the full name: "draws_matrix", not "matrix".
sample_stan <- function(stan_file, data, chains, iter_warmup, iter_sampling, adapt_delta, seed,
                        engine = stan_engine()) {
  args <- list(data = data, chains = chains, parallel_chains = chains, iter_warmup = iter_warmup,
               iter_sampling = iter_sampling, adapt_delta = adapt_delta, seed = seed, refresh = 0,
               show_messages = FALSE)
  if (engine == "cmdstan") {
    mod <- cmdstanr::cmdstan_model(stan_file, quiet = TRUE)
    return(do.call(mod$sample, c(args, show_exceptions = FALSE)))
  }
  check_stanli_version()
  t0 <- Sys.time()
  mod <- stanli::stanli_model(mir = stan_mir(stan_file), data = data)
  fit <- stanli::sample_model(mod, chains = chains, parallel_chains = chains, warmup = iter_warmup, samples = iter_sampling,
                              delta = adapt_delta, seed = seed, refresh = 0, show_messages = FALSE)
  add_cmdstan_methods(stanli::as_cstanfit(fit), as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

#' stanli's translation of a Stan file, cached beside it (stan/power.stan -> stan/power.mir) until
#' the file or stanli's version changes. It is made in a fresh R process: stanli translates in
#' V8, which crashes in the forked workers of a tar_make() process.
stan_mir <- function(stan_file) {
  out <- sub("[.]stan$", ".mir", stan_file)
  key <- paste(utils::packageVersion("stanli"), tools::md5sum(stan_file))
  read <- function() if (file.exists(out)) readRDS(out)
  cached <- read()
  if (!identical(cached$key, key)) {
    code <- paste0("a <- commandArgs(TRUE); tmp <- tempfile(tmpdir = dirname(a[2])); ",
                   "mir <- stanli:::compile_stan_mir(paste(readLines(a[1]), collapse = \"\\n\"), model_only = TRUE); ",
                   "saveRDS(list(key = a[3], mir = mir), tmp); file.rename(tmp, a[2])")
    system2(file.path(R.home("bin"), "Rscript"), shQuote(c("-e", code, stan_file, out, key)))
    cached <- read()
    if (!identical(cached$key, key)) stop("stanli could not translate ", stan_file, call. = FALSE)
  }
  cached$mir
}

check_stanli_version <- function(version = as.character(utils::packageVersion("stanli")), file = STANLI_CHECKED_FILE) {
  checked <- if (file.exists(file)) trimws(readLines(file, n = 1)) else "none"
  if (version != checked) {
    stop("stanli ", version, " is installed, but the model was last checked against CmdStan with version ", checked,
         ". Run `Rscript check_engine.R` (or set STAN_ENGINE=cmdstan).", call. = FALSE)
  }
}

#' The CmdStanR methods used here that stanli's fits lack
add_cmdstan_methods <- function(fit, seconds = NA_real_) {
  fit$diagnostic_summary <- function(...) {
    d <- unclass(posterior::as_draws_array(fit$sampler_diagnostics()))
    chain <- function(v, f) unname(apply(d[, , v, drop = FALSE], 2, f))
    list(num_divergent = chain("divergent__", sum),
         num_max_treedepth = chain("treedepth__", \(x) sum(x >= fit$metadata()$max_treedepth)),
         ebfmi = chain("energy__", \(x) (sum(diff(x)^2) / length(x)) / stats::var(x)))
  }
  fit$output_files <- function(...) character(0)      # draws stay in memory: nothing to delete
  time <- fit$time()
  time$total <- seconds
  fit$time <- function() time
  fit
}
