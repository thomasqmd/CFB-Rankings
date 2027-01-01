# R/00_stan.R: the sampler wrapper

test_that("fits stop under a stanli version that was not checked", {
  f <- withr::local_tempfile(lines = "1.2.3")
  expect_no_error(check_stanli_version("1.2.3", f))
  expect_error(check_stanli_version("1.2.4", f), "check_engine.R")
  expect_error(check_stanli_version("1.2.3", tempfile()), "version none")
})

test_that("stanli fits get CmdStanR's diagnostic summary", {
  set.seed(1)
  x <- array(0, c(100, 2, 3), list(NULL, NULL, c("treedepth__", "divergent__", "energy__")))
  x[, , "treedepth__"] <- 5; x[1:3, 2, "treedepth__"] <- 10; x[7, 1, "divergent__"] <- 1
  x[, , "energy__"] <- stats::rnorm(200)
  fit <- add_cmdstan_methods(list(sampler_diagnostics = \() posterior::as_draws_array(x), time = \() list(total = NA),
                                  metadata = \() list(max_treedepth = 10)), seconds = 4)
  d <- fit$diagnostic_summary(quiet = TRUE)
  expect_equal(d$num_divergent, c(1, 0))
  expect_equal(d$num_max_treedepth, c(0, 3))
  e <- x[, 1, "energy__"]
  expect_equal(d$ebfmi[1], mean(c(diff(e)^2, 0)) / stats::var(e))
  expect_equal(fit$time()$total, 4)
  expect_length(fit$output_files(), 0)
})
