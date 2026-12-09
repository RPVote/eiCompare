test_that("ei_rxc diagnostic chains are reproducible with a seed", {
  skip_on_cran()
  data(gwinnett_ei)
  run <- function(par, seed = 1) {
    suppressWarnings(suppressMessages(utils::capture.output(
      out <- ei_rxc(gwinnett_ei, c("kemp", "abrams", "metz"), c("white", "black", "other"),
        "turnout",
        seed = seed, samples = 300, burnin = 100, ntunes = 2,
        totaldraws = 500, diagnostic = TRUE, n_chains = 2,
        par_compute = par, n_cores = 2
      )
    )))
    lapply(out, unclass)
  }
  s1 <- run(FALSE)
  expect_identical(s1, run(FALSE))
  expect_false(identical(s1, run(FALSE, seed = 2)))
  skip_if(parallel::detectCores() < 4, "parallel test needs at least 4 cores")
  expect_identical(s1, run(TRUE))
})
