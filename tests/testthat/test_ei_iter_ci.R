test_that("ei_iter ci_method options return valid intervals", {
  skip_on_cran()
  d <- data.frame(
    pct_a = c(.2, .5, .7, .3, .6, .4, .8, .25),
    pct_b = c(.8, .5, .3, .7, .4, .6, .2, .75),
    pct_x = c(.1, .5, .8, .3, .6, .4, .9, .2),
    pct_y = c(.9, .5, .2, .7, .4, .6, .1, .8),
    total = c(100, 200, 150, 120, 90, 180, 110, 140)
  )
  fits <- lapply(c("hdi", "percentile", "normal"), function(m) {
    suppressWarnings(suppressMessages(
      ei_iter(d, c("pct_a", "pct_b"), c("pct_x", "pct_y"), "total", seed = 1, ci_method = m)
    ))
  })
  for (f in fits) {
    e <- f$estimates
    expect_true(all(e$ci_lower <= e$mean & e$mean <= e$ci_upper))
  }
  # same seed: identical point estimates and standard errors across interval methods
  expect_equal(fits[[1]]$estimates$mean, fits[[3]]$estimates$mean)
  e <- fits[[3]]$estimates
  expect_equal(e$ci_upper - e$mean, stats::qnorm(.975) * e$sd)
  expect_error(ei_iter(d, c("pct_a", "pct_b"), c("pct_x", "pct_y"), "total", ci_method = "bad"))
})
