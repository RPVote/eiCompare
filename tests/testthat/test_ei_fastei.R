# Simulated election with known vote shares by race
# (black: 85% for a; white: 20% for a)
fastei_test_data <- function() {
  set.seed(123)
  n <- 80
  total <- 300
  n_black <- round(stats::runif(n, 0.05, 0.95) * total)
  n_white <- total - n_black
  votes_a <- stats::rbinom(n, n_black, 0.85) + stats::rbinom(n, n_white, 0.2)
  data.frame(
    pct_a = votes_a / total,
    pct_b = (total - votes_a) / total,
    pct_black = n_black / total,
    pct_white = n_white / total,
    total = total
  )
}

cands <- c("pct_a", "pct_b")
races <- c("pct_black", "pct_white")

test_that("ei_fastei returns an eiCompare object with valid estimates", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  res <- ei_fastei(d, cands, races, "total", nboot = 30, seed = 1, name = "fastei")

  expect_s3_class(res, "eiCompare")
  expect_equal(res$type, "fastei")
  expect_equal(res$name, "fastei")
  e <- res$estimates
  expect_equal(colnames(e), c("cand", "race", "mean", "sd", "ci_lower", "ci_upper"))
  # same row order as ei_rxc()
  expect_equal(e$cand, rep(cands, each = 2))
  expect_equal(e$race, rep(races, times = 2))
  expect_true(all(e$mean >= 0 & e$mean <= 1))
  expect_true(all(e$sd > 0))
  expect_true(all(e$ci_lower <= e$mean & e$mean <= e$ci_upper))
  expect_true(all(e$ci_lower >= 0 & e$ci_upper <= 1))
  # vote shares of each race sum to one across candidates
  expect_equal(as.vector(tapply(e$mean, e$race, sum)), c(1, 1), tolerance = 1e-6)
  # means are the EM estimates of fastei
  expect_equal(e$mean[e$cand == "pct_a"], unname(res$stat_objects$fit$prob[, "pct_a"]))
})

test_that("ei_fastei recovers simulated vote shares", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  e <- ei_fastei(d, cands, races, "total", nboot = 0)$estimates
  truth <- c(0.85, 0.2, 0.15, 0.8)
  expect_true(all(abs(e$mean - truth) < 0.05))
})

test_that("ei_fastei is reproducible with a seed", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  r1 <- ei_fastei(d, cands, races, "total", nboot = 20, seed = 42)
  r2 <- ei_fastei(d, cands, races, "total", nboot = 20, seed = 42)
  expect_identical(r1$estimates, r2$estimates)
})

test_that("ei_fastei with nboot = 0 skips the bootstrap", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  r0 <- ei_fastei(d, cands, races, "total", nboot = 0)
  r1 <- ei_fastei(d, cands, races, "total", nboot = 10, seed = 1)
  expect_true(all(is.na(r0$estimates$sd)))
  expect_true(all(is.na(r0$estimates$ci_lower)))
  expect_null(r0$stat_objects$bootstrap)
  expect_equal(r0$estimates$mean, r1$estimates$mean)
})

test_that("ei_fastei normal intervals use the bootstrap sd", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  e <- ei_fastei(d, cands, races, "total", nboot = 30, seed = 1, ci_size = 0.9)$estimates
  inner <- e$ci_lower > 0 & e$ci_upper < 1
  expect_equal(
    (e$ci_upper - e$mean)[inner],
    stats::qnorm(0.95) * e$sd[inner]
  )
})

test_that("ei_fastei validates its inputs", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  counts <- d
  counts[, c(cands, races)] <- counts[, c(cands, races)] * counts$total
  expect_error(ei_fastei(counts, cands, races, "total"), "proportions")
  expect_error(ei_fastei(d, cands, races, "total", method = "bad"))
  expect_error(ei_fastei(d, cands, races, "total", nboot = -1), "nboot")
  expect_error(ei_fastei(d, c(cands, "missing"), races, "total"), "missing")
})

test_that("ei_fastei output works with summary(), plot() and rpv_normalize()", {
  skip_if_not_installed("fastei")
  d <- fastei_test_data()
  res <- ei_fastei(d, cands, races, "total", nboot = 10, seed = 1, name = "fastei")
  good <- ei_good(d, cands, races, "total")
  expect_output(summary(res), "pct_black")
  expect_s3_class(plot(res, good), "ggplot")
  expect_error(rpv_normalize(res, cands, races), "ei_fastei")
})
