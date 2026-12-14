test_that("ei_good() standard fit is weighted least squares on the group share", {
  data(corona, package = "eiCompare")
  cands <- c("pct_husted", "pct_spiegel")
  races <- c("pct_hisp", "pct_white")
  g <- suppressWarnings(ei_good(corona, cands, races, "totvote"))
  f <- stats::lm(pct_husted ~ pct_hisp, data = corona, weights = corona$totvote)
  V <- stats::vcov(f)
  e <- g$estimates[g$estimates$cand == "pct_husted" & g$estimates$race == "pct_hisp", ]
  expect_equal(e$mean, min(1, max(0, sum(coef(f)))))
  expect_equal(e$sd, sqrt(V[1, 1] + V[2, 2] + 2 * V[1, 2]))
  expect_s3_class(g, "eiCompare")
  expect_equal(g$type, "goodman")
})

test_that("weight_treat = 'covariate' reproduces the earlier specification", {
  data(corona, package = "eiCompare")
  g <- suppressWarnings(ei_good(corona, "pct_husted", c("pct_hisp", "pct_white"), "totvote",
    weight_treat = "covariate"
  ))
  f <- stats::glm(pct_husted ~ pct_hisp + totvote, data = corona)
  se <- coef(summary(f))[, 2]
  e <- g$estimates[g$estimates$race == "pct_hisp", ]
  expect_equal(e$mean, min(1, max(0, sum(coef(f)[1:2]))))
  expect_equal(e$sd, unname(sqrt(se[1]^2 + se[2]^2)))
  expect_error(ei_good(corona, "pct_husted", "pct_hisp", "totvote", weight_treat = "x"))
})
