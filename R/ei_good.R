#' Goodman's ecological regression
#'
#' Estimates each racial group's support for each candidate with Goodman's
#' ecological regression (Goodman 1953). For each candidate and each group,
#' the candidate's vote share in each precinct is regressed on the group's
#' share of the precinct, and the group's support is the fitted value for a
#' precinct made up entirely of that group (intercept plus slope). With two
#' groups this is the standard two-group Goodman regression; with more groups
#' each group is fit in a separate regression on its own share. Estimates
#' below 0 or above 1 are set to the nearer limit, with a warning.
#'
#' @author Loren Collingwood <lcollingwood@@unm.edu>
#' @author Ari Decter-Frain <agd75@@cornell.edu>
#'
#' @param data A data.frame() object containing precinct-level turnout data by
#' race and candidate
#' @param cand_cols A character vector listing the column names for turnout for
#' each candidate
#' @param race_cols A character vector listing the column names for turnout by
#' race
#' @param totals_col The name of the column containing total votes cast in each
#' precinct
#' @param ci_size The confidence interval size (default = 0.95). Set to NULL to
#' omit confidence intervals from the output.
#' @param weight_treat How the precinct totals enter the regression.
#' \code{"standard"} (the default) fits weighted least squares
#' (\code{lm(cand ~ race, weights = total)}), so larger precincts, whose shares
#' are less noisy, count for more. The standard error of the estimate includes
#' the covariance of the intercept and slope.
#' \code{"covariate"} reproduces \code{ei_good()} in eiCompare 3.0.7 and earlier: an
#' unweighted regression with the totals as a second predictor
#' (\code{glm(cand ~ race + total)}), with the estimate taken as intercept plus
#' slope and a standard error that omits their covariance. Because the
#' intercept is the prediction at a total of zero, this estimate refers to a
#' precinct with no voters; it is kept so that earlier results can be
#' reproduced.
#' @return An object of class eiCompare containing Goodman's regression estimates
#' with point estimates, standard errors, and confidence intervals in the same
#' format as \code{ei_iter()} and \code{ei_rxc()}.
#' @references eiPack King et. al. (https://gking.harvard.edu/eiR/)
#'
#' L. A. Goodman. Ecological regressions and behavior of individuals. American
#' Sociological Review, 1953.
#'
#' @examples
#' data(corona)
#' cands <- c(
#'   "pct_husted", "pct_spiegel", "pct_ruth", "pct_button",
#'   "pct_montanez", "pct_fox"
#' )
#' races <- c("pct_hisp", "pct_asian", "pct_white")
#' good <- ei_good(corona, cands, races, "totvote")
#' summary(good)
#' # the specification of eiCompare 3.0.7 and earlier, with the totals as a predictor
#' good_old <- ei_good(corona, cands, races, "totvote", weight_treat = "covariate")
#'
#' @importFrom stats formula glm lm coef vcov na.omit qnorm
#' @export
ei_good <- function(data,
                    cand_cols,
                    race_cols,
                    totals_col,
                    ci_size = 0.95,
                    weight_treat = c("standard", "covariate")) {
  weight_treat <- match.arg(weight_treat)

  # Check for valid arguments
  check_args(data, cand_cols, race_cols, totals_col)

  # Subset data
  data <- data[, c(cand_cols, race_cols, totals_col)]

  # Check for missings
  data <- remove_nas(data)

  # Force data to be a dataframe
  data <- as.data.frame(data)

  # Get race and cand lengths
  n_races <- length(race_cols)
  n_cands <- length(cand_cols)
  n_iters <- n_races * n_cands

  # Create race-cand pairs for iteration
  race_cand_pairs <- expand.grid(
    "race" = race_cols,
    "cand" = cand_cols,
    stringsAsFactors = FALSE
  )

  # Vectors for storing results
  vote_pcts <- c()
  std_errs <- c()
  cands_vec <- c()
  races_vec <- c()

  # Create count of estimates pushed to 0, 1 bounds
  bounded <- 0

  # Loop through each 2x2 ei
  for (i in 1:n_iters) {
    cand <- race_cand_pairs[i, "cand"]
    race <- race_cand_pairs[i, "race"]

    if (weight_treat == "standard") {
      # Goodman's regression: weighted least squares of the candidate's share
      # on the group's share, weighted by precinct totals
      formula <- stats::formula(paste(cand, "~", race))
      res <- stats::lm(formula, data = data, weights = data[[totals_col]])
      # group support = intercept + slope (fitted value at a group share of 1)
      vote_pct <- sum(stats::coef(res)[1:2])
      V <- stats::vcov(res)
      se <- sqrt(V[1, 1] + V[2, 2] + 2 * V[1, 2])
    } else {
      # eiCompare 3.0.7 and earlier: unweighted, with the totals as a second predictor
      formula <- stats::formula(paste(cand, "~", race, "+", totals_col))
      res <- stats::glm(data = data, formula = formula)
      vote_pct <- sum(stats::coef(res)[1:2])
      ses <- coef(summary(res))[, 2]
      se <- sqrt(ses[1]^2 + ses[2]^2)
    }

    # Check if vote pct greater than 1 or less than 0
    if (vote_pct > 1.0) {
      bounded <- bounded + 1
      vote_pct <- 1.0
    } else if (vote_pct < 0) {
      bounded <- bounded + 1
      vote_pct <- 0
    }

    # Store results
    vote_pcts <- append(vote_pcts, vote_pct)
    std_errs <- append(std_errs, se)
    cands_vec <- append(cands_vec, cand)
    races_vec <- append(races_vec, race)
  }

  # Print warning if estimates were bounded
  if (bounded != 0) {
    warning(
      paste(
        bounded,
        "estimate(s) exceeded the (0,1) bounds. They have been forced down to the",
        "bounds"
      )
    )
  }

  # Compute confidence intervals from SE
  z <- stats::qnorm(1 - (1 - ci_size) / 2)
  ci_lowers <- pmax(vote_pcts - z * std_errs, 0)
  ci_uppers <- pmin(vote_pcts + z * std_errs, 1)

  # Build eiCompare class object (matches ei_iter/ei_rxc column format)
  estimates <- data.frame(
    cand = cands_vec,
    race = races_vec,
    mean = vote_pcts,
    sd = std_errs,
    ci_lower = ci_lowers,
    ci_upper = ci_uppers,
    stringsAsFactors = FALSE
  )

  output <- list(
    "type" = "goodman",
    "estimates" = estimates,
    "precinct_samples" = NULL,
    "stat_objects" = NULL,
    "name" = ""
  )
  class(output) <- "eiCompare"
  return(output)
}
