#' RxC EI estimation with the EM algorithm of fastei
#'
#' Estimates the share of each race group's votes that went to each candidate
#' with the Expectation-Maximization (EM) algorithm for the RxC ecological
#' inference problem implemented in the \pkg{fastei} package (Ubilla Pavez,
#' Hermosilla and Thraves, 2026). Like \code{ei_rxc()}, it estimates all
#' race-candidate pairs at once, but it does not use MCMC, so it usually runs
#' in a fraction of a second. Standard deviations come from a bootstrap over
#' precincts.
#'
#' The candidate and race columns must hold proportions that sum to one within
#' each precinct (see \code{stdize_votes_all()}). They are converted to vote
#' counts by multiplying them by \code{totals_col} and rounding. Rounding can
#' make the candidate and race counts of a precinct differ by a vote or so;
#' fastei corrects these mismatches (see the \code{allow_mismatch} argument of
#' \code{fastei::run_em()}).
#'
#' The \code{mean} column is the EM estimate on the full data. The \code{sd}
#' column is the standard deviation of \code{nboot} bootstrap estimates,
#' computed with \code{fastei::bootstrap()}. Because \code{fastei::bootstrap()}
#' returns the standard deviations but not the bootstrap draws, the interval is
#' the normal approximation \code{mean} plus or minus
#' \eqn{z_{(1 + ci\_size)/2}} times \code{sd}, truncated to [0, 1]. For the same
#' reason the output has no district-level samples, so it cannot be passed to
#' \code{rpv_normalize()}.
#'
#' @param data A data.frame() object containing precinct-level turnout data by
#' race and candidate
#' @param cand_cols A character vector listing the column names for turnout for
#' each candidate
#' @param race_cols A character vector listing the column names for turnout by
#' race
#' @param totals_col The name of the column containing total votes cast in each
#' precinct
#' @param name A unique identifier for the outputted eiCompare object.
#' @param method The method fastei uses to compute the E-step: \code{"mult"}
#' (the default), \code{"mvn_cdf"}, \code{"mvn_pdf"}, \code{"mcmc"} or
#' \code{"exact"}. See \code{fastei::run_em()} for a description of each.
#' @param nboot Integer number of bootstrap replicates used to compute the
#' standard deviations, defaulted to 100. Set to 0 to skip the bootstrap; the
#' \code{sd}, \code{ci_lower} and \code{ci_upper} columns are then \code{NA}.
#' @param ci_size Numeric desired probability within the upper and lower
#' interval bounds, defaulted to 0.95
#' @param seed A numeric seed value for replicating estimate results across
#' runs. It sets the bootstrap draws and the random draws of the
#' \code{"mcmc"} and \code{"mvn_cdf"} methods. If NULL, a seed is drawn from
#' R's random number generator, so \code{set.seed()} also makes results
#' reproducible. Defaulted to NULL.
#' @param verbose A boolean indicating whether to print out status messages.
#' @param ... Additional arguments passed to \code{fastei::run_em()} and
#' \code{fastei::bootstrap()}, such as \code{maxiter}, \code{maxtime} or
#' \code{param_threshold}.
#'
#' @return An object of class eiCompare. Its \code{stat_objects} element holds
#' the fastei fit (\code{fit}), whose \code{cond_prob} element has the
#' precinct-level estimates, and the \code{fastei::bootstrap()} output
#' (\code{bootstrap}, \code{NULL} when \code{nboot = 0}).
#'
#' @references Ubilla Pavez, P., Hermosilla, D. and Thraves, C. (2026). An
#' accurate, fast, and scalable ecological inference algorithm for the RxC
#' case. Statistics and Computing, 36, Article 195.
#' \doi{10.1007/s11222-026-10946-1}
#'
#' @examples
#' \donttest{
#' if (requireNamespace("fastei", quietly = TRUE)) {
#'   data(gwinnett_ei)
#'   fastei_results <- ei_fastei(
#'     data = gwinnett_ei,
#'     cand_cols = c("kemp", "abrams", "metz"),
#'     race_cols = c("white", "black", "other"),
#'     totals_col = "turnout",
#'     seed = 1,
#'     name = "fastei"
#'   )
#'   summary(fastei_results)
#' }
#' }
#'
#' @export
ei_fastei <- function(data,
                      cand_cols,
                      race_cols,
                      totals_col,
                      name = "",
                      method = c("mult", "mvn_cdf", "mvn_pdf", "mcmc", "exact"),
                      nboot = 100,
                      ci_size = 0.95,
                      seed = NULL,
                      verbose = FALSE,
                      ...) {
  if (!requireNamespace("fastei", quietly = TRUE)) {
    stop(
      "ei_fastei() requires the fastei package. ",
      "Install it with install.packages(\"fastei\")."
    )
  }
  method <- match.arg(method)
  if (length(nboot) != 1 || is.na(nboot) || nboot < 0 || nboot %% 1 != 0) {
    stop("nboot must be a single non-negative integer.")
  }

  # Check for valid arguments
  check_args(data, cand_cols, race_cols, totals_col)

  # Subset data
  data <- data[, c(cand_cols, race_cols, totals_col)]

  # Check for missings
  data <- remove_nas(data)

  # Force data to be a dataframe
  data <- as.data.frame(data)

  # fastei works with vote counts, so the proportions are scaled by the totals
  props <- as.matrix(data[, c(cand_cols, race_cols)])
  if (any(props < 0 | props > 1)) {
    stop(
      "ei_fastei() expects the candidate and race columns to be proportions ",
      "between 0 and 1. Use stdize_votes_all() to convert vote counts to ",
      "proportions."
    )
  }
  totals <- data[[totals_col]]
  X <- round(as.matrix(data[, cand_cols, drop = FALSE]) * totals)
  W <- round(as.matrix(data[, race_cols, drop = FALSE]) * totals)
  colnames(X) <- cand_cols
  colnames(W) <- race_cols
  rownames(X) <- NULL
  rownames(W) <- NULL

  # Set seed
  if (is.null(seed)) {
    seed <- sample.int(1e6, 1)
    if (verbose) {
      message(paste("Setting random seed equal to", seed, "..."))
    }
  }

  # fastei prints a message about mismatch corrections on every bootstrap call
  quietly <- function(expr) if (verbose) expr else suppressMessages(expr)

  # Arguments are evaluated here and passed with do.call() because fastei
  # evaluates its call in the calling frame
  if (verbose) {
    message("Running the EM algorithm...")
  }
  fit <- quietly(do.call(
    fastei::run_em,
    c(
      list(X = X, W = W, method = method, seed = seed, verbose = verbose),
      list(...)
    )
  ))
  if (!is.null(fit$status) && fit$status != 0) {
    warning(
      "fastei's EM algorithm stopped before converging (", fit$message, "). ",
      "Consider increasing maxiter or maxtime."
    )
  }

  # Get race and cand cols for the final table, in the order used by ei_rxc()
  cand_col <- rep(cand_cols, each = length(race_cols))
  race_col <- rep(race_cols, times = length(cand_cols))

  # fastei returns (race x candidate) matrices
  cells <- cbind(match(race_col, race_cols), match(cand_col, cand_cols))
  means <- fit$prob[cells]

  boot <- NULL
  if (nboot > 0) {
    if (verbose) {
      message("Running the bootstrap...")
    }
    boot <- quietly(do.call(
      fastei::bootstrap,
      c(
        list(
          X = X, W = W, nboot = nboot, method = method, seed = seed,
          verbose = verbose
        ),
        list(...)
      )
    ))
    sds <- boot$sd[cells]
    z <- stats::qnorm(1 - (1 - ci_size) / 2)
    ci_lowers <- pmax(means - z * sds, 0)
    ci_uppers <- pmin(means + z * sds, 1)
  } else {
    sds <- rep(NA_real_, length(means))
    ci_lowers <- rep(NA_real_, length(means))
    ci_uppers <- rep(NA_real_, length(means))
  }

  # Build eiCompare class object (matches ei_iter/ei_rxc column format)
  estimates <- data.frame(
    cand = cand_col,
    race = race_col,
    mean = means,
    sd = sds,
    ci_lower = ci_lowers,
    ci_upper = ci_uppers,
    stringsAsFactors = FALSE
  )

  output <- list(
    "type" = "fastei",
    "estimates" = estimates,
    "district_samples" = NULL,
    "precinct_samples" = NULL,
    "stat_objects" = list(fit = fit, bootstrap = boot),
    "name" = name
  )
  class(output) <- "eiCompare"
  return(output)
}
