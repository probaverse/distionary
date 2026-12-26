
test_that("Distributions are not sensitive to machine tolerance.", {
  for (item in test_distributions) {
    paramset_orig <- item$valid[[1]]
    eps <- .Machine$double.eps
    paramset_eps <- lapply(paramset_orig, function(x) x - eps)
    d_orig <- rlang::exec(item$distribution, !!!paramset_orig)
    d_eps <- rlang::exec(item$distribution, !!!paramset_eps)
    p <- 0.4
    ## Quantile. Also use x for downstream tests.
    x <- eval_quantile(d_orig, at = p)
    expect_equal(x, eval_quantile(d_eps, p + eps))
    ## CDF
    expect_equal(
      eval_cdf(d_orig, x),
      eval_cdf(d_eps, x + eps)
    )
    ## Survival
    expect_equal(
      eval_survival(d_orig, x),
      eval_survival(d_eps, x + eps)
    )
    ## Mass
    if (!attr(d_orig, "name") %in% c("Degenerate", "Finite")) {
      # Degenerate and Finite distribution's x would also need to increase
      # by eps, which is not meaningful to test.
      expect_equal(
        eval_pmf(d_orig, x),
        eval_pmf(d_eps, x)
      )
    }
    ## Density
    if (vtype(d_orig) == "continuous") {
      expect_equal(
        eval_density(d_orig, x),
        eval_density(d_eps, x + eps)
      )
    }
    ## Mean
    expect_equal(
      mean(d_orig),
      mean(d_eps)
    )
    ## Variance
    expect_equal(
      variance(d_orig),
      variance(d_eps)
    )
    ## Standard Deviation
    expect_equal(
      stdev(d_orig),
      stdev(d_eps)
    )
    ## Skewness
    if (pretty_name(d_orig) == "Log Pearson Type III") {
      expect_equal(
        suppressMessages(skewness(d_orig)),
        suppressMessages(skewness(d_eps))
      )
    } else {
      expect_equal(
        skewness(d_orig),
        skewness(d_eps)
      )
    }
    ## Kurtosis
    if (pretty_name(d_orig) == "Log Pearson Type III") {
      expect_equal(
        suppressMessages(kurtosis(d_orig)),
        suppressMessages(kurtosis(d_eps))
      )
    } else {
      expect_equal(
        kurtosis(d_orig),
        kurtosis(d_eps)
      )
    }
    ## Excess Kurtosis
    if (pretty_name(d_orig) == "Log Pearson Type III") {
      expect_equal(
        suppressMessages(kurtosis_exc(d_orig)),
        suppressMessages(kurtosis_exc(d_eps))
      )
    } else {
      expect_equal(
        kurtosis_exc(d_orig),
        kurtosis_exc(d_eps)
      )
    }
  }
})

test_that("Empirical and finite CDF/survival are exact at upper tail.", {
  d_weighted <- dst_empirical(1:2, weights = c(0.5, 0.59))
  expect_identical(eval_cdf(d_weighted, at = c(2, 10, Inf)), c(1, 1, 1))
  expect_identical(eval_survival(d_weighted, at = c(2, 10, Inf)), c(0, 0, 0))

  d_equal <- dst_empirical(1:49)
  expect_identical(eval_cdf(d_equal, at = c(49, 100, Inf)), c(1, 1, 1))
  expect_identical(eval_survival(d_equal, at = c(49, 100, Inf)), c(0, 0, 0))

  set.seed(1)
  d_norm <- dst_empirical(rnorm(100))
  expect_identical(eval_cdf(d_norm, at = c(10, Inf)), c(1, 1))
  expect_identical(eval_survival(d_norm, at = c(10, Inf)), c(0, 0))

  eps <- .Machine$double.eps
  d_finite <- dst_finite(1:3, probs = c(0.4, 0.6 + eps, eps / 4))
  expect_identical(eval_cdf(d_finite, at = c(2, 3, Inf)), c(1, 1, 1))
  expect_identical(eval_survival(d_finite, at = c(2, 3, Inf)), c(0, 0, 0))
})
