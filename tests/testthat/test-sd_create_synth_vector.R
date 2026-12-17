gd_ex2 <- readRDS(test_path("testdata", "gd_ex2.RDS"))

testthat::test_that("test sd_create_synth_vector", {
  res <- wbpip:::sd_create_synth_vector(
    welfare = gd_ex2$welfare,
    population = gd_ex2$weight,
    mean = 8,
    pop = NULL,
    p0 = 0.5,
    nobs = 1e5)

  testthat::expect_equal(dim(res), c(100000, 2))
  testthat::expect_equal(tail(res$weight, 1), 1)
})

# Made-up grouped data: 10 equal population groups; the top group holds 30%
# of income. Its quadratic fit ends at L(1) = A + C of about 0.94, so before
# the rescale the synthetic incomes averaged about 9.4 for a mean of 10.
toy_top_heavy <- function() {
  shares <- seq(0.02, 0.10, length.out = 9)
  shares <- shares / sum(shares) * 0.70
  list(
    welfare = cumsum(c(shares, 0.30)),
    population = seq(0.1, 1, by = 0.1)
  )
}

testthat::test_that("quadratic fit ending below 1 still hits the mean", {
  gd <- toy_top_heavy()
  coef_q <- wbpip:::regres(
    wbpip:::create_functional_form_lq(gd$welfare, gd$population),
    is_lq = TRUE
  )$coef
  # The case this test is about: the fit ends below 1 but is accepted.
  testthat::expect_lt(unname(coef_q[1] + coef_q[3]), 1)
  testthat::expect_gte(unname(coef_q[1] + coef_q[3]), 0.9)

  for (model in list(NULL, "q", "b")) {
    res <- wbpip:::sd_create_synth_vector(
      welfare = gd$welfare,
      population = gd$population,
      mean = 10,
      nobs = 1e4,
      selected_model = model
    )
    testthat::expect_equal(mean(res$welfare), 10, tolerance = 1e-12)
  }
})

testthat::test_that("rescale keeps relative incomes of the fitted curve", {
  gd <- toy_top_heavy()
  res <- wbpip:::sd_create_synth_vector(
    welfare = gd$welfare,
    population = gd$population,
    mean = 10,
    nobs = 1e4,
    selected_model = "q"
  )
  coef_q <- wbpip:::regres(
    wbpip:::create_functional_form_lq(gd$welfare, gd$population),
    is_lq = TRUE
  )$coef
  kv <- wbpip:::gd_lq_key_values(coef_q[1], coef_q[2], coef_q[3])
  nobs <- 1e4
  points <- seq(1 / (2 * nobs), 1 - 1 / (2 * nobs), length.out = nobs)
  slope <- wbpip::derive_lq(points, coef_q[1], coef_q[2], coef_q[3], kv)
  # Same incomes up to one common factor.
  testthat::expect_equal(
    res$welfare / mean(res$welfare),
    slope / mean(slope),
    tolerance = 1e-10
  )
})

testthat::test_that("a fit ending at 1 also hits the mean exactly", {
  res <- wbpip:::sd_create_synth_vector(
    welfare = gd_ex2$welfare,
    population = gd_ex2$weight,
    mean = 8,
    nobs = 1e4
  )
  testthat::expect_equal(mean(res$welfare), 8, tolerance = 1e-12)
})

