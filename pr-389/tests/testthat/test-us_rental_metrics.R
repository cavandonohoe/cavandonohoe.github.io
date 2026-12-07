test_that("monthly Zillow refresh retains enrichment and recalculates metrics", {
  source("../../scripts/us_rental_metrics.R")
  markets <- tibble::tibble(
    city = c("Springfield", "Springfield", "New City"),
    state = "IL", county = c("A", "B", "C"),
    zhvi = c(200000, 300000, 100000), zori = c(2000, 1500, 1200),
    gross_yield_pct = c(12, 6, 14.4), est_cap_rate_pct = c(7.8, 3.9, 9.36),
    zhvi_yoy_pct = c(1, 2, 3)
  )
  existing <- markets[1:2, ]
  existing$zhvi <- 100000
  existing$zori <- 900
  existing$fips <- c("01001", "01003")
  existing$pop_2024 <- c(10000, 20000)
  existing$redfin_dom <- c(20, 40)
  existing$fmr_2br <- c(900, 1000)
  existing$monthly_cash_flow <- -999
  existing$investment_score <- -999
  existing$zori_vs_fmr_pct <- -999
  existing$fmr_flag_outlier <- FALSE
  result <- carry_rental_enrichment(markets, existing)
  expect_identical(names(result), names(existing))
  expect_equal(nrow(result), 3L)
  expect_equal(result$fips, c("01001", "01003", NA_character_))
  expect_equal(result$redfin_dom, c(20, 40, NA_real_))
  expect_equal(result$zhvi, markets$zhvi)
  rate <- 0.0725 / 12
  payment <- 150000 * rate / (1 - (1 + rate)^(-360))
  expect_equal(result$monthly_cash_flow[1], round(2000 * 0.65 - payment))
  expect_equal(result$zori_vs_fmr_pct[1], 122.2)
  expect_true(result$fmr_flag_outlier[1])
  expect_true(all(result$investment_score >= 0 & result$investment_score <= 100))
  expect_error(carry_rental_enrichment(markets, dplyr::bind_rows(
    existing, dplyr::mutate(existing[1, ], fips = "99999")
  )), "Ambiguous")
})
