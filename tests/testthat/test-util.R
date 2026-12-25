test_that("util_price() is the unit cost of CES and CET functions", {
  set.seed(1234)

  size <- 5
  prices <- runif(size)
  quantities <- runif(size)
  prices_new <- runif(size)

  f_ces <- util_ces(-1.5) |>
    util_calibrate(prices, quantities)
  test_util_price(f_ces, prices_new, price_ces(f_ces, prices_new))

  f_ces <- util_ces(0.5) |>
    util_calibrate(prices, quantities)
  test_util_price(f_ces, prices_new, price_ces(f_ces, prices_new))

  # For CET functions, the same formula gives the unit revenue
  f_cet <- util_cet(1.5) |>
    util_calibrate(prices, quantities)
  test_util_price(f_cet, prices_new, price_ces(f_cet, prices_new))
})

test_that("util_price() is the unit cost of Cobb-Douglas functions", {
  set.seed(1234)

  size <- 5
  prices <- runif(size)
  quantities <- runif(size)
  prices_new <- runif(size)

  f <- util_cobb_douglas() |>
    util_calibrate(prices, quantities)
  test_util_price(
    f,
    prices_new,
    prod((prices_new / f$weights)^f$weights) / f$efficiency
  )
})

test_that("util_price() is the unit cost of Leontief and linear functions", {
  set.seed(1234)

  size <- 5
  prices <- runif(size)
  quantities <- runif(size)
  prices_new <- runif(size)

  f <- util_leontief() |>
    util_calibrate(prices, quantities)
  test_util_price(f, prices_new, sum(f$weights * prices_new) / f$efficiency)

  f <- util_linear(efficiency = 2, weights = runif(size))
  test_util_price(f, prices_new, min(prices_new / f$weights) / f$efficiency)
})

test_that("util_price() is the unit cost of iceberg trade costs", {
  f <- util_trade_iceberg(cost = 1.2)

  test_util_price(f, 2, 2.4)
})

test_that("util_price() equals the calibrated price", {
  set.seed(1234)

  size <- 5
  prices <- runif(size)
  quantities <- runif(size)

  f <- util_ces(0.5) |>
    util_calibrate(prices, quantities)
  expect_equal(
    util_price(f, prices),
    sum(prices * quantities) / f(quantities),
    tolerance = 1e-6
  )
})
