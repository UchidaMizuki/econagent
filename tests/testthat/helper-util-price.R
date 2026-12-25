test_util_price <- function(f, prices, price) {
  expect_equal(util_price(f, prices), price, tolerance = 1e-6)

  gradient <- util_price(f, prices, gradient = TRUE)
  expect_equal(
    gradient,
    util_price_gradient_numerical(f, prices),
    tolerance = 1e-6
  )
  # Euler's theorem for linearly homogeneous price functions
  expect_equal(sum(prices * gradient), price, tolerance = 1e-6)
}

util_price_gradient_numerical <- function(f, prices, h = 1e-6) {
  size <- length(prices)
  gradient <- double(size)

  for (i in seq_len(size)) {
    prices_plus <- prices_minus <- prices
    prices_plus[[i]] <- prices_plus[[i]] + h
    prices_minus[[i]] <- prices_minus[[i]] - h

    gradient[[i]] <- (util_price(f, prices_plus) -
      util_price(f, prices_minus)) /
      (2 * h)
  }
  gradient
}

price_ces <- function(f, prices) {
  substitution <- f$substitution
  sum(
    f$weights^(1 / (1 - substitution)) *
      prices^(substitution / (substitution - 1))
  )^((substitution - 1) / substitution) /
    f$efficiency
}
