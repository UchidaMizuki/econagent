test_that("Linearly homogeneous CES utility works", {
  set.seed(1234)

  size <- 5
  prices <- runif(size)
  quantities <- runif(size)
  quantities[[size]] <- 0
  income <- runif(1)
  utility <- runif(1)

  substitution <- runif(1)
  f <- util_ces(substitution) |>
    util_calibrate(prices = prices, quantities = quantities)

  test_util_calibrate(f, prices, quantities)
  test_util_demand(f, prices, income = income, utility = utility)
  test_util_expenditure(f, prices, utility = utility)
  test_util_indirect(f, prices, income = income)
  test_util_gradient(f, quantities)
  test_util_demand_gradient(f, prices, income = income, utility = utility)
  test_util_expenditure_gradient(f, prices, utility = utility)
  test_util_indirect_gradient(f, prices, income = income)
})

test_that("Non-linearly homogeneous CES utility works", {
  set.seed(1234)

  size <- 5
  prices <- runif(size)
  quantities <- runif(size)
  quantities[[size]] <- 0
  income <- runif(1)
  utility <- runif(1)

  substitution <- runif(1)
  homogeneity <- runif(1)
  efficiency <- runif(1)
  weights <- runif(size)
  weights[quantities == 0] <- 0

  f <- util_ces(
    substitution,
    homogeneity = homogeneity,
    efficiency = efficiency,
    weights = weights
  )

  test_util_demand(f, prices, income = income, utility = utility)
  test_util_expenditure(f, prices, utility = utility)
  test_util_indirect(f, prices, income = income)
  test_util_gradient(f, quantities)
  test_util_demand_gradient(
    f,
    prices,
    income = income,
    utility = utility,
    type = "marshallian"
  )
  test_util_expenditure_gradient(f, prices, utility = utility)
  test_util_indirect_gradient(f, prices, income = income)
})

test_that("util_calibrate.econ_util_ces() resolves 0/0 weights to 0", {
  f <- util_ces(substitution = 0.5) |>
    util_calibrate(prices = c(1, 1, 5), quantities = c(0, 0, 0))

  expect_equal(f$weights, c(0, 0, 0))
})

test_that("util_calibrate.econ_util_ces() rejects negative quantities", {
  expect_snapshot(
    util_ces(substitution = 0.5) |>
      util_calibrate(prices = c(1, 1, 5), quantities = c(2, -2, 0)),
    error = TRUE
  )
})

test_that("util_ces() validates `substitution`", {
  expect_snapshot(error = TRUE, {
    util_ces(0)
    util_ces(1)
    util_ces(1.5)
    util_ces(-Inf)
  })
})
