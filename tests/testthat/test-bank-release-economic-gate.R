test_that("one-county quadrature agrees with independent integration of the squared funding gap", {
  cost <- calc_portfolio_liquidity(80,100,.5,.25,.25,.4,8,10,15,19,100,.04)
  integrate_loan <- function(x) vapply(x,function(i) {
    y <- function(j) pmax(0,4+40*(i-.75)-25*(j-.6))^2*dbeta(j,6,4)
    integrate(y,0,1,rel.tol=1e-8)$value * dbeta(i,6,2)
  },numeric(1))
  ref <- .04/200*integrate(integrate_loan,0,1)$value
  expect_equal(cost$expected_liq_penalty,ref,tolerance=5e-4)
  sim <- simulate_beta_portfolio_liquidity(80,100,.5,.25,.25,.4,8,10,15,19,100,.04,
                                            draws=100000,seed=42)
  expect_equal(sim$expected_liq_penalty,ref,tolerance=.015)
})
test_that("no common county still yields defined rates and savings", {
  x <- .make_bank_test_data()
  x$market_id <- x$bank_id
  x$s_cond_L <- x$s_cond_D <- rep(.5,6)
  z <- simulate(bank_fit(.make_bank_test_params(),x),pair=c("A","B"))
  expect_true(is.finite(z@model@result$saving_dollars["full"]))
  expect_true(all(is.na(z@diagnostics$counterfactual$summary$hhi$Mean_mean)))
})
