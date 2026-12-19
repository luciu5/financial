test_that("both simulations use the observed balance sheet and each instrument's profit derivative", {
  fit <- bank_fit(.make_bank_test_params(),.make_bank_test_data())
  sol <- simulate(fit,pair=c("A","B"),min_volume=0)@model@result
  expect_lt(max(abs(sol$pre$gradient)),1e-9)
  for (stage in c("comp","full")) {
    expect_lt(sol[[stage]]$error,1e-7)
    expect_equal(length(sol[[stage]]$costs),if(stage=="comp") 3 else 2)
  }
  expect_equal(sol$game$banks$pressure,c(5,4,6))
  expect_false(isTRUE(all.equal(sol$pre$costs[["1"]]$cost,sol$comp$costs[["1"]]$cost)))
  expect_equal(unname(sol$saving_bps),unname(1e4*sol$saving_dollars/sol$merged_assets))
})

test_that("loan and deposit balances never share a rate basket", {
  fit <- bank_fit(.make_bank_test_params(), .make_bank_test_data())
  result <- simulate(fit, pair = c("A", "B"), min_volume = 0)
  x <- compare(result, outcomes = "price", reference = "final")
  expect_setequal(x$market, c("Loans", "Deposits"))
  rates <- financial_results(result)$draws$rates
  loans <- grepl("Loans$", rates$Product)
  expect_equal(x$post[x$market == "Loans"],
               weighted.mean(rates$Full_Rate[loans], rates$Full_Volume_B[loans]))
})
