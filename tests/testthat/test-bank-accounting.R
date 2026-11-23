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
