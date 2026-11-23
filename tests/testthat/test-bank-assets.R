test_that("total assets and measured pressure are required", {
  d <- .make_bank_test_data()
  p <- .make_bank_test_params()
  d$assets <- NULL
  expect_error(bank_fit(p,d),"assets")
  d <- .make_bank_test_data()
  d$liquidity_pressure <- NULL
  expect_error(bank_fit(p,d),"liquidity_pressure")
  names(p)[names(p)=="gamma_kappa"] <- "gamma_psi"
  expect_error(bank_fit(p,.make_bank_test_data()),"gamma_kappa")
})
