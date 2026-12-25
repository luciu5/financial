test_that("both simulations use the observed balance sheet and each instrument's profit derivative", {
  fit <- bank_fit(.make_bank_test_params(),.make_bank_test_data())
  market <- simulate(fit,pair=c("A","B"),min_volume=0)@model
  sol <- market@result
  expect_equal(antitrust::calcPrices(market, pre = TRUE), sol$pre$rates)
  expect_equal(antitrust::calcPrices(market, pre = FALSE), sol$full$rates)
  expect_equal(antitrust::calcPrices(market, pre = FALSE, dynamicLiquidity = FALSE),
               sol$comp$rates)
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
  x <- antitrust::compare(result, outcomes = "price", reference = "final")
  expect_setequal(x$market, c("Loans", "Deposits"))
  rates <- financial_results(result)$draws$rates
  expect_identical(rates$Instrument, rep(c("Loans", "Deposits"), each = 2))
  for (instrument in c("Loans", "Deposits")) {
    row <- rates$Instrument == instrument
    expect_equal(x$post[x$market == instrument],
                 weighted.mean(rates$Full_Rate[row], rates$Full_Volume_B[row]))
  }
  stored <- result
  stored@diagnostics$counterfactual$draws$rates$Instrument <- NULL
  final <- function(fit) antitrust::compare(fit, outcomes = "price", reference = "final")$post
  expect_equal(final(stored), x$post)
  result@diagnostics$counterfactual$draws$rates$Product <- paste("Account", 1:4)
  expect_equal(final(result), x$post)
  stored@diagnostics$counterfactual$draws$rates$Product[1] <- "Unknown"
  expect_error(final(stored), "Unknown bank rate instrument")
  result@diagnostics$counterfactual$draws$rates$Instrument[1] <- NA_character_
  expect_error(final(result), "Unknown bank rate instrument")
})
