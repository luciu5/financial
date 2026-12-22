test_that("construction routes are explicit", {
    expect_identical(financial::supportedModels()$family, c("debt", "bank"))
    expect_error(financial::model_spec("ba"), "family")
    expect_error(antitrust::calibrate_model(financial::model_spec("bank")), "specify_model")
    expect_error(antitrust::specify_model(financial::model_spec("debt")), "calibrate_model")
})

test_that("debt checks evaluate stored prices without solving again", {
    fit <- antitrust::calibrate_model(financial::model_spec("debt"),
        prices = rep(10, 3), shares = c(.3, .3, .4), margins = rep(.5, 3),
        ownerPre = c("1", "2", "3"), debtPre = rep(.5, 3), mktSize = 1, density = "beta")
    expect_error(antitrust::simulate(fit, debtPost = 1), "per product")
    expect_error(antitrust::simulate(fit, ownerPost = "a"), "per product")
    result <- antitrust::simulate(fit, ownerPost = c("1", "1", "3"))
    expect_true(all(financial_results(result)$prices$post > 0))
    expect_true(all(antitrust::checkEquilibrium(result)$status == "pass"))
    result@model@pricePost[1] <- result@model@pricePost[1] + .1
    expect_true(any(antitrust::checkEquilibrium(result)$status == "fail"))
})

test_that("bank checks cover both treasury regimes and identify draw failures", {
    fit <- antitrust::specify_model(financial::model_spec("bank"),
        parameters = .make_bank_test_params(), data = .make_bank_test_data())
    expect_identical(antitrust::checkEquilibrium(fit)$status, "unavailable")
    expect_error(antitrust::simulate(fit, ownerPost = c(A=1,A=1,C=2)), "once")
    expect_error(antitrust::simulate(fit, par = c("A","B")), "Unexpected")
    result <- antitrust::simulate(fit, pair = c("A", "B"))
    expect_identical(financial_results(result)$status, "completed")
    expect_identical(antitrust::checkEquilibrium(result)$status, c("pass","pass"))
    expect_true("unavailable" %in% antitrust::checkEquilibrium(result,"full")$status)
    expect_error(antitrust::checkEquilibrium(result, tolerance = NA_real_), "tolerance")
    result@diagnostics$counterfactual$draws$diagnostics$Value[1] <- Inf
    expect_identical(antitrust::checkEquilibrium(result)$status, c("fail","pass"))
})
