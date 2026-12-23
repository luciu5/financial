# A (permanent): an early optimizer exit can move default forecasts even when
# the price equations and probability identities at the reported fit all pass.
test_that("joint Beta calibration resolves concentration across starting values", {
    shares <- c(.3, .3, .4)
    cutoff <- 1 - .5 / (5 * shares)
    fit_from <- function(concentration) {
        fit <- antitrust::calibrate_model(financial::model_spec("debt"),
            prices = rep(10, 3), shares = shares, margins = rep(.5, 3),
            ownerPre = as.character(1:3), debtPre = rep(.5, 3), mktSize = 1,
            density = "beta", parmsStart = c(-mean(1 / (5 * (1 - shares))),
                                             rep(concentration / 2, 2)))
        shape <- fit@parameters$shareOutParm
        total <- sum(shape)
        mu <- shape[1] / total
        # For a single-product owner the effective outside share is the
        # sales-weighted Beta mean below its premerger solvency cutoff.
        outside <- shape[1] / (total + 1) *
            pbeta(cutoff, shape[1] + 1, shape[2] + 1) /
            pbeta(cutoff, shape[1], shape[2] + 1)
        margin <- -1 / (10 * fit@parameters$alpha * (1 - shares * (1 - outside)))
        residual <- c(.5 - margin, mean(cutoff) - mu,
                      var(cutoff) - mu * (1 - mu) / (total + 1))

        deal <- antitrust::simulate(fit, ownerPost = c("1", "1", "3"))
        risk <- financial::financial_results(deal)$uncertainty_delta
        c(objective = sum((100 * residual)^2),
          buyer_pre = unname(risk$default_prob_pre["1"]),
          buyer_post = unname(risk$default_prob_post["1"]),
          rival_post = unname(risk$default_prob_post["3"]))
    }

    results <- vapply(c(8, 20, 120, 300), fit_from, numeric(4))
    expect_true(all(is.finite(results)))
    expect_lt(max(results["objective", ]), .729)
    expect_true(all(apply(results, 1, function(x) diff(range(x))) < 1e-5))
})
