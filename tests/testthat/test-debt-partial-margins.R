test_that("one observed margin recovers solvent multiproduct markups and the merger", {
    # All three owners survive when the uniform outside share is below 1/2.
    # Sales weight a draw u by (1-u), giving weighted mean u of 2/9.
    shares <- c(.15, .15, .3, .4)
    prices <- c(6, 7, 8, 9)
    markup <- 2 / (1 - c(.3, .3, .3, .4) * 7 / 9)
    args <- list(prices = prices, shares = shares, ownerPre = c("A", "A", "B", "C"),
        ownerPost = c("A", "A", "A", "C"), debtPre = .5 * shares * markup,
        density = "uniform", productID = letters[1:4], margins = markup / prices)
    full <- do.call(debt_fit, args)
    for (withheld in list(2:4, c(1, 3))) {
        partial <- args
        partial$margins[withheld] <- NA_real_
        fit <- do.call(debt_fit, partial)
        expect_identical(fit@observed$margins, partial$margins)
        expect_equal(fit@parameters$alpha, -.5, tolerance = 1e-7)
        expect_equal(unname(calcMC(fit)), prices - markup, tolerance = 1e-7)
        expect_equal(unname(calcMargins(fit)), markup / prices, tolerance = 1e-7)
        expect_equal(calcPrices(fit, FALSE), calcPrices(full, FALSE), tolerance = 1e-5)
    }
})

test_that("partial debt fits distinguish identification, invalid observations and solvency", {
    args <- list(prices = c(6, 7, 8), shares = c(.2, .3, .5), ownerPre = letters[1:3],
        ownerPost = c("a", "a", "c"), margins = c(.4, NA, NA), density = "beta")
    expect_error(do.call(debt_fit, args), "fixed outside-share law")
    args$shareOutParm <- c(2, 3)
    # With zero debt, the weighted outside share is 2/(2+3+1).
    fit <- do.call(debt_fit, args)
    expect_equal(fit@parameters$alpha, -1 / (6 * .4 * (1 - .2 * 2/3)), tolerance = 1e-7)
    args$debtPre <- c(0, 10, 0)
    expect_error(do.call(debt_fit, args), "no solvent markup")
    args$margins[] <- NA_real_
    expect_error(do.call(debt_fit, args), "at least one observed")
    args$margins[1] <- NaN
    expect_error(do.call(debt_fit, args), "non-finite margins")
    args$margins[1] <- .4
    args$marketID <- c("slots", "tables", "slots")
    expect_error(do.call(debt_fit, args), "one market")
})

test_that("noisy observed margins determine the fixed-law least-squares slope", {
    # With zero debt and uniform outside share, markups are linear in -1/alpha.
    prices <- c(3, 5, 7)
    shares <- c(.2, .3, .5)
    margins <- c(.5, .42, NA)
    multiplier <- 1 / ((1 - 2/3 * shares) * prices)
    k <- sum(multiplier[1:2] * margins[1:2]) / sum(multiplier[1:2]^2)
    fit <- debt_fit(prices, shares, margins, ownerPre = letters[1:3],
        ownerPost = c("a", "a", "c"), density = "uniform")
    expect_equal(fit@parameters$alpha, -1/k, tolerance = 1e-7)
    expect_equal(unname(calcMargins(fit)), k * multiplier, tolerance = 1e-7)
})

test_that("a concentrated fixed law retains its root across low-survival trials", {
    # At cutoff .7, a symmetric Beta(1000,1000) puts effectively all mass
    # below the threshold. Trial markups near insolvency have tiny mass.
    s <- c(.2, .3, .5)
    prices <- c(6, 7, 8)
    markup <- 2 / (1 - s * (1 - 1000/2001))
    fit <- debt_fit(prices, s, c(markup[1] / prices[1], NA, NA),
        ownerPre = letters[1:3], ownerPost = c("a", "a", "c"),
        debtPre = .3 * s * markup, shareOutParm = c(1000, 1000))
    expect_equal(fit@parameters$alpha, -.5, tolerance = 1e-7)
    expect_equal(unname(calcMC(fit)), prices - markup, tolerance = 1e-7)
})
