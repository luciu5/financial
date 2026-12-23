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
    expect_error(do.call(debt_fit, args), "matched product IDs")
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

test_that("two coupled markets recover slopes from one margin per market", {
    # Equal profit per market and debt equal to one market's profit imply
    # solvency at U1 + U2 < 1. Sales-weighted inside demand is 3/4 there.
    s <- c(.4, .6)
    k <- c(1, 2)
    markup <- as.numeric(outer(k, 1 / (1 - .75 * s)))
    prices <- c(3, 5, 4, 6)
    args <- list(prices = prices, shares = rep(s, each = 2),
        ownerPre = rep(c("a", "b"), each = 2), ownerPost = rep("ab", 4),
        productID = rep(c("x", "y"), each = 2), marketID = rep(c("s", "t"), 2),
        margins = markup / prices, debtPre = c(markup[1]*s[1], 0, markup[3]*s[2], 0),
        mktSize = c(1, .5), density = "uniform")
    args$margins[c(2, 3)] <- NA_real_
    fit <- do.call(debt_fit, args)
    expect_equal(-1 / fit@parameters$alpha, k, tolerance = 1e-6)
    expect_identical(fit@observed$margins, args$margins)
    expect_equal(unname(calcMC(fit)), prices - markup, tolerance = 1e-6)
    expect_equal(unname(calcMargins(fit)), markup / prices, tolerance = 1e-6)
    args$debtPre[] <- 0
    args$density <- "beta"
    args$shareOutParm <- c(2, 3)
    # At zero debt the sales-weighted inside share is (b + 1)/(a + b + 1).
    beta_markup <- as.numeric(outer(k, 1 / (1 - (4/6) * s)))
    args$margins <- beta_markup / prices
    args$margins[c(2, 3)] <- NA_real_
    expect_equal(-1 / do.call(debt_fit, args)@parameters$alpha, k, tolerance = 1e-6)
    args$margins <- c(.4, NA, .35, NA)
    expect_error(do.call(debt_fit, args), "locally identify")
    args$debtPre[1] <- 100
    expect_error(do.call(debt_fit, args), "no solvent markup")
})

test_that("rounded casino inputs recover independent constrained equilibrium forecasts", {
    d <- casinos
    market_size <- attr(d, "marketSize")
    games <- names(market_size)
    expect_equal(market_size[games], c(slots = 25000, tables = 5000))
    expect_identical(attr(market_size, "units"), "millions of US dollars wagered")
    expect_equal(d$property[which(d$slotMargin == 1)], c("Harrahs", "Tropicana", "Caesars"))
    expect_equal(sum(is.na(d$slotMargin)), 6)
    expect_identical(d$property[is.na(d$tableMargin)], "Ballys")
    fixed <- debt_fit(c(d$slotPrice, d$tablePrice),
        c(d$slotShare / sum(d$slotShare), d$tableShare / sum(d$tableShare)),
        c(d$slotMargin, d$tableMargin), ownerPre = rep(d$ownerPre, 2),
        ownerPost = rep(d$ownerPost, 2), marketID = rep(games, each = nrow(d)),
        productID = rep(d$property, 2), mktSize = market_size[games],
        debtPre = c(d$debtPre, numeric(9)), density = "uniform")
    m <- fixed@model
    expect_equal(sum(is.na(fixed@observed$margins)), 7)
    expect_equal(-1 / fixed@parameters$alpha, c(.069602615, .062135351), tolerance = 1e-6)
    expect_equal(unname(m@mcPre[m@productID == "Harrahs" & m@marketID == "slots"]), 0,
        tolerance = 1e-8)
    expect_true(all(m@mcPre >= 0))
    expect_lt(max(abs((m@prices - m@mcPre)/m@prices - calcMargins(fixed))), 1e-6)
    post <- d$debtPost[match(m@productID, d$property)] * (m@marketID == "slots")
    updated <- simulate(fixed, debtPost = post)
    index <- function(fit) {
        q <- calcShares(fit, FALSE, insideOnly = TRUE)
        m <- fit@model
        100 * (tapply(m@pricePost*q, m@marketID, sum) /
            tapply(m@pricePre*q, m@marketID, sum) - 1)
    }
    expect_equal(as.numeric(index(fixed)), c(3.6626758, .9521646), tolerance = 1e-5)
    expect_equal(as.numeric(index(updated)), c(5.273122, 1.0161141), tolerance = 1e-5)
})

test_that("partial-margin calibration and merger prices are invariant to currency units", {
    for (markets in 1:2) {
        prices <- if (markets == 1) c(3, 4) else c(3, 5, 4, 6)
        k <- seq_len(markets)
        share <- c(.4, .6)
        # With debt equal to half of total conditional profit, the
        # sales-weighted inside shares are 7/9 and 3/4 respectively.
        inside <- if (markets == 1) 7/9 else 3/4
        markup <- as.numeric(outer(k, 1 / (1 - inside * share)))
        debt <- .5 * markup * rep(share, each = markets) / rep(k, 2)
        margins <- markup / prices
        margins[if (markets == 1) 2 else c(2, 3)] <- NA
        run <- function(unit) debt_fit(prices * unit, rep(share, each = markets),
            margins, ownerPre = rep(c("A", "B"), each = markets),
            ownerPost = rep("AB", length(prices)), marketID = rep(k, 2),
            productID = rep(c("x", "y"), each = markets), debtPre = debt * unit,
            mktSize = 1/k, density = "uniform")
        base <- run(1)
        for (unit in c(1e-5, 1e12)) {
            fit <- run(unit)
            expect_equal(-1 / fit@parameters$alpha / unit, k, tolerance = 1e-6)
            expect_equal(unname(calcMC(fit)) / unit, prices - markup, tolerance = 1e-6)
            expect_equal(calcPrices(fit, FALSE) / unit, calcPrices(base, FALSE), tolerance = 1e-6)
            expect_equal(calcMargins(fit), calcMargins(base), tolerance = 1e-6)
        }
    }
})

test_that("debt sorting applies the same permutation to every product row", {
    for (markets in 1:2) {
        m <- rep(seq_len(markets), 3)
        firm <- rep(letters[1:3], each = markets)
        s <- rep(c(.2, .3, .5), each = markets)
        p <- seq_along(s) + 4
        rows <- list(prices = p, shares = s, margins = m / (1 - 2*s/3) / p,
            ownerPre = firm, ownerPost = ifelse(firm == "b", "a", firm),
            marketID = m, productID = firm, labels = paste(firm, m),
            debtPre = rep(0, length(p)), debtPost = p / 100,
            mcDelta = -seq_along(p) / 100, priceStart = p * 1.01)
        for (partial in c(FALSE, TRUE)) {
            if (partial) rows$margins[length(p)] <- NA
            fit <- function(i) do.call(debt_fit, c(lapply(rows, function(x) x[i]),
                list(density = "uniform", mktSize = seq_len(markets))))
            base <- fit(seq_along(p))
            shuffled <- fit(rev(seq_along(p)))
            for (field in names(rows)) {
                expect_equal(methods::slot(shuffled@model, field), methods::slot(base@model, field))
            }
            expect_equal(calcPrices(shuffled, FALSE), calcPrices(base, FALSE))
        }
    }
})

test_that("implicit IDs count products within each owner and market", {
    for (markets in 1:2) {
        owner <- rep(c("A", "B", "A"), markets)
        market <- rep(seq_len(markets), each = 3)
        shares <- rep(c(.2, .3, .5), markets)
        prices <- rep(c(5, 6, 7), markets)
        firm_share <- rep(c(.7, .3, .7), markets)
        args <- list(prices = prices, shares = shares, marketID = market,
            ownerPre = owner, ownerPost = owner, density = "uniform",
            margins = market / ((1 - 2 * firm_share / 3) * prices))
        expected <- rep(c("A1", "B1", "A2"), markets)
        expect_warning(fit <- do.call(debt_fit, args), "ownerPost.*ownerPre.*same")
        ord <- order(owner, expected, market)
        expect_equal(fit@model@productID, expected[ord])
        expect_equal(fit@model@prices, prices[ord])
        expect_equal(fit@model@marketID, as.character(market[ord]))
    }
})
