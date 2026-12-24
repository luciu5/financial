# A fixed positional scenario is the benchmark for each keyed simulation.
expect_same_debt_scenario <- function(actual, reference) {
    expect_identical(actual@model@ownerPost, reference@model@ownerPost)
    expect_identical(actual@model@debtPost, reference@model@debtPost)
    expect_equal(actual@model@pricePost, reference@model@pricePost)
    a <- actual@diagnostics$uncertainty_delta
    b <- reference@diagnostics$uncertainty_delta
    expect_null(a$error)
    expect_true(any(is.finite(a$default_prob_post)))
    expect_equal(a$default_prob_post, b$default_prob_post)
}

test_that("named payment and ownership vectors align independently by product", {
    rows <- data.frame(productID = c("C", "A", "B"), prices = 10,
        shares = c(.4, .3, .3), margins = .5, ownerPre = c("3", "1", "2"),
        ownerPost = c("3", "1", "3"), debtPre = .5)
    fit <- function(i) do.call(debt_fit, as.list(rows[i, ]))
    original <- fit(1:3)
    reference <- antitrust::simulate(original, c("1", "1", "3"), c(.6, .45, .35))
    owner <- c(C = "3", A = "1", B = "1")
    debt <- c(B = .45, C = .35, A = .6)
    for (model in list(original, fit(c(3, 1, 2)))) {
        for (i in list(1:3, 3:1)) {
            result <- antitrust::simulate(model, ownerPost = owner[i], debtPost = debt[i])
            expect_same_debt_scenario(result, reference)
        }
    }
    expect_same_debt_scenario(antitrust::simulate(original, debtPost = debt),
        antitrust::simulate(original, debtPost = c(.6, .45, .35)))
    expect_same_debt_scenario(antitrust::simulate(original, ownerPost = owner,
        debtPost = c(.6, .45, .35)), reference)

    for (ids in list(c("A", "A", "C"), c("A", "B", "X"), c("", "B", "C"),
                     c("A", NA, "C"), c("A", "B", " "))) {
        expect_error(antitrust::simulate(original, ownerPost = setNames(owner, ids)), "productID")
        expect_error(antitrust::simulate(original, debtPost = setNames(debt, ids)), "productID")
    }
    for (blank in c("", " \t ")) {
        expect_error(antitrust::simulate(original, ownerPost = replace(owner, 1, blank)), "nonblank")
    }
    expect_error(antitrust::simulate(original, ownerPost = owner[-1]), "exactly once")
    expect_error(antitrust::simulate(original, debtPost = c(debt, D = 0)), "exactly once")
    expect_error(antitrust::simulate(original, debtPost = replace(debt, 2, NA)), "finite")
})

test_that("product and market pairs align uniquely even when IDs contain separators", {
    # x:y + a and x + y:a would collide if joined with a colon.
    firm <- rep(letters[1:3], each = 2)
    share <- rep(c(.2, .3, .5), each = 2)
    price <- 5:10
    rows <- data.frame(prices = price, shares = share,
        margins = rep(1:2, 3) / (1 - 2 * share / 3) / price,
        ownerPre = firm, ownerPost = ifelse(firm == "b", "a", firm),
        productID = rep(c("x:y", "x", "z"), each = 2),
        marketID = rep(c("a", "y:a"), 3), debtPre = 0)
    fit <- function(i) do.call(debt_fit, c(as.list(rows[i, ]),
        list(density = "uniform", mktSize = 1:2)))
    original <- fit(1:6)
    update <- rows[c("productID", "marketID", "ownerPost")]
    update$debtPost <- price / 100
    reference <- antitrust::simulate(original, update$ownerPost, update$debtPost)
    for (model in list(original, fit(c(5, 3, 1, 2, 6, 4)))) {
        for (i in list(6:1, c(3, 1, 6, 5, 4, 2))) {
            result <- antitrust::simulate(model, updates = update[i, ])
            expect_same_debt_scenario(result, reference)
        }
    }
    expect_same_debt_scenario(antitrust::simulate(original, updates = update[6:1, -3]), reference)
    reassign <- transform(update[6:1, -4], ownerPost = ifelse(productID == "x:y", "a", "b"))
    expect_same_debt_scenario(antitrust::simulate(original, updates = reassign),
        antitrust::simulate(original, ownerPost = rep(c("a", "b", "b"), each = 2)))
    expect_error(antitrust::simulate(original,
        debtPost = setNames(update$debtPost, update$productID)), "unique productID")
    expect_error(antitrust::simulate(original, updates = update, ownerPost = firm), "not both")
    expect_error(antitrust::simulate(original, updates = update, debtPost = price), "not both")
    for (bad in list(update[-1, ], update[c(1, 1, 3:6), ],
                     transform(update, marketID = "unknown"),
                     transform(update, productID = NA_character_),
                     transform(update, marketID = " "))) {
        expect_error(antitrust::simulate(original, updates = bad), "productID")
    }
    for (bad in list(as.list(update), update[-2], update[1:2], update[c(1:4, 4)],
                     transform(update, extra = 1))) {
        expect_error(antitrust::simulate(original, updates = bad), "data frame")
    }
    for (blank in c("", " \t ")) {
        bad <- transform(update, ownerPost = factor(replace(ownerPost, 2, blank)))
        expect_error(antitrust::simulate(original, updates = bad), "nonblank")
    }
    expect_error(antitrust::simulate(original, updates = transform(update, debtPost = Inf)), "finite")
    duplicate <- original
    duplicate@model@marketID[1] <- duplicate@model@marketID[2]
    expect_error(antitrust::simulate(duplicate, updates = update), "pairs must be unique")
})
