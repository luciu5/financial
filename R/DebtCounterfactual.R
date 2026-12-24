#' Merger simulation with debt
#'
#' `logit.debt()` calibrates consumer demand using Logit and then simulates
#' the price effect of a merger between two firms under the assumption that
#' all firms in the market are playing a differentiated-products Bertrand
#' pricing game with firm-level debt. Limited liability enters via a
#' default-threshold outside share.
#'
#' Let k denote the number of products produced by all firms across all
#' markets. Let f denote the number of firms producing products across all
#' markets. Let m denote the number of markets.
#'
#' @include DebtEquilibrium.R
#' @param shares A length k vector of product (quantity) shares. Values must
#'   be between 0 and 1.
#' @param prices A length k vector of product prices.
#' @param margins A length k vector of product margins in proportions
#'   (bounded between 0 and 1). Use `NA` for unobserved margins in one or two markets with a fixed outside-share law.
#' @param ownerPre A length k vector whose values indicate which firm
#'   produced a product pre-merger.
#' @param ownerPost A length k vector whose values indicate which firm
#'   produced a product post-merger.
#' @param debtPre A length k vector of product-row debt payment contributions
#'   in currency levels. Contributions are summed by pre-merger owner to form
#'   firm debt; do not repeat the complete firm payment on each product row.
#' @param debtPost a length k vector of post-merger debt payments. Default
#'   equals `debtPre`.
#' @param marketID A length k vector whose values indicate which market a
#'   product is sold in.
#' @param productID A length k vector whose values indicate a product's
#'   identity. When omitted, occurrences are numbered within owner and market
#'   in input order. Supply stable IDs for keyed simulations across fits.
#'   Two-market partial fits require explicit matched IDs.
#' @param mktSize A length m vector equal to market size. If shares sum to
#'   one, this also equals the size of the market.
#'   The default assigns one unit to each market.
#' @param density A length 1 vector equal to either `"beta"` (default) or
#'   `"uniform"`. If `"beta"`, the calibration routine assumes firm outside
#'   shares are sampled from a [stats::Beta] distribution and uses margin
#'   information to calibrate `shape1` and `shape2`. If `"uniform"`, then
#'   `shape1 = shape2 = 1`.
#' @param normIndex An integer specifying the product index against which
#'   the mean values of all other products in a market are normalized, in
#'   the fitted product order (sorted by pre-merger owner, product ID and market ID).
#' @param focal An integer (default 1) indicating which market is the
#'   "focal" market.
#' @param mcDelta A length k vector where each element equals the
#'   proportional change in a downstream firm's product-level marginal costs
#'   due to the merger. Default is 0, which assumes that the merger does not
#'   affect any products' marginal cost. Debt does not modify marginal cost.
#' @param priceOutside A length 1 vector indicating the price of the outside
#'   good. Default is 0.
#' @param priceStart A length k vector of starting values used to solve for
#'   downstream equilibrium prices. Default is the `prices` vector.
#' @param parmsStart A length `m + 2` vector whose first `m` elements are
#'   starting values for the price coefficients for each of the `m` markets.
#'   The final 2 elements are starting values for `shape1` and `shape2` of
#'   the [stats::Beta] distribution.
#' @param shareOutParm A length-2 numeric vector of Beta `shape1`/`shape2`
#'   parameters. If supplied, `density` calibration is skipped and this
#'   value is used directly (this is how `density = "uniform"` is
#'   implemented: `shareOutParm <- c(1, 1)`).
#' @param isMax If `TRUE`, runs a numerical check (via `numDeriv::genD()`,
#'   now explicitly namespace-qualified -- see Details) of whether the
#'   computed equilibrium price vector is a local profit maximum. Default is
#'   `FALSE`.
#' @param control.slopes A list of [stats::optim()] control parameters
#'   passed to the calibration routine optimizer (the `calcSlopes` method).
#' @param control.equ A list of [BB::BBsolve()] control parameters passed to
#'   the non-linear equation solver (the `calcPrices` method).
#' @section Calibration inputs:
#' With one market and a fixed outside-share law, each owner earns a common
#' dollar markup across its products. One observed margin identifies the
#' price coefficient when the other firms admit solvent, nonnegative-cost
#' solutions. With several reported margins, calibration minimizes squared
#' proportional-margin errors over the reported products. All products enter
#' profits and pricing conditions. The supplied margins retain their missing
#' values. Use [antitrust::calcMargins()] to obtain fitted values.
#' With two markets, supply the same product IDs in both markets. The two
#' market-specific markups for each owner share a solvency condition. The
#' fit minimizes squared errors on reported proportional margins subject to
#' all pricing equations and nonnegative costs. It requires local identification
#' of both price slopes. More than two markets or an estimated outside-share
#' law require complete margins.
#'
#' @param control.cub A list of [cubature::cubintegrate()] control
#'   parameters used for the multi-market, non-uniform-density outside-share
#'   integration.
#' @param labels A k-length vector of labels. Default is
#'   `paste(ownerPre, productID, marketID, sep = ":")`.
#' @param ... Additional options to feed to the [BB::BBsolve()] optimizer
#'   used to solve for equilibrium prices.
#'
#' @details Using product prices, quantity shares, and observed product margins, `logit.debt` recovers the price
#' coefficient and product mean valuations in a Logit demand model, subject
#' to a firm-level debt/limited-liability default threshold. `logit.debt`
#' then uses these calibrated parameters to simulate a merger between two
#' firms.
#'
#' @return `logit.debt` returns an instance of class
#'   \code{\linkS4class{LogitDebt}}.
#' @author Charles Taragin \email{ctaragin+antitrustr@gmail.com}
#' @examples
#' debt <- logit.debt(
#'   prices = c(10, 10, 10), shares = c(.3, .3, .4),
#'   margins = c(.5, .5, .5),
#'   ownerPre = c("1", "2", "3"), ownerPost = c("1", "1", "3"),
#'   debtPre = c(.5, .5, .5), mktSize = 1, density = "beta"
#' )
#' stopifnot(all(is.finite(debt@pricePost)))
#' debt@pricePost
#' @export
logit.debt <- function(prices, shares, margins,
    ownerPre, ownerPost,
    debtPre = rep(0, length(prices)),
    debtPost = debtPre,
    marketID = as.character(rep(1, length(prices))),
    productID,
    mktSize = rep(1, length(unique(marketID))),
    density = c("beta", "uniform"),
    normIndex = 1,
    focal = 1,
    mcDelta = rep(0, length(prices)),
    priceOutside = 0,
    priceStart = prices,
    parmsStart,
    shareOutParm,
    isMax = FALSE,
    control.slopes,
    control.equ,
    control.cub,
    labels,
    ...) {
    density <- match.arg(density)
    if (missing(shareOutParm)) shareOutParm <- rep(NA_real_, 2)
    if (density == "uniform") shareOutParm <- rep(1, 2)
    missing_margin <- is.na(margins) & !is.nan(margins)
    invalid <- !is.finite(margins) & !missing_margin
    if (any(invalid)) {
        .debt_stop("equilibrium_failure", paste0("non-finite margins at product positions: ",
            paste(which(invalid), collapse = ", ")))
    }
    if (any(missing_margin) && (all(missing_margin) || anyNA(shareOutParm) ||
        length(unique(marketID)) > 2L)) {
        .debt_stop("equilibrium_failure", paste0("partial margins require one or two markets, a fixed outside-share law, ",
            "and at least one observed margin; missing product positions: ",
            paste(which(missing_margin), collapse = ", ")))
    }

    two_market_partial <- any(missing_margin) && length(unique(marketID)) == 2L
    if (two_market_partial &&
        (missing(productID) || length(prices) %% 2L != 0L)) {
        .debt_stop("equilibrium_failure", "two-market partial calibration requires matched product IDs in both markets")
    }

    if (missing(productID)) {
        productID <- stats::ave(seq_along(prices), ownerPre, marketID, FUN = seq_along)
        productID <- paste0(ownerPre, productID)
    }

    if (length(priceStart) != length(prices) || (!missing(labels) && length(labels) != length(prices))) {
        stop("priceStart and labels must each contain one value per product row")
    }
    mktData <- data.frame(
        marketID, productID, prices, shares, margins, ownerPre, ownerPost,
        debtPre, debtPost, mcDelta, priceStart
    )

    if (missing(parmsStart)) {
        ## set starting value of alpha to average of single-product equilibrium margin
        parmsStart <- with(mktData, tapply(-1 / (margins * prices * (1 - shares)), marketID, mean, na.rm = TRUE))
        ## set starting values of shareOutParm to Beta(4,4)
        parmsStart <- c(as.numeric(parmsStart), 4, 4)
    }

    row_order <- with(mktData, order(ownerPre, productID, marketID))
    if (!missing(labels)) mktData$labels <- labels
    mktData <- mktData[row_order, ]

    if (missing(labels)) mktData$labels <- with(mktData, paste(ownerPre, productID, marketID, sep = ":"))
    nMarkets <- length(unique(marketID))

    ## Create LogitDebt container to store relevant data
    result <- new("LogitDebt",
        prices = mktData$prices, shares = mktData$shares,
        margins = mktData$margins,
        debtPre = mktData$debtPre,
        debtPost = mktData$debtPost,
        mktSize = mktSize,
        normIndex = normIndex,
        focal = focal,
        density = density,
        shareOutParm = shareOutParm,
        ownerPre = as.character(mktData$ownerPre),
        ownerPost = as.character(mktData$ownerPost),
        mcDelta = mktData$mcDelta,
        subset = rep(TRUE, length(mktData$prices)),
        marketID = as.character(mktData$marketID),
        productID = as.character(mktData$productID),
        priceStart = mktData$priceStart,
        parmsStart = parmsStart,
        labels = mktData$labels
    )

    if (!missing(control.slopes)) {
        result@control.slopes <- control.slopes
    }
    if (!missing(control.equ)) {
        result@control.equ <- control.equ
    }
    if (!missing(control.cub)) {
        result@control.cub <- control.cub
    }

    ## Calculate Demand Slope Coefficients
    result <- calcSlopes(result)

    ## Calculate marginal cost
    # The joint two-market fit already solved and verified pre-merger costs.
    if (!two_market_partial) result@mcPre <- calcMC(result, TRUE)
    result@mcPost <- calcMC(result, FALSE)

    ## Solve Non-Linear System for Price Changes
    result@pricePre <- calcPrices(result, preMerger = TRUE, isMax = isMax, ...)
    result@pricePost <- calcPrices(result, preMerger = FALSE, isMax = isMax, ...)

    return(result)
}

#' Construct a `FinancialFit`-compatible debt fit
#'
#' Calibrate the debt/limited-liability model and solve the supplied post-merger
#' scenario. Compare the two states by passing the returned `DebtFit` to
#' [antitrust::calcPrices()], [antitrust::calcShares()], [antitrust::calcMC()]
#' or [antitrust::calcMargins()]. Pass the fit to [antitrust::simulate()]
#' to change the proposed ownership or debt and solve again. This is
#' a separate constructor route from antitrust's `calibrate()`/`specify()` registry.
#'
#' For payment units, prices and default/survival interpretation, read
#' `vignette("debt-default-merger", package = "financial")` when available,
#' or follow the source-guide link in the repository README.
#'
#' @param ... Arguments forwarded to [logit.debt()].
#' @return A `DebtFit` object whose `model` slot holds the calibrated
#'   `LogitDebt` result, `parameters` holds the calibrated `alpha`/`meanval`
#'   slopes and `shareOutParm`, and `observed` holds the identifying
#'   pre-merger inputs.
#' @export
debt_fit <- function(...) {
    model <- logit.debt(...)

    new("DebtFit",
        spec = list(family = "debt", demand = "logit", conduct = "bertrand"),
        model = model,
        parameters = list(
            alpha = model@slopes$alpha,
            meanval = model@slopes$meanval,
            shareOutParm = model@shareOutParm
        ),
        observed = list(
            prices = model@prices,
            shares = model@shares,
            margins = model@margins,
            ownerPre = model@ownerPre,
            debtPre = model@debtPre,
            marketID = model@marketID,
            labels = model@labels
        ),
        diagnostics = list(
            status = "completed",
            model_class = "LogitDebt",
            density = model@density
        )
    )
}

#' `simulate()`/`simulate_steps()`/`respecify()` for `DebtFit`
#'
#' Re-solve one ownership/payment exposure scenario under the calibrated demand
#' and Beta outside-share law. `simulate()` returns a `DebtFit` with price and
#' default/survival diagnostics; `simulate_steps()` and `respecify()` deliberately
#' error because sequential paths and primitive respecification are unsupported.
#' The diagnostics use post-minus-pre differences, with missing comparisons for
#' absorbed firm labels. See the debt task guide for the comparison baseline.
#'
#' Supply stable `productID` values when fitting. Automatically generated
#' IDs depend on the order of observations within each owner and market.
#' If products appear only once, name each vector by `productID` in any order.
#' Each named vector must cover every fitted ID exactly once. Names are
#' matched independently and are never interpreted as owner IDs or labels.
#' For products repeated across markets, use `updates` with both IDs.
#'
#' Unnamed vectors remain positional in fitted order, sorted by `ownerPre`,
#' `productID`, then `marketID`. Inspect this order with
#' `data.frame(object@model@productID, object@model@marketID)`.
#' Before version 0.2.0.9008, names were ignored. Use `unname()` only
#' after verifying the fitted order if names are incidental.
#' Every `debtPost` entry must be finite. Use zero for a row whose payment
#' is already included on another row of the same post-merger firm.
#'
#' @param object A `DebtFit`.
#' @param ownerPost A vector of nonblank post-merger owner IDs or `NULL` to
#'   reuse `object`'s currently fitted post-merger ownership.
#' @param debtPost Optional post-merger product-row payment contributions,
#'   summed by post-merger owner; default reuses the currently fitted
#'   `debtPost`.
#' @param ... Additional arguments forwarded to [antitrust::calcPrices()] (e.g.
#'   `isMax`).
#' @param updates Optional data frame supplied by name instead of either
#'   vector. Include `productID`, `marketID`, and one or both of `ownerPost`
#'   and `debtPost`. Include each fitted product-market pair exactly once,
#'   in any order. An omitted value column retains the fitted values.
#' @return An updated `DebtFit`.
#' @examples
#' fit <- debt_fit(prices = rep(10, 3), shares = c(.4, .3, .3),
#'   margins = rep(.5, 3), productID = c("C", "A", "B"),
#'   ownerPre = c("3", "1", "2"), ownerPost = c("3", "1", "1"),
#'   debtPre = rep(.5, 3), mktSize = 1)
#' result <- antitrust::simulate(fit, ownerPost = c(C = "3", A = "1", B = "1"),
#'   debtPost = c(B = .45, C = .35, A = .6))
#' financial_results(result)$prices
#' @name DebtFit-lifecycle
#' @rdname DebtFit-lifecycle
NULL

# Compare the probability of insolvency under the same outside-share law.
# A firm absent from one ownership structure has no risk for that stage.
.debt_uncertainty_delta <- function(model) {
    pre <- .debt_shares(model, TRUE, risk = TRUE)
    post <- .debt_shares(model, FALSE, risk = TRUE)
    firms <- union(colnames(pre), colnames(post))
    aligned <- function(x, field) {
        stats::setNames(x[field, match(firms, colnames(x))], firms)
    }
    before <- aligned(pre, "default")
    after <- aligned(post, "default")
    list(
        firm = firms,
        threshold_pre = aligned(pre, "threshold"),
        threshold_post = aligned(post, "threshold"),
        default_prob_pre = before,
        default_prob_post = after,
        delta_default_prob = after - before,
        delta_survival_mass = before - after
    )
}

# Map a complete set of keys to fitted rows. Encode pairs with integer
# positions so punctuation in either user-supplied ID cannot create aliases.
.debt_update_order <- function(model, productID, marketID = NULL) {
    id <- function(x) {
        if (!is.atomic(x) || !is.null(dim(x)) || anyNA(x) ||
            any(!nzchar(trimws(as.character(x)))))
            stop("Each productID and marketID must be a nonmissing, nonblank identifier.")
        as.character(x)
    }
    fitted <- id(model@productID)
    supplied <- id(productID)
    if (is.null(marketID)) {
        if (anyDuplicated(fitted))
            stop("Named vectors require unique productID values. Use updates with productID and marketID.")
    } else {
        markets <- id(model@marketID)
        pair <- function(p, m) paste(match(p, fitted), match(m, markets))
        supplied <- pair(supplied, id(marketID))
        fitted <- pair(fitted, markets)
        if (anyDuplicated(fitted))
            stop("Fitted productID and marketID pairs must be unique for keyed updates.")
    }
    index <- match(fitted, supplied)
    if (length(supplied) != length(fitted) || anyDuplicated(supplied) || anyNA(index))
        stop("Supply each fitted productID or productID and marketID pair exactly once.")
    index
}

#' @rdname DebtFit-lifecycle
#' @export
setMethod("simulate", "DebtFit", function(object, ownerPost = NULL, debtPost = NULL, ...,
                                         updates = NULL) {
    model <- object@model
    if (!is.null(updates)) {
        if (!is.null(ownerPost) || !is.null(debtPost))
            stop("Supply updates or post-merger vectors, not both.")
        keys <- c("productID", "marketID")
        values <- c("ownerPost", "debtPost")
        fields <- names(updates)
        if (!is.data.frame(updates) || anyDuplicated(fields) ||
            !all(keys %in% fields) || !any(values %in% fields) ||
            !all(fields %in% c(keys, values)))
            stop("updates must be a data frame with productID, marketID and ownerPost and/or debtPost.")
        index <- .debt_update_order(model, updates[["productID"]], updates[["marketID"]])
        ownerPost <- updates[["ownerPost"]]
        debtPost <- updates[["debtPost"]]
    }
    align <- function(x) {
        if (is.null(x)) return(NULL)
        if (!is.atomic(x) || !is.null(dim(x)))
            stop("Supply ownerPost and debtPost as vectors.")
        if (!is.null(updates)) return(x[index])
        if (is.null(names(x))) return(x)
        x[.debt_update_order(model, names(x))]
    }
    ownerPost <- align(ownerPost)
    debtPost <- align(debtPost)
    n <- length(model@pricePre)
    if (!is.null(ownerPost) && (length(ownerPost) != n || anyNA(ownerPost) ||
                               any(!nzchar(trimws(as.character(ownerPost)), keepNA = FALSE))))
        stop("Supply one nonblank ownerPost per product.")
    if (!is.null(debtPost) && (!is.numeric(debtPost) || length(debtPost) != n ||
                              any(!is.finite(debtPost))))
        stop("Supply one finite debtPost per product.")
    if (!is.null(ownerPost)) model@ownerPost <- as.character(ownerPost)
    if (!is.null(debtPost)) model@debtPost <- as.numeric(debtPost)

    model@mcPost <- calcMC(model, preMerger = FALSE)
    model@pricePost <- calcPrices(model, preMerger = FALSE, ...)

    object@model <- model
    object@diagnostics$route <- "simulate"
    ## First-class uncertainty-delta output (ARCHITECTURE "Counterfactual
    ## uncertainty response"): how the merger changes each firm's default risk.
    object@diagnostics$uncertainty_delta <- tryCatch(
        .debt_uncertainty_delta(model),
        error = function(e) list(error = conditionMessage(e))
    )
    object
})

## simulate_steps() / respecify(): intentionally NOT overridden for DebtFit.
## They inherit FinancialFit's default-reject methods (FinancialArchitecture.R),
## which stop() with an explicit, family-named message rather than silently
## falling through to unrelated economics. See the roxygen note above.
