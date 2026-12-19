# Financial models use the shared construction generics with a local registry.
supportedModels <- function() {
    data.frame(
        family = c("debt", "bank"),
        demand = c("logit", "loan-deposit"),
        conduct = c("bertrand", "nash-in-rates"),
        variant = c("limited-liability", "liquidity"),
        class = c("DebtFit", "BankFit"),
        calibrator = c("debt_fit", NA_character_),
        calibrate = c(TRUE, FALSE), specify = c(FALSE, TRUE),
        simulate = TRUE, observed_synthetic = FALSE, path = FALSE,
        ownership = TRUE, costs = FALSE, entry = FALSE, exit = FALSE,
        quality = FALSE, tariff = FALSE, quota = FALSE, welfare = FALSE,
        validation = c("price FOCs", "projected rate FOCs"), full_check = "none"
    )
}

model_spec <- function(family) {
    models <- supportedModels()
    if (!is.character(family) || length(family) != 1L || !family %in% models$family)
        stop("Choose one financial family, 'debt' or 'bank'.", call. = FALSE)
    row <- models[models$family == family, c("family", "demand", "conduct", "variant")]
    structure(as.list(row), class = "financial_model_spec")
}

calibrate_model.financial_model_spec <- function(spec, ...) {
    if (!identical(spec, model_spec("debt")))
        stop("Use specify_model() with supplied bank parameters.", call. = FALSE)
    args <- list(...)
    if ("ownerPost" %in% names(args)) return(debt_fit(...))
    # A no-change baseline is intentional until simulate() supplies a merger.
    args$ownerPost <- args[["ownerPre"]]
    withCallingHandlers(do.call(debt_fit, args), warning = function(w) {
        if (identical(conditionMessage(w), "'ownerPost' and 'ownerPre' are the same"))
            invokeRestart("muffleWarning")
    })
}

specify_model.financial_model_spec <- function(spec, ...) {
    if (!identical(spec, model_spec("bank")))
        stop("Use calibrate_model() with observed debt inputs.", call. = FALSE)
    bank_fit(...)
}

financial_results <- function(object) {
    if (is(object, "DebtFit")) {
        model <- object@model
        delta <- object@diagnostics$uncertainty_delta
        if (is.null(delta)) delta <- .debt_uncertainty_delta(model)
        return(list(prices = data.frame(product = model@productID,
                                       pre = model@pricePre, post = model@pricePost),
                    uncertainty_delta = delta))
    }
    if (is(object, "BankFit")) {
        d <- object@diagnostics
        return(c(list(status = d$status, failures = d$failures), d$counterfactual))
    }
    stop("Supply a DebtFit or BankFit.", call. = FALSE)
}

.check_rows <- function(stage, check, product, value, tolerance, message = "") {
    if (!is.numeric(tolerance) || length(tolerance) != 1L ||
        !is.finite(tolerance) || tolerance <= 0)
        stop("tolerance must be one positive finite number.", call. = FALSE)
    status <- ifelse(is.finite(value) & abs(value) <= tolerance, "pass", "fail")
    data.frame(stage, check, product, value, tolerance, status, message, row.names = NULL)
}

.finish_checks <- function(rows, level, tolerance) {
    if (level == "full" || is.null(rows)) {
        extra <- if (is.null(rows))
            .check_rows("bank", "rates", NA_character_, NA_real_, tolerance,
                        "Run simulate() before checking bank rates.") else
            .check_rows("full", "curvature", NA_character_, NA_real_, tolerance,
                        "Second-order checks are unavailable for financial models.")
        extra$status <- "unavailable"
        rows <- rbind(rows, extra)
    }
    rows
}

setMethod("checkEquilibrium", "LogitDebt",
    function(object, level = c("basic", "full"), tolerance = 1e-6) {
        level <- match.arg(level)
        stage <- function(pre) {
            p <- if (pre) object@pricePre else object@pricePost
            mc <- if (pre) object@mcPre else object@mcPost
            residual <- p - mc - calcMargins(object, preMerger = pre, level = TRUE)
            .check_rows(if (pre) "pre" else "post", "relative price FOC",
                        as.character(object@productID), residual / p, tolerance)
        }
        .finish_checks(rbind(stage(TRUE), stage(FALSE)), level, tolerance)
    })

setMethod("checkEquilibrium", "DebtFit",
    function(object, level = c("basic", "full"), tolerance = 1e-6) {
        checkEquilibrium(object@model, match.arg(level), tolerance)
    })

setMethod("checkEquilibrium", "BankFit",
    function(object, level = c("basic", "full"), tolerance = 1e-6) {
        level <- match.arg(level)
        d <- object@diagnostics
        tab <- d$counterfactual$draws$diagnostics
        rows <- NULL
        if (NROW(tab))
            rows <- .check_rows(tab$Scenario, tab$Metric, paste("draw", tab$row),
                                tab$Value, tolerance)
        if (NROW(d$failures))
            rows <- rbind(rows, .check_rows("bank", "draw failure",
                          paste("draw", d$failures$row), NA_real_, tolerance,
                          d$failures$message))
        .finish_checks(rows, level, tolerance)
    })
