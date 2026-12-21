#' @importFrom antitrust compare comparison_data
#' @export compare
NULL

#' @export
setMethod("comparison_data", "DebtFit", function(object, request) {
    model <- object@model
    state <- function(pre) {
        p <- if (pre) model@pricePre else model@pricePost
        antitrust::comparison_state(model@productID, p, market = model@marketID,
            weight = calcShares(model, preMerger = pre, revenue = FALSE))
    }
    list(pre = state(TRUE), post = state(FALSE))
})

#' @export
setMethod("comparison_data", "BankFit", function(object, request) {
    d <- object@diagnostics
    rates <- d$counterfactual$draws$rates
    if (is.null(rates)) stop("Simulate a bank merger with at least one successful draw")
    # Saved fits before 0.2.0.9002 had four fixed labels and no instrument field.
    if (!"Instrument" %in% names(rates)) {
        legacy <- c("Bank A Loans" = "Loans", "Bank B Loans" = "Loans",
                    "Bank A Deposits" = "Deposits", "Bank B Deposits" = "Deposits")
        rates$Instrument <- unname(legacy[as.character(rates$Product)])
    }
    if (any(!rates$Instrument %in% c("Loans", "Deposits")))
        stop("Unknown bank rate instrument. Simulate the bank merger again.", call. = FALSE)
    draws <- lapply(d$draw_info$row, function(i) {
        r <- rates[rates$row == i, , drop = FALSE]
        if (!nrow(r)) return(NULL)
        state <- function(p, q) antitrust::comparison_state(r$Product, p, q,
            market = r$Instrument,
            price_unit = "rate (%)")
        list(pre = state(r$Pre_Rate, r$Pre_Volume_B),
             post = state(r$Full_Rate, r$Full_Volume_B), result_class = "BankFit")
    })
    list(draws = draws)
})
