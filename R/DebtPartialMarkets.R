# Joint partial-margin calibration for two markets. Each owner has two
# dollar markups and a single solvency event. Normalize markup by the
# lowest price the owner charges in that market to keep the bounds [0,1].
.debt_partial_two_market <- function(object, inverse_slope = NULL) {
    prices <- matrix(object@prices, 2L)
    markets <- matrix(object@marketID, 2L)
    owners <- matrix(object@ownerPre, 2L)
    products <- matrix(object@productID, 2L)
    if (any(markets != markets[, 1L]) || markets[1, 1] == markets[2, 1] ||
        any(owners[1, ] != owners[2, ]) || any(products[1, ] != products[2, ]) ||
        anyDuplicated(data.frame(owner = owners[1, ], product = products[1, ])) ||
        any(matrix(object@ownerPost, 2L)[1, ] != matrix(object@ownerPost, 2L)[2, ])) {
        .debt_stop("equilibrium_failure", "partial margins require each product under the same owner in both markets")
    }
    shares <- matrix(object@shares, 2L)
    if (any(!is.finite(c(prices, shares, object@mktSize))) ||
        any(prices <= 0 | shares <= 0) || any(object@mktSize <= 0)) {
        .debt_stop("equilibrium_failure", "partial margins require positive prices, shares and market sizes")
    }
    shares <- shares / rowSums(shares)
    owner <- factor(owners[1, ])
    cap <- rbind(tapply(prices[1, ], owner, min), tapply(prices[2, ], owner, min))
    firm_share <- t(rowsum(t(shares), owner))
    firms <- seq_len(ncol(cap))
    debt <- as.numeric(tapply(object@debtPre, object@ownerPre, sum, na.rm = TRUE))
    max_profit <- cap * firm_share * object@mktSize
    if (any(!is.finite(debt) | debt < 0 | debt >= colSums(max_profit))) {
        .debt_stop("equilibrium_failure", "no solvent markup is compatible with the two-market cost bounds")
    }
    unit <- apply(cap, 1, min)
    markup_index <- as.vector(matrix(seq_along(cap), 2L)[, as.integer(owner), drop = FALSE])
    observed <- !is.na(object@margins)
    if (sum(observed) < 2L) {
        .debt_stop("equilibrium_failure", "two market slopes require at least two observed margins")
    }
    index <- markup_index[observed]
    weight <- cap[index] / prices[observed]
    obs <- object@margins[observed]

    # Map each pair of markups to the two inverse slopes implied by its FOCs.
    # Below solvent support use the limit of the pricing share to guide the
    # search. The separate solvency constraint and final check exclude it.
    implied <- function(f, fractions) {
        profit <- max_profit[, f] * fractions
        inside <- c(1, 1)
        if (sum(profit) > debt[f]) {
            moments <- .debt_survival_moments(profit, debt[f], object@shareOutParm,
                object@focal, object@control.cub)
            inside <- 1 - moments$h / moments$g
        }
        fractions * cap[, f] * (1 - firm_share[, f] * inside) / unit
    }
    n <- length(cap)
    fixed <- !is.null(inverse_slope)
    k_index <- n + 1:2
    scaled_k <- function(x) if (fixed) inverse_slope / unit else x[k_index]
    loss <- function(x) {
        residual <- x[index] * weight - obs
        gradient <- numeric(length(x))
        for (i in seq_along(index)) {
            gradient[index[i]] <- gradient[index[i]] + 2 * residual[i] * weight[i]
        }
        list(objective = sum(residual^2), gradient = gradient)
    }
    equations <- function(x) {
        jac <- matrix(0, n, length(x))
        residual <- numeric(n)
        for (f in firms) {
            j <- 2L * f + c(-1L, 0L)
            z <- x[j]
            residual[j] <- implied(f, z) - scaled_k(x)
            for (a in 1:2) {
                lo <- hi <- z
                lo[a] <- max(0, z[a] - 1e-5)
                hi[a] <- min(1, z[a] + 1e-5)
                jac[j, j[a]] <- (implied(f, hi) - implied(f, lo)) / (hi[a] - lo[a])
            }
            if (!fixed) jac[j, k_index] <- -diag(2L)
        }
        list(constraints = residual, jacobian = jac)
    }
    # Scaling by the maximum conditional profit gives a dimensionless
    # solvency constraint even when the market sizes differ considerably.
    exposure <- sweep(max_profit, 2, colSums(max_profit), "/")
    solvency <- function(x) {
        jac <- matrix(0, length(firms), length(x))
        jac[cbind(rep(firms, each = 2), seq_len(n))] <- -as.numeric(exposure)
        list(constraints = debt / colSums(max_profit) + drop(jac %*% x), jacobian = jac)
    }
    start <- rep(.8 + .2 * debt / colSums(max_profit), each = 2L)
    lower <- numeric(n)
    upper <- rep(1, n)
    if (!fixed) {
        start <- c(start, implied(1L, start[1:2]))
        lower <- c(lower, 1e-3 / unit)
        upper <- c(upper, pmin(1, 1e10 / unit))
        if (any(lower >= upper)) .debt_stop("equilibrium_failure", "no admissible two-market demand slope")
        start <- pmin(upper, pmax(lower, start))
    }
    fit <- nloptr::nloptr(start, eval_f = loss, lb = lower, ub = upper,
        eval_g_eq = equations, eval_g_ineq = solvency,
        opts = list(algorithm = "NLOPT_LD_SLSQP", xtol_rel = 1e-10,
            maxeval = 500L, tol_constraints_eq = rep(1e-9, n)))
    x <- fit$solution
    eq <- equations(x)
    if (!(fit$status %in% 1:4) || any(!is.finite(x)) || any(x < lower | x > upper) ||
        max(abs(eq$constraints)) > 1e-7 || any(solvency(x)$constraints >= 0)) {
        .debt_stop("equilibrium_failure", paste("two-market partial calibration failed feasibility or convergence:", fit$message))
    }
    if (!fixed) {
        # Local identification requires the pricing equations and the observed
        # margin moments together to identify all markups and both slopes.
        observation <- diag(n)[index, , drop = FALSE] * as.numeric(weight)
        jac <- rbind(eq$jacobian, cbind(observation, 0, 0))
        if (qr(jac, tol = 1e-7)$rank != length(x)) {
            .debt_stop("equilibrium_failure", "observed margins do not locally identify both market slopes")
        }
    }
    alpha <- -1 / (scaled_k(x) * unit)
    idx <- object@normIndex
    meanval <- log(shares / shares[, idx]) - alpha * (prices - prices[, idx])
    object@slopes <- list(alpha = as.numeric(alpha),
        meanval = stats::setNames(as.numeric(meanval), object@labels))
    object@pricePre <- object@prices
    object@mcPre <- as.numeric(prices - (x[markup_index] * cap[markup_index]))
    residual <- (object@prices - object@mcPre - calcMargins(object, TRUE, level = TRUE)) / object@prices
    if (any(!is.finite(residual)) || max(abs(residual)) > 1e-6) {
        .debt_stop("equilibrium_failure", "two-market partial calibration failed its product pricing conditions")
    }
    object
}
