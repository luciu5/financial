# Run in separate R processes for each revision, with one BLAS thread.
# Supply a directory for output and an optional worker count.
args <- commandArgs(TRUE)
out <- args[[1L]]
workers <- if (length(args) >= 2L) as.integer(args[[2L]]) else 1L
if (!exists("bank_fit")) library(financial)
source("tests/testthat/helper-bank.R")
p <- .make_bank_test_params()
p[c("alpha_bar_L", "alpha_bar_D")] <- log(80)
draws <- matrix(rep(p, each = 8L), nrow = 8L, dimnames = list(NULL, names(p)))
draws[, "alpha_bar_L"] <- draws[, "alpha_bar_L"] + seq(-0.1, 0.1, length.out = 8)
make_data <- function(single) {
  x <- .make_bank_test_data()
  nbank <- if (single) 3L else 12L
  market <- if (single) rep(1L, 3) else rep(1:12, each = 3)
  idx <- if (single) 1:3 else (market - 1L + rep(0:2, 12)) %% nbank + 1L
  ids <- sprintf("b%02d", seq_len(nbank))
  n <- length(idx)
  x$bank_id <- x$group_id <- ids[idx]
  x$market_id <- market
  x$s_cond_L <- rep(c(.40, .35, .25), length.out = n)
  x$s_cond_D <- rep(c(.33, .30, .37), length.out = n)
  for (field in c("r_L","r_D","r_f","market_size_L","market_size_D","market_state_region_id","out_iv_L","out_iv_D"))
    x[[field]] <- rep(x[[field]][1], n)
  x$H_out_L <- x$H_out_D <- matrix(1, n, 1)
  x$W_L <- x$W_D <- matrix(0, n, 0)
  x$Z_psi <- matrix(0, nbank, 1)
  x$assets <- setNames(rep(100, nbank), ids)
  x$equity <- setNames(rep(10, nbank), ids)
  x$liquid_assets <- setNames(rep(5, nbank), ids)
  x$control.equ <- list(damping = .5, tol = 1e-8, max_iter = 250)
  x
}
audit <- identical(Sys.getenv("BANK_BENCH_AUDIT"), "1")
if (audit) {
  # Use the independent release-test demand and ownership derivatives. Both
  # revisions are judged on their returned rates, including the active bounds.
  gate <- parse("tests/testthat/test-bank-release-economic-gate.R")
  for (expr in gate) if (identical(expr[[1L]], as.name("<-"))) eval(expr)
  one_draw <- getFromNamespace(".bank_simulate_one_draw", "financial")
  check <- function(model, rates, dynamic) {
    n <- length(model@labels)
    L <- rates[seq_len(n)]
    D <- rates[n + seq_len(n)]
    model@pricePost <- rates
    shares <- .release_gate_softmax(model, L, D)
    eq <- .release_gate_quantities_and_derivatives(model, shares)
    mc <- calcMC(model, FALSE, dynamicLiquidity = dynamic)
    loan <- eq$Q_L + eq$F_L %*% (L - mc$mc_L - model@omega_L)
    deposit <- eq$F_D %*% (mc$mc_D + model@omega_D - D) - eq$Q_D
    score <- c(loan / eq$Q_L, deposit / eq$Q_D)
    caps <- rep(c(model@loanRateUpper, model@depositRateUpper), each = n)
    score[rates <= 1e-10] <- pmax(score[rates <= 1e-10], 0)
    score[rates >= caps - 1e-10] <- pmin(score[rates >= caps - 1e-10], 0)
    max(abs(score))
  }
}
for (single in c(TRUE,FALSE)) {
  x <- make_data(single)
  ids <- sort(unique(x$bank_id))
  storage_bench <- Sys.getenv("BANK_BENCH_STORAGE")
  if (nzchar(storage_bench)) {
    if (single) next
    many <- draws[rep(seq_len(nrow(draws)), 32), , drop = FALSE]
    fit <- bank_fit(many, x, storage = storage_bench)
    cat(storage_bench, "draws", nrow(many), "serialized_bytes", length(serialize(fit,NULL)), "\n")
    next
  }
  start <- proc.time()[["elapsed"]]
  fit <- bank_fit(draws,x)
  fit_time <- proc.time()[["elapsed"]] - start
  scenarios <- list(replace(ids, 2, ids[1]), replace(ids, 3, ids[2]))
  fixture <- if (single) "single" else "sparse"
  if (audit) {
    rows <- list()
    for (draw in seq_len(nrow(draws))) for (scenario in seq_along(scenarios)) {
      model <- fit@diagnostics$draws[[draw]]
      post <- scenarios[[scenario]]
      model@ownerPost <- post
      sol <- one_draw(model, post)
      for (stage in c("comp","full")) {
        if (is.null(sol$values)) {
          rates <- c(sol[[paste0("r_L_",stage)]], sol[[paste0("r_D_",stage)]])
          lambda <- sol[[paste0("lambda_",stage)]]
          sigma <- sol[[paste0("sigma_W_",stage)]]
        } else {
          v <- sol$values[[stage]]
          if (is.null(v)) next
          rates <- c(v$L, v$D)
          lambda <- v$lambda
          sigma <- v$sigma
        }
        rows[[length(rows)+1L]] <- data.frame(draw,scenario,stage,bank=model@labels,
          rate_L = head(unname(rates), length(ids)), rate_D = tail(unname(rates), length(ids)),
          lambda = unname(lambda), sigma = unname(sigma), residual = check(model,rates,stage=="full"))
      }
    }
    saveRDS(do.call(rbind,rows), file.path(out,paste0(fixture,"-audit.rds")))
    next
  }
  start <- proc.time()[["elapsed"]]
  results <- lapply(scenarios, function(owner) simulate(fit, ownerPost = owner, mc.cores = workers)@diagnostics$counterfactual)
  sec <- proc.time()[["elapsed"]] - start
  cat(fixture, "draws", nrow(draws), "scenarios", length(results), "fit_sec", fit_time, "simulation_sec", sec, "\n")
  saveRDS(results, file.path(out, paste0(fixture, ".rds")))
}
