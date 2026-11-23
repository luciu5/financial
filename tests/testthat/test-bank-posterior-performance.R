bank_fixture <- function() {
  x <- .make_bank_test_data()
  x$assets <- c(A = 100, B = 80, C = 120)
  x
}

test_that("nonconvergence cannot be counted as a point equilibrium", {
  x <- bank_fixture()
  x$control.equ <- list(tol = 1e-10, damping = .5, max_iter = 1L)
  f <- bank_fit(.make_bank_test_params(), x)
  expect_error(simulate(f, c("A","A","C")), "failed at.*bounded Nash")
  obj <- f@model
  obj@loanRateUpper <- -.01
  expect_error(calcPrices(obj, FALSE), "caps must be positive")
  expect_error(.bank_solve_markup_block(matrix(1,2,2), c(1,2), 1, c("a","a")), "Singular")
})

test_that("competition-only certification is independent of quantity units", {
  p <- .make_bank_test_params()
  p[c("alpha_bar_L","alpha_bar_D")] <- log(80)
  x <- bank_fixture()
  x$reoptimizing <- c(TRUE,TRUE,FALSE)
  fit <- bank_fit(p, x)
  model <- fit@model
  model@ownerPost <- c("A","A","C")
  regular <- calcPrices(model, FALSE, dynamicLiquidity = FALSE)
  model@marketSize_L <- model@marketSize_L * 1e-10
  model@marketSize_D <- model@marketSize_D * 1e-10
  tiny <- calcPrices(model, FALSE, dynamicLiquidity = FALSE)
  expect_equal(tiny, regular, tolerance = 1e-10)
  expect_gt(abs(regular[1] - model@pricePre[1]), .001)
  expect_equal(unname(regular[c(3,6)]), unname(model@pricePre[c(3,6)]))
  model@reoptimizing[] <- FALSE
  expect_equal(unname(calcPrices(model, FALSE)), unname(model@pricePre))
})

test_that("certified active rate limits are identified by bank and side", {
  f <- bank_fit(.make_bank_test_params(), bank_fixture())
  s <- simulate(f, c("A","A","C"))
  diag <- s@diagnostics$counterfactual$solver[[1]]$full
  expect_true(all(c("A:D","B:D") %in% diag$lower))
  expect_lte(diag$residual, f@model@control.equ$tol)
  expect_equal(unname(s@model@pricePost[4:5]), c(0,0))
  f@diagnostics$draws[[1]]@loanRateUpper <- .055
  diag <- simulate(f, c("A","A","C"))@diagnostics$counterfactual$solver[[1]]$competition
  expect_true(length(diag$upper) > 0L)
})

test_that("draw failures, summaries and representatives survive storage and worker choices", {
  p <- .make_bank_test_params()
  m <- rbind(p,p,p)
  m[2,"alpha_bar_L"] <- NA_real_
  m[1,"gamma_psi"] <- .2
  ids <- c(3L,2L,1L)
  cached <- suppressWarnings(bank_fit(m, bank_fixture(), ids))
  compact <- bank_fit(m, bank_fixture(), ids, "compact")
  expect_identical(compact@diagnostics$calibration_status, c("calibrated","pending","pending"))
  a <- suppressWarnings(simulate(cached, c("A","A","C")))
  b <- suppressWarnings(simulate(compact, c("A","A","C"), mc.cores = 2L))
  expect_equal(a@diagnostics$counterfactual, b@diagnostics$counterfactual)
  expect_identical(b@diagnostics$calibration_status, c("calibrated","failed","calibrated"))
  cf <- a@diagnostics$counterfactual
  expect_equal(unname(cf$counts[c("requested","calibrated","paired")]), c(3,2,2))
  expect_identical(cf$failures$row, 2L)
  expect_true(cf$conditional_on_success)
  expect_identical(a@diagnostics$representative_draw, 3L)
  expect_identical(names(a@model@pricePost), rep(c("A","B","C"), 2))
  expect_identical(cf$scenario_diff$rate_L_pooling_offset$A$n_draws, 2L)
  m[, "alpha_bar_L"] <- NA_real_
  fail <- suppressWarnings(simulate(suppressWarnings(bank_fit(m, bank_fixture())), c("A","A","C")))
  expect_null(fail@model)
  expect_identical(fail@diagnostics$status, "failed")
  expect_equal(fail@diagnostics$counterfactual$rates$full_L$A, list(value = NA_real_, n_draws = 0L))
})

test_that("a failed full scenario preserves its competition result and uses paired differences", {
  p <- .make_bank_test_params()
  m <- rbind(p,p)
  m[2,"alpha_bar_L"] <- log(7)
  f <- bank_fit(m, bank_fixture())
  real_solver <- .bank_equilibrium
  local_mocked_bindings(.bank_equilibrium = function(object, dynamicLiquidity, ...) {
    if (dynamicLiquidity && abs(object@alpha_L[1]+3) < 1e-8) stop("liquidity stress test")
    real_solver(object, dynamicLiquidity, ...)
  })
  out <- suppressWarnings(simulate(f, c("A","A","C")))
  cf <- out@diagnostics$counterfactual
  expect_equal(unname(cf$counts[c("competition","full","paired")]), c(2,1,1))
  expect_identical(cf$failures$stage, "full")
  expect_equal(cf$rates$comp_L$A$n_draws, 2)
  expect_equal(cf$scenario_diff$rate_L_pooling_offset$A$n_draws, 1)
  expect_identical(out@diagnostics$representative_draw, 2L)
  expect_equal(out@model@alpha_L, f@diagnostics$draws[[2]]@alpha_L)
})

test_that("selective draw extraction retains chain identity and legacy fits replay", {
  skip_if_not_installed("posterior")
  p <- .make_bank_test_params()
  a <- array(rep(c(p, unused = 123), each = 4), c(2L,2L,length(p)+1L),
    dimnames = list(NULL, NULL, c(names(p),"unused")))
  input <- posterior::as_draws_array(a)
  ids <- c(4L, 1L, 2L)
  fit <- bank_fit(input, bank_fixture(), ids)
  expect_false("unused" %in% fit@parameters$draw_names)
  expect_equal(fit@diagnostics$draw_info$.chain, c(2,1,1))
  expect_equal(fit@diagnostics$draw_info$.iteration, c(2,1,2))
  expect_equal(fit@diagnostics$draw_info$.draw, ids)
  legacy <- fit
  legacy@diagnostics$draw_info <- legacy@diagnostics$calibration_failures <- NULL
  for (i in seq_along(ids)) attr(legacy@diagnostics$draws[[i]], "bank_base_penalty") <- NULL
  policy <- c("A","A","C")
  expect_equal(simulate(fit, policy)@diagnostics$counterfactual$uncertainty_delta,
               simulate(legacy, policy)@diagnostics$counterfactual$uncertainty_delta)
})

test_that("CmdStan ingestion requests only the variables used by the bank data", {
  skip_if_not_installed("posterior")
  p <- .make_bank_test_params()
  got <- NULL
  source_fit <- structure(list(draws = function(variables) {
    got <<- variables
    posterior::as_draws_matrix(rbind(p, p))
  }), class = "CmdStanMCMC")
  fit <- bank_fit(source_fit, bank_fixture(), draw_ids = 2L)
  expect_true(all(c("alpha_state_raw_L", "log_phi_bar_D", "gamma_psi") %in% got))
  expect_false(any(c("eta_L","eta_D","lp__") %in% got))
  expect_identical(fit@diagnostics$draw_info$row, 2L)
})

test_that("a full merger can recover at the observed start after a failed warm start", {
  f <- bank_fit(.make_bank_test_params(), bank_fixture())
  real <- .bank_equilibrium
  local_mocked_bindings(.bank_equilibrium = function(object, dynamicLiquidity,
    start = object@pricePre, ...) {
    if (dynamicLiquidity && !identical(start, object@pricePre)) stop("failed warm start")
    real(object, dynamicLiquidity, start, ...)
  })
  result <- simulate(f, c("A","A","C"))
  expect_identical(result@diagnostics$counterfactual$solver[[1]]$full$start, "observed_damped_retry")
  expect_equal(result@diagnostics$counterfactual$counts[["paired"]], 1)
})
