test_that("selected draws preserve identity and agree across cache and worker modes", {
  d <- .make_bank_test_data(); p <- .make_bank_test_params()
  v <- as.data.frame(rbind(p,p,p),check.names=FALSE)
  v$alpha_bar_L <- v$alpha_bar_L+c(0,.01,-.02)
  v$.draw <- 11:13
  results <- lapply(c("compact","cached"),function(storage) {
    fit <- bank_fit(v,d,draw_ids=c(3,1),storage=storage)
    simulate(fit,pair=c("A","B"),mc.cores=if(storage=="cached") 2L else 1L)
  })
  expect_equal(results[[1]]@diagnostics$counterfactual,results[[2]]@diagnostics$counterfactual)
  expect_equal(unique(results[[1]]@diagnostics$counterfactual$draws$rates$.draw),c(13,11))
  expect_equal(results[[1]]@diagnostics$representative_draw,3)
  v$gamma_kappa[1] <- NA_real_
  fit <- bank_fit(v,d)
  expect_warning(z <- simulate(fit,pair=c("A","B")),"failed")
  expect_equal(financial_results(z)$status,"partial")
  checks <- antitrust::checkEquilibrium(z)
  expect_equal(checks$product[checks$status == "fail"], "draw 1")
  expect_equal(sum(checks$status == "pass"), 4)
  expect_equal(z@diagnostics$failures$.draw,11)
  expect_equal(z@diagnostics$representative_draw,2)
})
