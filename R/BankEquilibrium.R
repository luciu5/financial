#' Inspect the representative bank merger solution
#' @param object A solved BankMarket.
#' @param preMerger Select observed rates or the post-merger solution.
#' @param dynamicLiquidity Use the pooled treasury for post-merger results.
#' @param ... Reserved.
#' @name BankMarket-methods
#' @aliases calcPrices,BankMarket-method
#' @export
setMethod("calcPrices","BankMarket",function(object,preMerger=TRUE,dynamicLiquidity=TRUE,...)
  .bank_stage(object,preMerger,dynamicLiquidity)$rates)

.bank_stage <- function(object,preMerger,dynamicLiquidity=TRUE) {
  if(preMerger) object@result$pre else if(dynamicLiquidity) object@result$full else object@result$comp
}

#' @rdname BankMarket-methods
#' @export
setMethod("calcShares","BankMarket",function(object,preMerger=TRUE,...) {
  stage <- .bank_stage(object,preMerger,...)
  m <- object@result$game$rows$m
  lapply(stage$demand,function(p) p$a*p$m1[m])
})
#' @rdname BankMarket-methods
#' @export
setMethod("calcMC","BankMarket",function(object,preMerger=TRUE,...) {
  stage <- .bank_stage(object,preMerger,...)
  game <- object@result$game
  rows <- game$rows
  active <- rows$i>0
  n <- length(game$instrument_bank)
  unit <- lapply(names(game$sides),function(p) {
    side <- game$sides[[p]]
    d <- stage$demand[[p]]
    m <- rows$m
    dq <- side$N*side$alpha*d$a*(d$m1[m]-d$a*((1-side$rho)*d$m1[m]+side$rho*d$m2[m]))
    group_sum((side$unit*dq)[active],rows$i[active],n)/group_sum(dq[active],rows$i[active],n)
  })
  L <- seq_len(n); D <- n+L
  wedge <- stage$cost_gradient/stage$diagQ
  list(mc_L=unit[[1]]+game$residual[L]+wedge[L],
       mc_D=unit[[2]]+game$residual[D]-wedge[D],
       lambda_L=wedge[L],lambda_D=wedge[D])
})
#' @rdname BankMarket-methods
#' @export
setMethod("calcMargins","BankMarket",function(object,preMerger=TRUE,...) {
  stage <- .bank_stage(object,preMerger,...)
  game <- object@result$game
  n <- length(game$instrument_bank)
  setNames(lapply(seq_along(game$sides),function(k) {
    ix <- seq_len(n)+(k-1)*n
    side <- game$sides[[k]]
    rows <- game$rows
    delta <- c(0,stage$rates[ix]-game$base_rates[ix]-game$residual[ix])
    (if(k==1) 1 else -1)*(side$rate-side$unit+delta[rows$i+1L])
  }),names(game$sides))
})
#' @rdname BankMarket-methods
#' @export
setMethod("calcSlopes","BankMarket",function(object,...) lapply(object@result$game$sides,"[[","alpha"))
