#' Bank merger solution at a representative posterior draw
#'
#' The result contains the original rates, common ownership with separate
#' treasuries, and common ownership with a pooled treasury.
#' @slot result The solved rate game for the representative draw.
#' @name BankMarket-class
#' @export
setClass("BankMarket", contains="Antitrust", slots=c(result="list"))

#' A fitted bank liquidity model
#'
#' Stores parameter draws and observed inputs for the merger experiments in \insertCite{bankLiquidity;textual}{financial}.
#' @references \insertAllCited{}
#' @name BankFit-class
#' @export
setClass("BankFit", contains="FinancialFit")
