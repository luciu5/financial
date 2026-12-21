#' Counterfactual Analysis of Mergers, Default Risk, and Liquidity Pooling
#'
#' Compare merger counterfactuals using one of two models. In the debt model,
#' vary debt payments to study prices and default risk under limited liability.
#' In the bank model, compare separate and pooled treasuries under the same
#' ownership to isolate the effect of liquidity pooling on loan and deposit rates.
#'
#' Use financial::model_spec() with antitrust::calibrate_model() for debt
#' or antitrust::specify_model() for banks. Inspect a simulated fit with
#' financial_results() and checkEquilibrium().
#'
#' Choose a task guide with `vignette("debt-default-merger", package = "financial")`
#' or `vignette("bank-liquidity-merger", package = "financial")` in a source
#' bundle built with vignettes. The repository README links readable source guides
#' when an installation omits rendered vignettes.
#'
#' Debt inputs are product-row payment contributions summed by owner. Bank inputs
#' use supplied point estimates or draws; no Stan toolchain is needed for numeric
#' vector/matrix/data.frame inputs. Both families support single-step `simulate()`;
#' `simulate_steps()` and `respecify()` are unsupported.
#'
#' @seealso [debt_fit()], [bank_fit()], [logit.debt()]
#' @keywords internal
"_PACKAGE"

## Quiet R CMD check NOTEs for dplyr non-standard-evaluation column names used
## in summary(LogitDebt) (migrated verbatim from MergerDebt's market-level table).
utils::globalVariables(c(
  "ownerPre", "ownerPost", "marketID", "outputPre", "outputPost",
  "profitsPre", "profitsPost", "leverage", "debtPre", "paasche",
  "paascheNum", "paascheDen", "Pre-Merger HHI", "Post-Merger HHI",
  "Pre-Merger Debt HHI", "HHI Change", "HHI Debt Change"
))

## usethis namespace: start
## usethis namespace: end
NULL
