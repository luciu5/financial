#' financial: Financial-Structure Extensions for Merger Simulation
#'
#' Two disjoint financial-structure merger model families built on top of
#' the `antitrust` structural-fit contract:
#'
#' - A **debt / limited-liability** module (migrated from `MergerDebt`):
#'   firm-level debt reshapes conditional demand shares through an
#'   outside-share default threshold.
#' - A **bank liquidity / stability** module (migrated from the `stability`
#'   analysis project): banks choose loan and deposit rates under common
#' ownership with separate or pooled treasuries.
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
