\name{financial-models}
\alias{model_spec}
\alias{supportedModels}
\alias{financial_results}
\alias{calibrate_model}
\alias{specify_model}
\alias{checkEquilibrium}
\alias{checkEquilibrium,DebtFit-method}
\alias{checkEquilibrium,LogitDebt-method}
\alias{checkEquilibrium,BankFit-method}
\title{Choose a financial model and inspect a merger}
\description{Use the construction and equilibrium generics from antitrust with financial models.}
\usage{
supportedModels()
model_spec(family)
financial_results(object)
\S4method{checkEquilibrium}{DebtFit}(object, level = c("basic", "full"), tolerance = 1e-6)
\S4method{checkEquilibrium}{LogitDebt}(object, level = c("basic", "full"), tolerance = 1e-6)
\S4method{checkEquilibrium}{BankFit}(object, level = c("basic", "full"), tolerance = 1e-6)
}
\arguments{
\item{family}{Either \code{"debt"} or \code{"bank"}.}
\item{object}{A DebtFit or BankFit. Equilibrium checks also accept LogitDebt.}
\item{level}{Basic first-order checks. Full adds an unavailable row for curvature.}
\item{tolerance}{A positive finite absolute limit on each reported residual.}
}
\details{
Pass the debt specification and named \code{\link{debt_fit}} inputs to
\code{antitrust::calibrate_model()}. Omitting ownerPost uses the original owners.
Name ownership and payment vectors by unique product ID, or supply
\code{updates} keyed by product and market. Unnamed vectors use fitted order.
See \code{\link{DebtFit-lifecycle}} for the matching rules.
For a DebtFit, \code{financial_results(fit)$prices} contains product labels
without market IDs. When labels repeat across markets, identify each row with
\code{cbind(marketID = fit@model@marketID, financial_results(fit)$prices)}.
For banks pass the bank specification and named \code{\link{bank_fit}} inputs
to \code{antitrust::specify_model()}, then simulate a buyer and target pair.
}
\value{
The registry is a data frame of capabilities. A specification is a list
of class financial_model_spec. Construction returns a DebtFit or BankFit.
Results contain debt prices and uncertainty_delta, or bank status, failures
and, when available, draw tables, summaries, merger pair and counts.
Equilibrium checks return a data frame with stage, check, product, value,
tolerance, status and message. Debt residuals are price minus marginal cost
minus the implied markup, divided by price. Bank checks read the stored
maximum projected rate residual for each scenario and source row, without
re-solving. Failed draws produce fail rows. Unsimulated banks return unavailable.
}
\examples{
financial::supportedModels()
financial::model_spec("bank")
}
