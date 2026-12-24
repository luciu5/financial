\name{compare}
\alias{compare}
\alias{comparison_data,DebtFit-method}
\alias{comparison_data,BankFit-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the baseline of one simulated merger.}
\usage{
compare(..., outcomes = c("price", "quantity", "profit", "consumer_welfare",
  "government_revenue"), market = TRUE, reference = c("auto", "initial",
  "previous", "final"), tier = NULL, scenario = NULL,
  index = c("paasche", "laspeyres"), from = NULL, to = NULL)
}
\arguments{
\item{...}{A solved result or named results.}
\item{outcomes}{Outcomes to report. Use \code{"price"} for prices or bank rates.}
\item{market}{Aggregate by market or use \code{FALSE} for individual products.}
\item{reference}{Compare final levels, changes from the initial state or changes
from the preceding state. Auto selects initial for one input and final for several.}
\item{tier}{Optional tier identifier.}
\item{scenario}{A label or a named vector indexed by input names.}
\item{index}{Use target (Paasche) or reference (Laspeyres) weights.}
\item{from,to}{Optional step numbers or unique labels. Zero denotes the initial state.}
}
\details{
DebtFit reports prices by market weighted by default-adjusted quantity shares
(\code{insideOnly = FALSE}). BankFit compares \code{Pre_Rate} with the pooled
\code{Full_Rate}. To isolate common ownership with separate treasuries,
inspect \code{Comp_Rate} in \code{financial_results(fit)$draws$rates}.
Loan and deposit rates are percentages, rate changes are percentage points
and volumes are billions. Means use successful paired draws.
}
\value{A comparison table as described in \code{\link[antitrust]{compare}}.}
\examples{
fit <- debt_fit(
  prices = c(10, 10, 10), shares = c(.3, .3, .4), margins = rep(.5, 3),
  ownerPre = c("1", "2", "3"), ownerPost = c("1", "1", "3"),
  debtPre = rep(.5, 3), mktSize = 1, density = "beta"
)
compare(fit, outcomes = "price", market = FALSE, reference = "initial")
}
