\name{compare}
\alias{compare}
\alias{comparison_data,DebtFit-method}
\alias{comparison_data,BankFit-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the initial state of one path.}
\details{DebtFit reports prices by market with share weights. BankFit reports the two merging banks, with separate loan and deposit rates in percent and volumes in billions. Means use successful paired draws. Rate differences are percentage points.
Use \code{market = FALSE} for individual products. For within-object changes
supply \code{reference = "initial"} or \code{reference = "previous"}.
See \code{\link[antitrust]{compare}} for arguments and the result schema.}
