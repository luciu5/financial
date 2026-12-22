#' Eldorado and Caesars in Atlantic City
#'
#' Eldorado acquired Caesars in 2020, bringing Tropicana, Harrah's and
#' Caesars under common ownership in Atlantic City. Casinos earn a share of
#' wagers on slot machines and table games. After the merger, earnings from
#' both activities at all three properties could help the combined firm meet
#' its debt payments.
#'
#' Each property appears once. Count its debt payments only once when
#' combining games. The nine properties cover two markets with about 25
#' billion dollars wagered on slots and 5 billion on tables. Shares are
#' rounded and may not sum to one. Slot margins of one are assumptions
#' for the merging parties. Six other slot margins and the Ballys table
#' margin are unavailable. A fresh fit using \code{debt_fit} needs complete
#' margins and an outside-share distribution.
#'
#' The example calculates Paasche price changes from Tables 4 and 5 using
#' postmerger quantities as weights. The no-debt results agree with the
#' paper to one decimal place. For fixed and observed debt, the displayed
#' tables yield about 3.96 and 5.16 percent for slots and 1.08 and 1.12
#' percent for tables. Section 4.1 reports 3.0 and 3.5 percent for slots
#' and 1.4 and 1.8 percent for tables. The tables alone do not explain
#' the difference. All price predictions are simulated.
#'
#' The FTC issued its final divestiture order on August 25, 2020. It covered
#' three markets outside Atlantic City, the market studied here.
#' \href{https://www.ftc.gov/legal-library/browse/cases-proceedings/191-0158-eldorado-resorts-caesars-entertainment-matter}{FTC case},
#' \href{https://www.ftc.gov/system/files/documents/cases/1910158c4721eldoradofinalorder.pdf}{FTC order}.
#'
#' @format A nine-row data frame. \code{property} identifies the casino.
#' \code{ownerPre} and \code{ownerPost} identify the pre- and postmerger owners.
#' \code{debtPre} and \code{debtPost} are payments in millions of dollars.
#' Fields beginning with \code{slot} or \code{table} give the wager share
#' (\code{Share}), casino win per dollar wagered (\code{Price}) and proportional
#' margin (\code{Margin}). The \code{effects} attribute gives fractional price
#' and output changes by property and market under no debt (Base),
#' unchanged payments (Fixed) and updated payments (Observed).
#' @source Taragin, Wallace and Watkins (2025), Financial Structure and Mergers,
#' Finance and Economics Discussion Series 2025-080, Section 4,
#' Tables 4 and 5 and Appendix E.5.
#' \url{https://www.federalreserve.gov/econres/feds/files/2025080pap.pdf}
#' @seealso \code{\link{debt_fit}}
#' @examples
#' # Taragin, Wallace and Watkins, Table 5. Reweight by postmerger wagers.
#' d <- casinos
#' effects <- attr(d, "effects")
#' paasche <- function(game, p, s) {
#'   z <- subset(effects, market == game)
#'   vapply(c("Base", "Fixed", "Observed"), function(k) {
#'     q <- s * (1 + z[[paste0("output", k)]])
#'     100 * weighted.mean(z[[paste0("price", k)]], p * q)
#'   }, numeric(1))
#' }
#' with(d, rbind(slots = paasche("slots", slotPrice, slotShare),
#'               tables = paasche("tables", tablePrice, tableShare)))
#' # Sum payments once per property across both games.
#' aggregate(cbind(debtPre, debtPost) ~ ownerPost, d, sum)
"casinos"
