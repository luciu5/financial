#' Eldorado and Caesars in Atlantic City
#'
#' Eldorado's 2020 acquisition of Caesars brought Tropicana, Harrah's and
#' Caesars under common ownership in Atlantic City. Casinos keep a share of
#' wagers on slot machines and table games. After the merger, the combined
#' firm could use earnings from both activities at all three properties to
#' meet its debt payments.
#'
#' The nine casinos handled about 25 billion dollars in slot wagers and 5
#' billion dollars in table game wagers. Each row represents one casino.
#' Count its debt payments only once when combining the two markets.
#'
#' Rounded shares may not sum to one. Following Appendix E.5, the three
#' merging properties have assumed slot margins of one, reflecting
#' approximately zero slot marginal costs. Six other slot margins and the
#' table game margin for Bally's are unavailable. The Atlantic City example in
#' \code{vignette("debt-default-merger", package = "financial")} fits these
#' inputs directly with independent uniform outside shares and compares the
#' resulting merger forecasts with Table 5.
#'
#' Reweighting the property-level price changes in Table 5 using prices from
#' Table 4 and postmerger wagers gives a Paasche index. With no debt, fixed
#' payments and observed payments, the reconstructed increases are 3.66, 3.96
#' and 5.16 percent for slots and 0.36, 1.08 and 1.12 percent for table games.
#' Updating debt
#' payments therefore adds 1.20 percentage points to the slot-price increase
#' and 0.04 points to the table-game increase. The no-debt results agree with
#' the paper to one decimal place. For fixed and observed debt, Section 4.1 reports 3.0
#' and 3.5 percent for slots and 1.4 and 1.8 percent for table games. The
#' published tables do not explain the discrepancy.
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
#' unchanged payments (Fixed) and updated payments (Observed). The
#' \code{marketSize} attribute gives total slot and table game wagers from
#' Table 4 in millions of US dollars, named by market.
#' @source \insertCite{debt2025;textual}{financial}, Section 4, Tables 4 and 5 and Appendix E.5,
#' supplied the data and benchmarks. The published article is \insertCite{debt2026;textual}{financial}.
#' @references \insertAllCited{}
#' @seealso \code{\link{debt_fit}}
#' @examples
#' # Taragin et al. (2025), Table 5. Reweight by postmerger wagers.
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
