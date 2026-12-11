#' Monthly values of one valuation multiple
#'
#' A TTM flow more than a year past its period end isn't used, so a multiple
#' stops when the company stops reporting its flow quarterly.
#'
#' @noRd
#' @param market_value output of `market_values()`
#' @param history history with derived metrics and TTM rows
#' @param name name of the multiple, e.g. `"pe"`
#' @param flow metric whose TTM value is used, e.g. `"net_income"`
#' @param base `"market_cap"` or `"enterprise_value"`
#' @param op called as `op(base, flow)`
#' @param positive if `TRUE`, drop months whose TTM flow is not positive
#' @return Rows `date`, `multiple`, `val`, `end`
multiple_rows <- function(market_value, history, name, flow, base, op, positive) {
    ttm <- latest_known(history, flow, period = "TTM")
    dplyr::inner_join(market_value, ttm, dplyr::join_by(closest(date >= known))) |>
         dplyr::filter(!is_stale(date, end), !positive | val > 0) |>
         dplyr::transmute(date, multiple = name, val = op(.data[[base]], val), end) |>
         dplyr::filter(is.finite(val))
}

#' Valuation multiples over time for one company
#'
#' Computes price-to-earnings, price-to-sales, EV/EBITDA, free-cash-flow yield,
#' and dividend yield at each month-end, from TTM flows and the share count and
#' net debt public by that date (no look-ahead). `"pe"`, `"ps"` and
#' `"ev_ebitda"` are dropped when the TTM flow is not positive. Yields are
#' fractions (0.05 = 5 percent). `ev_ebitda` has no rows until net debt is
#' known. Yahoo records some spin-offs as splits, so market cap can be
#' overstated from a spin-off until the next filing (for AT&T, April 2022).
#'
#' @param history A `history` from [company_history()].
#' @param prices Output of [get_prices()].
#' @param map The metric map used to build history; defaults to [metric_map()].
#' @return A tibble with one row per multiple and month-end:
#'   \describe{
#'     \item{date}{Month-end trading date of the price used.}
#'     \item{multiple}{`"dividend_yield"`, `"ev_ebitda"`, `"fcf_yield"`, `"pe"` or `"ps"`.}
#'     \item{val}{The multiple, or for yields a fraction.}
#'     \item{end}{End of the TTM period the flow covers.}
#'   }
#'
#' @examples
#' \dontrun{
#' h <- company_history("732717")
#' p <- get_prices("T")
#' cv <- company_valuation(h, p)
#' dplyr::filter(cv, multiple == "pe")
#' }
#' @export
company_valuation <- function(history, prices, map = metric_map()) {
    h <- add_ttm(add_derived_metrics(history), map)
    mv <- market_values(h, prices)
    dplyr::bind_rows(
        multiple_rows(mv, h, "pe", "net_income", "market_cap", `/`, TRUE),
        multiple_rows(mv, h, "ps", "revenue", "market_cap", `/`, TRUE),
        multiple_rows(mv, h, "fcf_yield", "fcf", "market_cap", function(b, f) f / b, FALSE),
        multiple_rows(mv, h, "dividend_yield", "dividends_paid", "market_cap", function(b, f) f / b, FALSE),
        multiple_rows(mv, h, "ev_ebitda", "ebitda", "enterprise_value", `/`, TRUE)
    ) |>
    dplyr::arrange(multiple, date)
}
