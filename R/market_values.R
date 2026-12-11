#' Whether a value is too old to use for valuation
#'
#' A value is stale more than 366 days after its period end. Normal filing lag
#' is at most about five months, so only a metric the company stopped reporting
#' is affected.
#'
#' @noRd
#' @param date the valuation date
#' @param end the end of the period the value covers
#' @return `TRUE` when `date` is more than 366 days after `end`
is_stale <- function(date, end) as.numeric(date - end) > 366

#' Reduce one metric to the rows an as-of join can use.
#'
#' @noRd
#' @param history a history in the standard layout
#' @param name a single metric name
#' @param period the period type to keep: "instant" (default) or "TTM"
#' @return A tibble with `end`, `val` and `known` (the first filing date), one
#'     row per filing date.
latest_known <- function(history, name, period = "instant") {
    dplyr::filter(history, metric == name, period == !!period) |>
        dplyr::group_by(first_filed) |>
        dplyr::slice_max(end, n = 1) |>
        dplyr::ungroup() |>
        dplyr::transmute(end = end, val = val, known = first_filed)
}

#' A monthly series of market cap and enterprise value.
#'
#' Uses only the share count and net debt filed by each month-end.
#'
#' It is a known limitation that Yahoo records some spin-offs as splits. From a
#' spin-off until the next filing's share count, `shares` is inflated by the
#' spin-off ratio, so market cap is overstated. For AT&T this is about 32% in
#' April 2022. It corrects itself at the next filing.
#'
#' Share counts of zero or less are ignored (see `invalid_value_notes()`).
#'
#' Share counts and net debt more than a year past their period end aren't
#' used.
#'
#' @noRd
#' @param history the history plus `add_derived_metrics()`
#' @param prices the output of [get_prices()]
#' @return A tibble with the following variables: `date`, `close`, `shares`,
#'     `market_cap`, `net_debt`, `enterprise_value`, `shares_end`, `net_debt_end`
market_values <- function(history, prices) {
    shares_tbl <- latest_known(dplyr::filter(history, !is_invalid_shares(metric, val)),
                               "shares_outstanding") |>
        dplyr::left_join(dplyr::select(prices, price_date = date, split_factor),
            dplyr::join_by(closest(end >= price_date))) |>
        dplyr::transmute(shares_end = end, shares = val / split_factor,
                         shares_known = known)

    debt_tbl <- latest_known(history, "net_debt") |>
        dplyr::transmute(net_debt_end = end, net_debt = val, net_debt_known = known)

    dplyr::group_by(prices, month = format(date, "%Y-%m")) |>
    dplyr::slice_max(date, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(-month) |>
    dplyr::left_join(shares_tbl, dplyr::join_by(closest(date >= shares_known))) |>
    dplyr::left_join(debt_tbl, dplyr::join_by(closest(date >= net_debt_known))) |>
    dplyr::mutate(
        shares   = dplyr::if_else(is_stale(date, shares_end), NA_real_, shares),
        net_debt = dplyr::if_else(is_stale(date, net_debt_end), NA_real_, net_debt)) |>
    dplyr::filter(!is.na(shares)) |>
    dplyr::mutate(market_cap = close * shares, enterprise_value = market_cap + net_debt) |>
    dplyr::select(date, close, shares, market_cap, net_debt, enterprise_value, shares_end,
                  net_debt_end)
}

#' Share counts that can't be right
#'
#' @noRd
#' @param metric,val columns of a history
#' @return `TRUE` for `shares_outstanding` values of zero or less
is_invalid_shares <- function(metric, val) metric == "shares_outstanding" & val <= 0

#' Notes for values that were ignored as impossible
#'
#' @noRd
#' @param history a history in the standard layout
#' @return A tibble with `metric`, `issue` (`"invalid"`) and `note`, one row per
#'     ignored value; no rows if there are none.
invalid_value_notes <- function(history) {
    dplyr::filter(history, is_invalid_shares(metric, val)) |>
        dplyr::arrange(end) |>
        dplyr::transmute(metric, issue = "invalid",
                         note = paste0("Ignored a reported value of ",
                                       format(val, big.mark = ",", scientific = FALSE),
                                       " for ", format(end, "%Y-%m-%d"),
                                       " (filed ", format(filed, "%Y-%m-%d"), ")."))
}
