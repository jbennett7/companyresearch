#' Compare current valuation multiples with their own history
#'
#' The current date is the latest date in `valuation`. Statistics cover the
#' `years` before it. A high `percentile` means expensive for pe, ps and
#' ev_ebitda, and cheap for yields. `current` is `NA` when a multiple has no
#' value at the current date (e.g. pe with negative earnings). Filter
#' `valuation` first for a custom window.
#'
#' @param valuation Output of [company_valuation()].
#' @param years Length of the lookback window in whole years, counted back from
#'     the latest date.
#' @return A tibble with one row per multiple:
#'   \describe{
#'     \item{multiple}{`dividend_yield`, `ev_ebitda`, `fcf_yield`, `pe` or `ps`}
#'     \item{date}{The current date}
#'     \item{current}{The current value of the multiple}
#'     \item{median}{The median value of the multiple}
#'     \item{p25}{The 25th quantile of the multiple}
#'     \item{p75}{The 75th quantile of the multiple}
#'     \item{min}{The min value of the multiple}
#'     \item{max}{The max value of the multiple}
#'     \item{lower_fence, upper_fence}{Q1 - 3 IQR and Q3 + 3 IQR over the
#'        window: values outside are extreme. `-Inf` and `Inf` when the IQR is
#'        zero. The tearsheet draws values outside at the edge of the chart.}
#'     \item{percentile}{Share of months in the window with a value at or below
#'        `current`}
#'     \item{n}{Number of months in the window}
#'   }
#' @examples
#' \dontrun{
#' h <- company_history("732717")
#' p <- get_prices("T")
#' cv <- company_valuation(h, p)
#' vs <- valuation_summary(cv)
#' }
#' @export
valuation_summary <- function(valuation, years = 10) {
    stopifnot(is.numeric(years), length(years) == 1, years >= 1, years == round(years))
    current_date <- max(valuation$date)
    cutoff       <- seq(current_date, by = paste0("-", years, " years"), length.out = 2)[2]
    dplyr::summarize(valuation |> dplyr::filter(date > cutoff),
                     current = dplyr::first(val[date == current_date]),
                     median = stats::median(val),
                     p25 = stats::quantile(val, probs = 0.25, names = FALSE),
                     p75 = stats::quantile(val, probs = 0.75, names = FALSE),
                     min = min(val),
                     max = max(val),
                     lower_fence = outlier_limits(val)[1],
                     upper_fence = outlier_limits(val)[2],
                     percentile = mean(val <= current),
                     n = dplyr::n(),
                     .by = multiple) |>
    dplyr::mutate(date = current_date, .after = multiple) |>
    dplyr::arrange(multiple)
}
