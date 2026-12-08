#' Compare current ratios with their own history
#'
#' Summarizes the output of [company_ratios()] for each ratio: its latest
#' value, its value about a year earlier, and its median over a lookback
#' window. Only trailing-twelve-month (TTM) ratios and instant ratios
#' (`debt_to_equity`) are used; quarterly and fiscal-year rows are ignored.
#'
#' @param ratios Output from [company_ratios()].
#' @param years Length of the lookback window in whole years, counted back from
#'     the latest date `end` across all ratios. Only `median` and `n` use the
#'     window.
#' @return A tibble with one row per ratio, sorted by `ratio` (no rows if
#'   `ratios` has no TTM or instant rows):
#'   \describe{
#'     \item{ratio}{The ratio name, as in [company_ratios()].}
#'     \item{end}{The ratio's own latest period end. It is earlier than the
#'       other ratios' when a ratio's inputs stop being filed.}
#'     \item{current}{The ratio at `end`.}
#'     \item{year_ago}{The ratio at the latest period end at least 350 days
#'       before `end` (so 52/53-week fiscal years match), or `NA` if there is
#'       none.}
#'     \item{median}{The median of the ratio within the window.}
#'     \item{lower_fence, upper_fence}{Q1 - 3 IQR and Q3 + 3 IQR over the
#'        window: values outside are extreme. `-Inf` and `Inf` when the IQR is
#'        zero. The tearsheet draws values outside at the edge of the chart.}
#'     \item{n}{The number of periods in the window.}
#'   }
#' @examples
#' \dontrun{
#' h <- company_history("732717")
#' cr <- company_ratios(h)
#' rs <- ratio_summary(cr)
#' }
#' @export
ratio_summary <- function(ratios, years = 10) {
    stopifnot(is.numeric(years), length(years) == 1, years >= 1, years == round(years))
    x <- dplyr::filter(ratios, period %in% c("TTM", "instant"), .by = ratio)
    if (nrow(x) == 0)
        return(dplyr::tibble(ratio = character(), end = as.Date(character()),
                             current = numeric(), year_ago = numeric(),
                             median = numeric(),  lower_fence = numeric(),
                             upper_fence = numeric(), n = integer()))
    latest <- max(x$end)
    cutoff <- seq(latest, by = paste0("-", years, " years"), length.out = 2)[2]
    dplyr::summarize(x,
        current = val[end == max(end)],
        year_ago = {
            prior <- end[end <= max(end) - 350]
            if(length(prior) == 0) NA_real_ else val[end == max(prior)]
        },
        median = stats::median(val[end > cutoff]),
        lower_fence = outlier_limits(val[end > cutoff])[1],
        upper_fence = outlier_limits(val[end > cutoff])[2],
        n = sum(end > cutoff),
        end = max(end),
        .by = ratio) |>
    dplyr::arrange(ratio) |>
    dplyr::relocate(end, .after = ratio)
}
