#' Tearsheet measures that need each metric
#'
#' Keep in step with company_ratios(), company_valuation() and
#' add_derived_metrics(). Metrics not listed (income_tax, eps_diluted,
#' diluted_shares, total_assets) feed no ratio or multiple.
#' @noRd
METRIC_USES <- c(
    revenue                   = "operating margin, net margin, FCF margin and P/S",
    operating_income          = "operating margin, interest coverage, ROIC, EV/EBITDA and net debt/EBITDA",
    net_income                = "net margin, ROE, payout ratio and P/E",
    interest_expense          = "interest coverage",
    depreciation_amortization = "EV/EBITDA and net debt/EBITDA",
    operating_cash_flow       = "FCF margin, dividend FCF coverage and FCF yield",
    capex                     = "FCF margin, dividend FCF coverage and FCF yield",
    dividends_paid            = "payout ratio, dividend FCF coverage and dividend yield",
    cash                      = "ROIC, net debt/EBITDA and EV/EBITDA",
    debt_current              = "debt/equity, ROIC, net debt/EBITDA and EV/EBITDA",
    debt_noncurrent           = "debt/equity, ROIC, net debt/EBITDA and EV/EBITDA",
    equit                     = "debt/equity, ROE and ROIC",
    shares_outstanding        = "all valuation multiples"
)

#' @noRd
no_data_note <- function(metric) {
    uses <- unname(METRIC_USES[metric])
    paste0("No data under any mapped tag; the company may report it under ",
           "its own tag.",
           ifelse(is.na(uses), "",
                  paste0(" Without it, ", uses, " can't be calculated.")))
}

#' Flag weak spots in a company's history
#'
#' Turns the output of [history_coverage()] into short notes for the tearsheet:
#' metrics with no data, metrics that stopped being reported, gaps between
#' quarters, and metrics reported under more than one tag.
#'
#' A metric can have several notes; a metric with no issues has none. A metric
#' with no data gets only the `no_data` note.
#'
#' Short-term borrowings and short-term investments get no notes: companies
#' report them only when they have any.
#'
#' @param coverage Output of [history_coverage()].
#' @return A tibble with one row per issue, in map order and then in the order
#'   of the issues below (no rows if there are no issues):
#'   \describe{
#'     \item{metric}{The metric, as in `coverage`.}
#'     \item{issue}{`"no_data"`: no rows under any mapped tag; the note names
#'         the measures that can't be calculated without it.
#'         `"stale"`: `last_end` is more than 45 days before the latest
#'         `last_end` of any metric (the tolerance allows for 52/53-week
#'         quarters; a metric reported only annually is usually stale).
#'         `"gaps"`: one or more quarters missing between `first_end` and
#'         `last_end`. `"tag_switch"`: values came from more than one tag.}
#'     \item{note}{A short sentence describing the issue, for the tearsheet.}
#' }
#' @examples
#' \dontrun{
#' h <- company_history("732717")
#' coverage_notes(history_coverage(h))
#' }
#' @export
coverage_notes <- function(coverage) {
    optional <- c("short_term_borrowings", "short_term_investments",
                  "cash_and_short_term_investments")
    coverage <- dplyr::filter(coverage, !metric %in% optional)
    has_data <- coverage$n_q + coverage$n_fy + coverage$n_instant > 0
    latest <- if (any(has_data))
        max(coverage$last_end[has_data], na.rm = TRUE) else as.Date(NA)
    no_data <- dplyr::filter(coverage, !has_data) |>
        dplyr::transmute(metric, issue = "no_data",
                         note = no_data_note(metric))
    stale <- dplyr::filter(coverage, last_end < latest - 45) |>
        dplyr::transmute(metric, issue = "stale",
                         note = paste0("Last reported ",
                                       format(last_end, "%Y-%m-%d"), "."))
    gaps <- dplyr::filter(coverage, missing_q > 0) |>
        dplyr::transmute(metric, issue = "gaps",
                         note = paste0(missing_q, " quarter(s) missing."))
    tag_switch <- dplyr::filter(coverage, grepl(", ", tags)) |>
        dplyr::transmute(metric, issue = "tag_switch",
                         note = paste0("Reported under several tags: ", tags, "."))
    dplyr::bind_rows(no_data, stale, gaps, tag_switch) |>
        dplyr::arrange(match(metric, coverage$metric),
                       match(issue, c("no_data", "stale", "gaps", "tag_switch")))
}
