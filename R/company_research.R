#' Health ratios to show: those with a value in the window
#'
#' @noRd
#' @param ratios output of [company_ratios()]
#' @param years the lookback window
#' @return `ratio_summary()` without ratios that have no value in the window
health_summary <- function(ratios, years)
    dplyr::filter(ratio_summary(ratios, years), n > 0)

#' Research one company from its ticker
#'
#' Looks up the company's CIK from its ticker, downloads its SEC companyfacts
#' and Yahoo prices, and builds everything the tearsheet needs: the
#' fundamentals history, its coverage, financial health ratios, monthly
#' valuation multiples, and a summary of the current multiples and health
#' ratios against their own history.
#'
#' The same ticker is used for the SEC lookup and for Yahoo. The two sources
#' sometimes write share-class tickers differently (e.g., `"BRK-B"` versus
#' `"BRK.B"`), so such companies may not be found by one of them.
#'
#' @param ticker Stock symbol, e.g. `"T"`; case does not matter.
#' @inheritParams company_history
#' @param years Length of the lookback window in whole years; passed to
#'     [valuation_summary()] and [ratio_summary()].
#' @param from First date of prices to download, as `"YYYY-MM-DD"`; passed to
#'     [get_prices()]. Only affects prices, and therefore the valuation; the
#'     SEC fundamentals history always covers everything filed. Set it at least
#'     `years` back for a full valuation window.
#' @param statements If `TRUE`, build the latest income statement, balance
#'     sheet and cash flow statement from the most recent 10-K or 10-Q (needs
#'     the xbrlstatements package; slow, since it downloads and parses the
#'     whole filing).
#' @return A named list:
#'   \describe{
#'     \item{ticker}{The ticker, in upper case.}
#'     \item{cik}{The 10-digit, zero-padded CIK.}
#'     \item{name}{Company name from the SEC ticker list.}
#'     \item{years}{The lookback window, in years, used for `summary` and `health`.}
#'     \item{history}{Fundamentals history from [company_history()].}
#'     \item{coverage}{Per-metric coverage from [history_coverage()].}
#'     \item{notes}{Data-quality notes from [coverage_notes()]: metrics with no
#'         data, stale metrics, gaps, tag switches and impossible values that
#'         were ignored (a share count of zero or less).}
#'     \item{prices}{Daily prices from [get_prices()].}
#'     \item{ratios}{Financial health ratios from [company_ratios()].}
#'     \item{health}{Each health ratio's latest value against a year earlier
#'         and its median over the window, from [ratio_summary()]. Ratios with
#'         no value in the window are left out.}
#'     \item{fundamentals}{Trailing-twelve-month revenue, operating income, net
#'         income and free cash flow: `metric`, `end`, `val`, `first_filed`}
#'     \item{valuation}{Monthly multiples from [company_valuation()].}
#'     \item{summary}{Current multiples against their history from
#'         [valuation_summary()], or `NULL` if there is no valuation (for example,
#'         no share count in the filings).}
#'  }
#'
#' @examples
#' \dontrun{
#' r <- company_research("T")
#' r$summary
#' dplyr::filter(r$ratios, ratio == "roe", period == "FY")
#' }
#' @export
company_research <- function(ticker,
                             useragent  = Sys.getenv("SEC_USERAGENT"),
                             cache      = "./.cache",
                             refresh    = FALSE,
                             map        = metric_map(),
                             years      = 10,
                             from       = "2000-01-01",
                             statements = rlang::is_installed("xbrlstatements")) {

    if (is.na(useragent) || !nzchar(useragent))
        stop("SEC requires a useragent being set. ",
             "Please set the environment variable SEC_USERAGENT.", call. = FALSE)
    ticker <- toupper(ticker)
    cik <- secfilings::get_cik(ticker, useragent, cache)
    if (is.na(cik)) stop("Ticker ", ticker, " not found in the SEC ticker list.", call. = FALSE)
    company <- secfilings::get_company(cik, useragent, cache)
    h <- company_history(cik, useragent = useragent, cache = cache,
                         refresh = refresh, map = map)
    fu <- add_ttm(add_derived_metrics(h), map) |>
        dplyr::filter(period == "TTM",
                      metric %in% c("revenue", "operating_income", "net_income", "fcf")) |>
        dplyr::select(metric, end, val, first_filed) |>
        dplyr::arrange(metric, end)
    p <- get_prices(ticker, from)
    cr <- company_ratios(h, map)
    health <- health_summary(cr, years)
    cv <- company_valuation(h, p, map)
    hc <- history_coverage(h, map)
    notes <- dplyr::bind_rows(coverage_notes(hc), invalid_value_notes(h)) |>
        dplyr::arrange(match(metric, hc$metric))
    vs <- if (nrow(cv) > 0) valuation_summary(cv, years) else NULL
    st <- NULL
    if(statements) {
        facts <- secfilings::get_companyfacts(cik, useragent, cache)
        filing <- latest_filing(facts)
        st <- tryCatch(latest_statements(cik, filing, useragent, cache),
                       error = function(e) {
                           warning("Could not build the latest statements: ",
                                   conditionMessage(e), call. = FALSE)
                           NULL
                       })
    }
    list(
         ticker       = ticker,
         cik          = cik,
         name         = company,
         years        = years,
         history      = h,
         coverage     = hc,
         notes        = notes,
         prices       = p,
         ratios       = cr,
         health       = health,
         fundamentals = fu,
         valuation    = cv,
         summary      = vs,
         statements   = st)
}
