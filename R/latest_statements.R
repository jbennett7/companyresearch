#' Retrieve the latest statement
#'
#' @noRd
#' @param cik The company CIK.
#' @param filing One row from latest_filing(): `accn`, `form`, `filed`.
#' @param useragent User-Agent sent to the SEC, normally "Name email".
#'   Defaults to the `SEC_USERAGENT` environment variable.
#' @param cache The cache directory.
#' @param scale Divisor for amounts, passed to [format_statement()]; the
#'     default 1e6 shows millions.
#' @return A list with `accn`, `form` and `filed`, and `income`, `balance` and
#'     `cash_flow`, each `list(period, table)` or `NULL`. `period` is `"3M"`,
#'     `"YTD"`, `"FY"` or `"instant"`; `table` is from [format_statement()].
latest_statements <- function(cik,
                              filing,
                              useragent = Sys.getenv("SEC_USERAGENT"),
                              cache     = "./.cache",
                              scale     = 1e6) {
    rlang::check_installed("xbrlstatements", reason = "to build the latest financial statements")
    if (nrow(filing) == 0) stop("No 10-K or 10-Q filing found.", call. = FALSE)
    xbrl <- xbrlstatements::process_filing(cik, filing$accn, useragent, cache)
    kinds <- c("income", "balance", "cash_flow")
    statements <- lapply(kinds, function(kind) {
        tryCatch({
            s <- xbrlstatements::build_statement(xbrl, kind, filing$form)
            list(period = s$period,
                 table = xbrlstatements::format_statement(s$data, s$tree, scale))
        }, error = function(e) {
            warning("Could not build the ", kind, " statement: ",
                    conditionMessage(e), call. = FALSE)
            NULL
        })
    })
    c(list(accn = filing$accn, form = filing$form, filed = filing$filed),
      stats::setNames(statements, kinds))
}
