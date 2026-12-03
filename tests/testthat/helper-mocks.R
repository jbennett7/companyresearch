local_mock_research <- function(history = make_company_history(),
                                cik = "0000000123",
                                env = parent.frame()) {
    calls <- new.env()
    local_mocked_bindings(
        get_cik = function(ticker, useragent, cache) {
            calls$get_cik <- list(ticker = ticker, useragent = useragent, cache = cache)
            cik
        },
        get_company = function(cik, useragent, cache) "ABC CORP",
        get_companyfacts = function(cik, useragent, cache = "./.cache", refresh = FALSE){
            calls$get_companyfacts <- list(cik = cik, useragent = useragent,
                                           cache = cache, refresh = refresh)
            make_facts()
        },
        .package = "secfilings", .env = env)
    local_mocked_bindings(
        company_history = function(cik, useragent, cache, refresh, map) {
            calls$company_history <- list(cik = cik, useragent = useragent,
                                          cache = cache, refresh = refresh, map = map)
            history
        },
        get_prices = function(ticker, from) {
            calls$get_prices <- list(ticker = ticker, from = from)
            make_market_prices()
        },
        latest_statements = function(cik, filing, useragent, cache, scale = 1e6) {
            calls$latest_statements <- list(cik = cik, accn = filing$accn,
                                            useragent = useragent, cache = cache)
            list(accn = filing$accn, form = filing$form, filed = filing$filed,
                 income = NULL, balance = NULL, cash_flow = NULL)
        },
        .env = env)
    invisible(calls)
}

local_mock_statements <- function(fail = character(), env = parent.frame()) {
    calls <- new.env()
    testthat::local_mocked_bindings(
        process_filing = function(cik, accession, useragent, cache = "./.cache") {
            calls$process_filing <- list(cik = cik, accession = accession,
                                         useragent = useragent, cache = cache)
            list(parsed = TRUE)
        },
        build_statement = function(xbrl, kind, form) {
            calls$forms[[kind]] <- form
            if (kind %in% fail) stop("No ", kind, " role found.")
            list(kind = kind, period = if (kind == "balance") "instant" else "YTD",
                 tree = NULL, data = kind)
        },
        format_statement = function(data, tree, scale = 1e6) {
            calls$scale <- scale
            tibble::tibble(display_label = data)
        },
        .package = "xbrlstatements", .env = env)
    invisible(calls)
}
