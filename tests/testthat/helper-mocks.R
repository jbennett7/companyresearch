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
        .env = env)
    invisible(calls)
}
