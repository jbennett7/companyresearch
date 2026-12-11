test_that("company_research has the correct shape", {
    local_mock_research()
    r <- company_research("t", useragent = "ua")
    expect_named(r, c("ticker", "cik", "name", "years", "history", "coverage",
                      "notes", "prices", "ratios", "health", "fundamentals",
                      "valuation", "summary", "statements"))
    expect_identical(r$ticker, "T")
    expect_identical(r$cik, "0000000123")
    expect_identical(r$name, "ABC CORP")
    expect_identical(nrow(r$fundamentals), 8L)
    expect_setequal(unique(r$fundamentals$metric),
                    c("fcf", "net_income", "operating_income", "revenue"))
})

test_that("company_research forwards its arguments", {
    calls <- local_mock_research()
    r <- company_research("t", useragent = "ua", cache = "x", refresh = TRUE,
                          from = "2020-01-01")
    expect_identical(calls$get_cik, list(ticker = "T", useragent = "ua", cache = "x"))
    expect_identical(calls$company_history,
                     list(cik = "0000000123", useragent = "ua", cache = "x",
                          refresh = TRUE, map = metric_map()))
    expect_identical(calls$get_prices, list(ticker = "T", from = "2020-01-01"))
})

test_that("company_research renders statements correctly", {
    calls <- local_mock_research()
    r <- company_research("t", useragent = "ua", cache = "x", refresh = TRUE,
                          from = "2020-01-01", statements = TRUE)
    expect_identical(calls$latest_statements,
                     list(cik = "0000000123", accn = "D", useragent = "ua", cache = "x"))
    expect_false(calls$get_companyfacts$refresh)
    expect_identical(r$statements$accn, "D")
})

test_that("company_research no statements when statements argument is FALSE", {
    calls <- local_mock_research()
    r <- company_research("t", useragent = "ua", cache = "x", refresh = TRUE,
                          from = "2020-01-01", statements = FALSE)
    expect_null(r$statements)
    expect_null(calls$get_companyfacts)
    expect_null(calls$latest_statements)
    expect_true("statements" %in% names(r))
})

test_that("company_research statements failure doesn't stop the research", {
    local_mock_research()
    local_mocked_bindings(latest_statements = function(cik, filing, useragent,
                                                       cache, scale = 1e6)
                          stop("boom"))
    expect_warning(r <- company_research("t", useragent = "ua", cache = "x",
                                         refresh = TRUE, from = "2020-01-01",
                                         statements = TRUE), "boom")
    expect_null(r$statements)
    expect_true(nrow(r$valuation) > 0)
})

test_that("company_research list results match direct calls", {
    local_mock_research()
    r <- company_research("t", useragent = "ua", cache = "x", refresh = TRUE,
                          from = "2020-01-01")
    expect_identical(r$ratios, company_ratios(make_company_history()))
    expect_identical(r$valuation, company_valuation(make_company_history(),
                                                    make_market_prices()))
    expect_identical(r$summary,
        valuation_summary(company_valuation(make_company_history(), make_market_prices())))
    expect_identical(r$coverage, history_coverage(make_company_history()))
    expect_identical(r$health, ratio_summary(company_ratios(make_company_history())))
    expect_identical(r$notes, dplyr::bind_rows(
        coverage_notes(history_coverage(make_company_history())),
        invalid_value_notes(make_company_history())) |>
        dplyr::arrange(match(metric, history_coverage(make_company_history())$metric)))
})

test_that("company_research years error passes through to valuation_summary", {
    local_mock_research()
    expect_error(company_research("t", useragent = "ua", years = 2.5), "years")
})

test_that("company_research errors on unknown ticker", {
    calls <- local_mock_research(cik = NA_character_)
    expect_error(company_research("zzz", useragent = "ua"), "ZZZ")
    expect_null(calls$company_history)
})

test_that("company_research errors with no user agent", {
    calls <- local_mock_research()
    expect_error(company_research("t", useragent = ""), "SEC_USERAGENT")
    expect_null(calls$get_cik)
})

test_that("company_research if no shares_outstanding rows then no valuation rows", {
    local_mock_research(history = dplyr::filter(make_company_history(),
                                                metric != "shares_outstanding"))
    r <- company_research("t", useragent = "ua", cache = "x", refresh = TRUE,
                          from = "2020-01-01")
    expect_identical(nrow(r$valuation), 0L)
    expect_null(r$summary)
    
})

test_that("company_research fundamentals", {
    local_mock_research()
    r <- company_research("t", useragent = "ua", cache = "x", refresh = TRUE,
                          from = "2020-01-01")
    rf <- r$fundamentals
    expect_equal(rf$val[rf$metric == "revenue" & rf$end == as.Date("2023-12-31")], 152)
    expect_equal(rf$val[rf$metric == "revenue" & rf$end == as.Date("2024-03-31")], 156)
    expect_equal(rf$val[rf$metric == "operating_income" & rf$end == as.Date("2023-12-31")], 56)
    expect_equal(rf$val[rf$metric == "operating_income" & rf$end == as.Date("2024-03-31")], 58)
    expect_equal(rf$val[rf$metric == "net_income" & rf$end == as.Date("2023-12-31")], 124)
    expect_equal(rf$val[rf$metric == "net_income" & rf$end == as.Date("2024-03-31")], -52)
    expect_equal(rf$val[rf$metric == "fcf" & rf$end == as.Date("2023-12-31")], 28)
    expect_equal(rf$val[rf$metric == "fcf" & rf$end == as.Date("2024-03-31")], 27)
})

test_that("company_research the years argument reaches ratio_summary()", {
    local_mock_research()
    seen <- NULL
    local_mocked_bindings(ratio_summary = function(ratios, years = 10) {
        seen <<- years
        dplyr::tibble(ratio = character(), n = integer())
    })
    r <- company_research("t", useragent = "ua", years = 3)
    expect_identical(seen, 3)
})

test_that("company_research ensure that notes has a shares_outstanding / invalid row", {
    h <- dplyr::bind_rows(make_company_history(),
                          dplyr::filter(make_zero_shares_history(), val == 0))
    local_mock_research(history = h)
    r <- company_research("t", useragent = "ua", years = 3)
    notes <- dplyr::filter(r$notes, metric == "shares_outstanding" & issue == "invalid")
    valuation <- dplyr::filter(r$valuation, val == 0)
    expect_identical(nrow(notes), 1L)
    expect_identical(nrow(valuation), 0L)
})

test_that("company_research live AT&T Test", {
    skip_on_cran()
    skip_if_offline("query1.finance.yahoo.com")
    skip_if_offline("www.sec.gov")
    skip_if_offline("www.xbrl.org")
    ua <- Sys.getenv("SEC_USERAGENT")
    skip_if(ua == "", "SEC_USERAGENT not set")
    suppressMessages({
        r <- company_research("t", cache = withr::local_tempdir(),
                              from = "2024-01-01")
    })
    expect_identical(r$cik, "0000732717")
    expect_identical(nrow(r$health), 10L)
    expect_false(is.null(r$summary))
    expect_true(nrow(r$history) > 0)
    expect_true("operating_cash_flow" %in%
                r$notes$metric[r$notes$issue == "tag_switch"])
    expect_true(r$statements$form %in% c("10-K", "10-Q"))
    expect_false(is.null(r$statements$income))
    expect_true(any(r$notes$metric == "shares_outstanding" & r$notes$issue == "invalid"))
})

test_that("health_summary leaves out ratios with no value in the window", {
    expect_true("interest_coverage" %in% ratio_summary(make_ratios(), years = 1)$ratio)
    expect_false("interest_coverage" %in% health_summary(make_ratios(), years = 1)$ratio)
})
