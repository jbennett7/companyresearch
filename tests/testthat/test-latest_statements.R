filing <- tibble::tibble(accn = "0000000123-26-000001",
                         form = "10-Q", filed = as.Date("2026-10-21"))

test_that("latest_statements has the correct shape", {
    skip_if_not_installed("xbrlstatements")
    local_mock_statements()
    s <- latest_statements("123", filing, useragent = "ua", cache = "x")
    expect_named(s, c("accn", "form", "filed", "income", "balance", "cash_flow"))
    expect_identical(s$accn, filing$accn)
    expect_identical(s$form, filing$form)
    expect_identical(s$filed, filing$filed)
})

test_that("latest_statements forwards to processing_filing", {
    skip_if_not_installed("xbrlstatements")
    calls <- local_mock_statements()
    latest_statements("123", filing, useragent = "ua", cache = "x")
    expect_identical(calls$process_filing,
                     list(cik = "123", accession = "0000000123-26-000001",
                          useragent = "ua", cache = "x"))
})

test_that("latest_statements the form reaches every statement", {
    skip_if_not_installed("xbrlstatements")
    calls <- local_mock_statements()
    latest_statements("123", filing, useragent = "ua", cache = "x")
    expect_identical(calls$forms, list(income = "10-Q", balance = "10-Q",
                                       cash_flow = "10-Q"))
})

test_that("latest_statements has the correct contents", {
    skip_if_not_installed("xbrlstatements")
    local_mock_statements()
    s <- latest_statements("123", filing, useragent = "ua", cache = "x")
    expect_identical(s$balance$period, "instant")
    expect_identical(s$income$period, "YTD")
    expect_identical(s$income$table$display_label, "income")
})

test_that("latest_statements scale is forwarded", {
    skip_if_not_installed("xbrlstatements")
    calls <- local_mock_statements()
    s <- latest_statements("123", filing, useragent = "ua", cache = "x", scale = 1e3)
    expect_equal(calls$scale, 1e3)
})

test_that("latest_statements failures", {
    skip_if_not_installed("xbrlstatements")
    local_mock_statements(fail = "cash_flow")
    expect_warning(s <- latest_statements("123", filing, useragent = "ua",
                                          cache = "x", scale = 1e3), "cash_flow")
    expect_null(s$cash_flow)
    expect_false(is.null(s$income))
    expect_true("cash_flow" %in% names(s))
})

test_that("latest_statements no filings gives an error", {
    skip_if_not_installed("xbrlstatements")
    calls <- local_mock_statements()
    expect_error(latest_statements("123", filing[0,], useragent = "ua",
                                   cache = "x", scale = 1e3), "No 10-K or 10-Q")
    expect_null(calls$process_filing)
})

test_that("latest_statements live AT&T Test", {
    skip_if_not_installed("xbrlstatements")
    skip_on_cran()
    skip_if_offline("www.sec.gov")
    skip_if_offline("www.xbrl.org")
    ua <- Sys.getenv("SEC_USERAGENT")
    skip_if(ua == "", "SEC_USERAGENT not set")
    cache = withr::local_tempdir()
    suppressMessages({
        facts <- secfilings::get_companyfacts("732717", ua, cache = cache)
        s <- latest_statements("732717", latest_filing(facts), cache = cache)
    })
    expect_false(is.null(s$income))
    expect_false(is.null(s$balance))
    expect_false(is.null(s$cash_flow))
    expect_true(nrow(s$income$table) > 0)
})
