test_that("company_valuation has the correct shape and values", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_named(cv, c("date", "multiple", "val", "end"))
    expect_identical(sort(unique(cv$multiple)),
                     c("dividend_yield", "ev_ebitda", "fcf_yield", "pe", "ps"))
    expect_identical(nrow(cv), 14L)
    expect_identical(cv, dplyr::arrange(cv, multiple, date))
})

test_that("company_valuation pe values are correctly calculated", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_equal(cv$val[cv$multiple == "pe"], c(2200/124, 2400/124))
    expect_identical(cv$end[cv$multiple == "pe"], as.Date(c("2023-12-31", "2023-12-31")))
})

test_that("company_valuation ps values are correctly calculated", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_equal(cv$val[cv$multiple == "ps"], c(2200/152, 2400/152, 2730/156))
    expect_identical(cv$end[cv$multiple == "ps"],
                     as.Date(c("2023-12-31", "2023-12-31", "2024-03-31")))
})

test_that("company_valuation ev_ebitda values are correctly calculated", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_equal(cv$val[cv$multiple == "ev_ebitda"], c(2700/62, 2900/62, 3230/64))
})

test_that("company_valuation yield values are calculated flow/base", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_equal(cv$val[cv$multiple == "dividend_yield"], c(12/2200, 12/2400, 12/2730))
    expect_equal(cv$val[cv$multiple == "fcf_yield"], c(28/2200, 28/2400, 27/2730))
})

test_that("company_valuation does not look-ahead for its data", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_identical(min(cv$date), as.Date("2024-02-29"))
})

test_that("company_valuation drops pe when TTM net income is not positive", {
    cv <- company_valuation(make_company_history(), make_market_prices())
    expect_false(as.Date("2024-04-30") %in% cv$date[cv$multiple == "pe"])
})

test_that("company_valuation yields keep negative values", {
    h <- make_company_history() |>
        dplyr::mutate(val = dplyr::if_else(metric == "capex" & end == as.Date("2024-03-31"),
                                           50, val))
    cv <- company_valuation(h, make_market_prices())
    expect_equal(cv$val[cv$multiple == "fcf_yield" & cv$date == as.Date("2024-04-30")], -19/2730)
})

test_that("company_valuation has no ev_ebitda when net_debt does not exist", {
    h <- make_company_history() |>
        dplyr::filter(metric != "net_debt")
    cv <- company_valuation(h, make_market_prices())
    expect_identical(nrow(cv |> dplyr::filter(multiple == "ev_ebitda")), 0L)
    expect_identical(nrow(cv |> dplyr::filter(multiple == "pe")), 2L)
    expect_identical(nrow(cv |> dplyr::filter(multiple == "ps")), 3L)
    expect_identical(nrow(cv |> dplyr::filter(multiple == "fcf_yield")), 3L)
    expect_identical(nrow(cv |> dplyr::filter(multiple == "dividend_yield")), 3L)
})

test_that("company_valuation drops a multiple whose TTM flow is more than a year old", {
    h <- dplyr::bind_rows(make_company_history(), tibble::tibble(
        metric = "shares_outstanding", period = "instant", start = as.Date(NA),
        end = as.Date("2025-01-20"), val = 210, source = "reported",
        tag = "EntityCommonStockSharesOutstanding",
        filed = as.Date("2025-01-25"), first_filed = as.Date("2025-01-25")))
    prices <- dplyr::bind_rows(make_market_prices(), tibble::tibble(
        date = as.Date(c("2025-02-28", "2025-04-30")), close = 20, split_factor = 1))
    ps <- dplyr::filter(company_valuation(h, prices), multiple == "ps")
    expect_true(as.Date("2025-02-28") %in% ps$date)    # TTM end 2024-03-31: 334 days
    expect_false(as.Date("2025-04-30") %in% ps$date)   # 395 days
})
