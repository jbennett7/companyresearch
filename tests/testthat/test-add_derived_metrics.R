test_that("add_derived_metrics keeps the input rows unchanged", {
    h <- make_history()
    out <- add_derived_metrics(h)
    expect_identical(nrow(out), 24L)
    expect_identical(out[seq_len(nrow(h)), ], h)
})

test_that("add_derived_metrics computes fcf as operating cash flow minus capex", {
    h <- add_derived_metrics(make_history())
    expect_equal(h$val[h$metric == "fcf" & h$end == as.Date("2025-03-31")], 200)
    expect_equal(h$val[h$metric == "fcf" & h$period == "Q" &
                 h$end == as.Date("2025-12-31")], 230)
    expect_equal(h$val[h$metric == "fcf" & h$period == "FY"], 750)
})

test_that("add_derived_metrics computes ebitda as operating income plus D&A", {
    h <- add_derived_metrics(make_history())
    expect_equal(h$val[h$metric == "ebitda" & h$end == as.Date("2025-03-31")], 250)
    expect_equal(h$val[h$metric == "ebitda" & h$period == "FY"], 1010)
})

test_that("add_derived_metrics computes total and net debt at balance-sheet dates", {
    h <- add_derived_metrics(make_history())
    expect_equal(h$val[h$metric == "total_debt" & h$end == as.Date("2025-12-31")], 1000)
    expect_equal(h$val[h$metric == "net_debt" & h$end == as.Date("2025-12-31")], 850)
    expect_identical(
        dplyr::filter(h, metric %in% c("total_debt", "net_debt")) |>
            dplyr::select(start, source, tag),
        tibble::tibble(start = as.Date(c(NA, NA)), source = c("computed", "computed"),
                       tag = c(NA_character_, NA_character_)))
})

test_that("add_derived_metrics skips periods with a missing input", {
    h <- add_derived_metrics(make_history())
    expect_identical(nrow(dplyr::filter(h, metric == "fcf",
                                        end == as.Date("2025-06-30"))), 0L)
    expect_identical(nrow(dplyr::filter(h, metric == "total_debt",
                                        end == as.Date("2025-09-30"))), 0L)
    expect_identical(nrow(dplyr::filter(h, metric == "ebitda",
                                        end == as.Date("2025-06-30"))), 0L)
})

test_that("add_derived_metrics dates a computed value by its later input", {
    h <- add_derived_metrics(make_history())
    expect_identical(dplyr::filter(h, metric == "ebitda",
                                   end == as.Date("2025-03-31")) |>
                     dplyr::select(filed, first_filed),
                     tibble::tibble(filed = as.Date("2025-05-10"),
                                    first_filed = as.Date("2025-05-10")))
})

debt_history <- function(current_tag, stb=NULL) {
    h <- tibble::tibble(metric = c("debt_current", "debt_noncurrent"),
                        val = c(100, 900), tag = c(current_tag, "LongTermDebtNoncurrent"))
    if (!is.null(stb))
        h <- tibble::add_row(h, metric = "short_term_borrowings", val = stb,
                             tag = "ShortTermBorrowings")
    dplyr::mutate(h, period = "instant", start = as.Date(NA), end = as.Date("2025-12-31"),
                  source = "reported", filed = as.Date("2026-02-15"),
                  first_filed = as.Date("2026-02-15")) |>
        dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}
total <- function(h) dplyr::filter(add_derived_metrics(h), metric == "total_debt")

test_that("total_debt adds short-term borrowings to LongTermDebtCurrent", {
    expect_equal(total(debt_history("LongTermDebtCurrent", stb = 40))$val, 1040)
})

test_that("total_debt doesn't add short-term borrowings to DebtCurrent", {
    expect_equal(total(debt_history("DebtCurrent", stb = 40))$val, 1000)
})

test_that("total_debt counts missing short-term borrowings as none", {
    expect_equal(total(debt_history("LongTermDebtCurrent"))$val, 1000)
})

test_that("total_debt is first known when its last part is filed", {
    h <- debt_history("LongTermDebtCurrent", stb = 40)
    h$first_filed[h$metric == "short_term_borrowings"] <- as.Date("2026-03-01")
    expect_identical(total(h)$first_filed, as.Date("2026-03-01"))
})

cash_history <- function(sti = NULL, total = NULL) {
    h <- tibble::tibble(metric = "cash", val = 100,
                        tag = "CashAndCashEquivalentsAtCarryingValue")
    if (!is.null(sti))
        h <- tibble::add_row(h, metric = "short_term_investments", val = sti,
                             tag = "ShortTermInvestments")
    if (!is.null(total))
        h <- tibble::add_row(h, metric = "cash_and_short_term_investments", val = total,
                             tag = "CashCashEquivalentsAndShortTermInvestments")
    dplyr::mutate(h, period = "instant", start = as.Date(NA), end = as.Date("2025-12-31"),
                  source = "reported", filed = as.Date("2026-02-15"),
                  first_filed = as.Date("2026-02-15")) |>
        dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}

liquid <- function(h) dplyr::filter(add_derived_metrics(h), metric == "liquid_assets")

test_that("liquid_assets uses the reported total when there is one", {
    expect_equal(liquid(cash_history(sti = 40, total = 150))$val, 150)
})

test_that("liquid_assets add short-term investments to cash without a total", {
    expect_equal(liquid(cash_history(sti = 40))$val, 140)
})

test_that("liquid_assets is cash alone when nothing else is reported", {
    expect_equal(liquid(cash_history())$val, 100)
})

test_that("liquid_assets is first known when its last part is filed", {
    h <- cash_history(sti = 40)
    h$first_filed[h$metric == "short_term_investments"] <- as.Date("2026-03-01")
    expect_identical(liquid(h)$first_filed, as.Date("2026-03-01"))
})

test_that("net_debt subtracts cash and short-term investments", {
    h <- add_derived_metrics(dplyr::bind_rows(debt_history("DebtCurrent"),
                                              cash_history(sti = 40)))
    expect_equal(h$val[h$metric == "net_debt"], 1000 - 140)
})
