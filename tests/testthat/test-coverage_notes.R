test_that("coverage_notes has the right shape", {
    n <- coverage_notes(make_coverage())
    expect_named(n, c("metric", "issue", "note"))
})

test_that("coverage_notes produce predictable rows and order", {
    n <- coverage_notes(make_coverage())
    expect_identical(n$metric, c("capex", "interest_expense",
                                 "interest_expense", "inventory"))
    expect_identical(n$issue, c("tag_switch", "stale", "gaps", "no_data"))
})

test_that("coverage_notes has predicatble note texts", {
    n <- coverage_notes(make_coverage())
    expect_identical(n$note, c("Reported under several tags: A, B.",
                               "Last reported 2023-06-30.",
                               "2 quarter(s) missing.",
                               "No data under any mapped tag."))
})

test_that("coverage_notes enforces the 45-day boundary", {
    n <- coverage_notes(make_coverage())
    expect_false("dividends_paid" %in% n$metric)
})

test_that("coverage_notes corretly identifies no_data rows", {
    n <- coverage_notes(make_coverage())
    expect_identical(nrow(n[n$issue == "no_data",]), 1L)
})

test_that("coverage_notes gives no warnings when there are no issues", {
    expect_no_warning(n <- coverage_notes(make_coverage()[1,]))
    expect_identical(nrow(n), 0L)
    expect_named(n, c("metric", "issue", "note"))
})

test_that("coverage_notes gives no warnings with empty input", {
    expect_no_warning(n <- coverage_notes(make_coverage()[0,]))
    expect_identical(nrow(n), 0L)
    expect_named(n, c("metric", "issue", "note"))
})

test_that("coverage_notes gives no warning when every metric is no_data", {
    expect_no_warning(n <- coverage_notes(make_coverage()[5,]))
    expect_identical(nrow(n), 1L)
    expect_identical(n$issue, "no_data")
})
