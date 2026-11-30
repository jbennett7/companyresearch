test_that("ratio_summary has the correct shape", {
    rs <- ratio_summary(make_ratios())
    expect_named(rs, c("ratio", "end", "current", "year_ago", "median", "n"))
    expect_identical(nrow(rs), 5L)
    expect_identical(rs$ratio, sort(rs$ratio))
})

test_that("ratio_summary Q and FY rows are ignored", {
    rs <- ratio_summary(make_ratios())
    expect_equal(rs$current[rs$ratio == "net_margin"], 0.06)
    expect_identical(rs$end[rs$ratio == "net_margin"], as.Date("2024-06-30"))
})

test_that("ratio_summary own latest end", {
    rs <- ratio_summary(make_ratios())
    expect_equal(rs$current[rs$ratio == "interest_coverage"], 5)
    expect_identical(rs$end[rs$ratio == "interest_coverage"], as.Date("2023-03-31"))
})

test_that("ratio_summary year_ago correctly found", {
    rs <- ratio_summary(make_ratios())
    expect_equal(rs$year_ago, c(1.0, 4.0, 0.04, NA, 0.08))
})

test_that("ratio_summary window and boundary", {
    rs <- ratio_summary(make_ratios(), years = 2)
    expect_identical(rs$n[rs$ratio == "net_margin"], 5L)
    expect_equal(rs$median[rs$ratio == "net_margin"], 0.04)
})

test_that("ratio_summary stale ratio outside window", {
    rs <- ratio_summary(make_ratios(), years = 1)
    expect_identical(rs$n[rs$ratio == "interest_coverage"], 0L)
    expect_equal(rs$median[rs$ratio == "interest_coverage"], NA_real_)
    expect_equal(rs$current[rs$ratio == "interest_coverage"], 5)
})

test_that("ratio_summary guard", {
    expect_error(ratio_summary(make_ratios(), years = 2.5), "years")
})


test_that("ratio_summary empty input", {
    expect_identical(nrow(ratio_summary(make_ratios()[0,])), 0L)
    expect_no_warning(nrow(ratio_summary(make_ratios()[0,])))
})
