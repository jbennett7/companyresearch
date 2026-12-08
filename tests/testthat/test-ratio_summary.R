test_that("ratio_summary has the correct shape", {
    rs <- ratio_summary(make_ratios())
    expect_named(rs, c("ratio", "end", "current", "year_ago", "median",
                       "lower_fence", "upper_fence", "n"))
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
    expect_named(ratio_summary(make_ratios()[0,]), names(ratio_summary(make_ratios())))
})

test_that("ratio_summary fences use only the window", {
    # years = 2: net_margin window is 0.025, 0.03, 0.04, 0.05, 0.06
    # -> Q1 0.03, Q3 0.05, IQR 0.02
    rs <- ratio_summary(make_ratios(), years = 2)
    nm <- rs[rs$ratio == "net_margin", ]
    expect_equal(c(nm$lower_fence, nm$upper_fence), c(-0.03, 0.11))
})

test_that("ratio_summary fences don't clip when the window is empty", {
    rs <- ratio_summary(make_ratios(), years = 1)
    ic <- rs[rs$ratio == "interest_coverage", ]
    expect_identical(c(ic$lower_fence, ic$upper_fence), c(-Inf, Inf))
})
