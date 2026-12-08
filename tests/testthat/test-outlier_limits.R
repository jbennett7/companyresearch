test_that("outlier_limits if there are no outliers then nothing is clipped", {
    ol <- outlier_limits(1:10)
    expect_true(ol[1] < 1 && ol[2] > 10)
})

test_that("outlier_limits high spikes are fenced", {
    ol <- outlier_limits(c(1:10, 157))
    # Q1 = 3.5, Q3 = 8.5, IQR = 5: lo = 3.5 - 15, hi = 8.5 + 15
    expect_equal(ol, c(-11.5, 23.5))
})

test_that("outlier_limits low spikes are fenced", {
    ol <- outlier_limits(c(1:10, -1000))
    # Q1 = 2.5, Q3 = 7.5
    expect_equal(ol, c(-12.5, 22.5))
})

test_that("outlier_limits a smaller k value is narrower than a larger k value", {
    ol_1 <- outlier_limits(c(1:10, 157), k = 1)
    ol_3 <- outlier_limits(c(1:10, 157), k = 3)
    expect_true(diff(ol_1) < diff(ol_3))
})

test_that("outlier_limits zero IQR does no clipping", {
    ol <- outlier_limits(c(rep(5, 10), 50))
    expect_identical(ol, c(-Inf, Inf))
})

test_that("outlier_limits all NA values gives no clipping", {
    ol <- outlier_limits(c(NA_real_, NA_real_))
    expect_identical(ol, c(-Inf, Inf))
})

test_that("outlier_limits NAs are ignored", {
    ol <- outlier_limits(c(1:10, NA, 157))
    expect_identical(ol, outlier_limits(c(1:10, 157)))
})
