test_that("valuation_summary has the correct shape", {
    vs <- valuation_summary(make_valuation())
    expect_named(vs, c("multiple", "date", "current", "median",
                       "p25", "p75", "min", "max", "lower_fence",
                       "upper_fence", "percentile", "n"))
    expect_identical(nrow(vs), 3L)
    expect_identical(vs$multiple, c("fcf_yield", "pe", "ps"))
})

test_that("valuation_summary pe statistics (years = 10)", {
    vs <- valuation_summary(make_valuation())
    expect_equal(vs$current[vs$multiple == "pe"], 28)
    expect_equal(vs$percentile[vs$multiple == "pe"], 1)
    expect_identical(as.numeric(vs[vs$multiple ==
                                "pe",c("median", "p25", "p75", "min", "max", "n")]),
                     c(14, 12, 16, 10, 28, 5L))
})

test_that("valuation_summary percentile uses <=", {
    vs <- valuation_summary(make_valuation())
    expect_equal(vs$percentile[vs$multiple == "ps"], 0.4)
})

test_that("valuation_summary current date is the latest overall", {
    vs <- valuation_summary(make_valuation())
    expect_true(all(vs$date == as.Date("2024-06-28")))
})

test_that("valuation_summary no current value for fcf_yield", {
    vs <- valuation_summary(make_valuation())
    expect_true(all(is.na(as.numeric(vs[vs$multiple ==
                                     "fcf_yield", c("current", "percentile")]))))
})

test_that("valuation_summary window length (years = 20)", {
    vs <- valuation_summary(make_valuation(), years = 20)
    expect_identical(vs$max[vs$multiple == "pe"], 100)
    expect_identical(vs$n[vs$multiple == "pe"], 6L)
    expect_equal(vs$percentile[vs$multiple == "pe"], 5/6)
    expect_identical(vs$median[vs$multiple == "pe"], 15)
    expect_identical(vs$p25[vs$multiple == "pe"], 12.5)
    expect_identical(vs$p75[vs$multiple == "pe"], 25)
    expect_identical(vs$n[vs$multiple == "fcf_yield"], 5L)
})

test_that("valuation_summary window edge at years = 10 is cutoff", {
    vs <- valuation_summary(make_valuation())
    expect_identical(vs$n[vs$multiple == "fcf_yield"], 4L)
    expect_equal(vs$max[vs$multiple == "fcf_yield"], 0.0127)
})

test_that("valuation_summary rejects invalid years", {
    expect_error(valuation_summary(make_valuation(), years = 2.5), "years")
    expect_error(valuation_summary(make_valuation(), years = 0), "years")
})

test_that("valuation_summary fences are Q1 - 3 IQR and Q3 + 3 IQR of the window", {
    # years = 10: pe is 10, 12, 14, 16, 28 -> Q1 12, Q3 16, IQR 4
    vs <- valuation_summary(make_valuation())
    pe <- vs[vs$multiple == "pe",]
    expect_equal(c(pe$lower_fence, pe$upper_fence), c(0, 28))
    # years = 20 adds the 2013 value of 100 -> Q1 12.5, Q3 25, IQR 12.5
    vs <- valuation_summary(make_valuation(), years = 20)
    pe <- vs[vs$multiple == "pe", ]
    expect_equal(c(pe$lower_fence, pe$upper_fence), c(-25, 62.5))
})
