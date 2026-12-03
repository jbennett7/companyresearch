test_that("latest_filing has the correct shape and returns the correct information", {
  expect_identical(latest_filing(make_facts()),
                   tibble::tibble(accn = "D", form = "10-K", filed = as.Date("2026-02-15")))
})

test_that("latest_filing amendments are ignored", {
    expect_false(latest_filing(make_facts())$accn == "E")
})

test_that("latest_filing forms arguments gives correct form", {
    expect_identical(latest_filing(make_facts(), forms = "10-Q")$accn, "A")
})

test_that("latest_filing gives only one row", {
    expect_identical(nrow(latest_filing(make_facts())), 1L)
})

test_that("latest_filing gives no rows when no form matches", {
    x <- latest_filing(make_facts(), forms = "S-1")
    expect_identical(nrow(x), 0L)
    expect_named(x, c("accn", "form", "filed"))
})
