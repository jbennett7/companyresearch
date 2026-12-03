test_that("render_tearsheet errors if input is not from company_research", {
    expect_error(render_tearsheet(list(a = 1), output_dir = withr::local_tempdir()),
                 "company_research")
})

test_that("render_tearsheet write <TICKER>.html with the company header", {
    skip_if(is.null(quarto::quarto_path()))
    local_mock_research()
    r <- company_research("abc", useragent = "ua")
    out <- render_tearsheet(r, output_dir = withr::local_tempdir())
    expect_true(file.exists(out))
    expect_identical(basename(out), "ABC.html")
    html <- paste(readLines(out, warn = FALSE), collapse = "\n")
    expect_match(html, "ABC CORP", fixed = TRUE)
    expect_match(html, "0000000123", fixed = TRUE)
})

test_that("render_tearsheet uses output_file", {
    skip_if(is.null(quarto::quarto_path()))
    local_mock_research()
    r <- company_research("abc", useragent = "ua")
    dir <- withr::local_tempdir()
    out <- render_tearsheet(r, output_dir = dir, output_file = "x.html")
    expect_identical(out, file.path(dir, "x.html"))
    expect_true(file.exists(out))
})

test_that("render_tearsheet output is self-contained", {
    skip_if(is.null(quarto::quarto_path()))
    local_mock_research()
    r <- company_research("abc", useragent = "ua")
    dir <- withr::local_tempdir()
    out <- render_tearsheet(r, output_dir = dir)
    html <- paste(readLines(out, warn = FALSE), collapse = "\n")
    expect_identical(list.files(dir), c("ABC.html"))
    expect_no_match(html, "tearsheet_files/", fixed = TRUE)
})

test_that("render_tearsheet summary output", {
    skip_if(is.null(quarto::quarto_path()))
    local_mock_research()
    r <- company_research("abc", useragent = "ua")
    dir <- withr::local_tempdir()
    out <- render_tearsheet(r, output_dir = dir)
    html <- paste(readLines(out, warn = FALSE), collapse = "\n")
    expect_match(html, "Valuation", fixed = TRUE)
    expect_match(html, ">P/E</td>", fixed = TRUE)
    expect_match(html, "EV/EBITDA</td>", fixed = TRUE)
    expect_match(html, "Dividend yield</td>", fixed = TRUE)
    expect_match(html, "n/m", fixed = TRUE)
    expect_no_match(html, ">NAx</td>", fixed = TRUE)
    expect_match(html, "data:image/png;base64", fixed = TRUE)
    expect_match(html, "Financial health", fixed = TRUE)
    expect_match(html, ">Operating margin</td>", fixed = TRUE)
    expect_match(html, ">Net debt/EBITDA</td>", fixed = TRUE)
    expect_match(html, ">-</td>", fixed = TRUE)
    expect_no_match(html, ">NA%</td>", fixed = TRUE)
    expect_match(html, "Data notes", fixed = TRUE)
    expect_match(html, ">Interest expense</td>", fixed = TRUE)
    expect_match(html, ">No data under any mapped tag.</td>", fixed = TRUE)
    expect_match(html, "since 2022", fixed = TRUE)
    expect_match(html, "PaymentsToAcquireProductiveAssets", fixed = TRUE)
    expect_match(html, "GAAP", fixed = TRUE)
    expect_identical(lengths(gregexpr("data:image/png;base64", html, fixed = TRUE)), 3L)
})

test_that("render_tearsheet shows a message when there is no valuation", {
    skip_if(is.null(quarto::quarto_path()))
    local_mock_research(history = dplyr::filter(make_company_history(),
                                                metric != "shares_outstanding"))
    r <- company_research("abc", useragent = "ua")
    dir <- withr::local_tempdir()
    out <- render_tearsheet(r, output_dir = dir)
    html <- paste(readLines(out, warn = FALSE), collapse = "\n")
    expect_match(html, "No valuation", fixed = TRUE)
    expect_match(html, "Financial health", fixed = TRUE)
    expect_identical(lengths(gregexpr("data:image/png;base64", html, fixed = TRUE)), 2L)
})

test_that("render_tearsheet errors if research lacks a required element", {
    local_mock_research()
    r <- company_research("abc", useragent = "ua")
    for (nm in c("health", "notes")) {
        expect_error(render_tearsheet(r[names(r) != nm], output_dir = withr::local_tempdir()),
                     "company_research")
    }
})
