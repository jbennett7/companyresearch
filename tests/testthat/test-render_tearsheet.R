test_that("render_tearsheet errors if input is not from company_research", {
    expect_error(render_tearsheet(list(a = 1)), "company_research")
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
