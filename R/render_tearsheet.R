#' Render a one-page tearsheet
#'
#' Writes a self-contained HTML. Needs the Quarto command-line tool and the
#' ggplot2, scales and knitr packages.
#'
#' @param research The output of [company_research()].
#' @param output_file File name only, without a directory; defaults to `<TICKER>.html`.
#' @param output_dir Directory to write the HTML file into.
#' @param quiet If TRUE, hide Quarto's progress output.
#' @return The path to the HTML, invisibly
#' @examples
#' \dontrun{ r <- company_research("T"); render_tearsheet(r) }
#' @export
render_tearsheet <- function(research, output_dir = ".", output_file = NULL, quiet = TRUE) {
    rlang::check_installed(c("quarto", "ggplot2", "scales", "knitr"),
                           reason = "to render the tearsheet")
    if (!is.list(research) || !all(c("ticker", "cik", "name", "history",
        "coverage", "notes", "prices", "ratios", "valuation", "summary",
        "years", "fundamentals", "health", "statements") %in% names(research)))
            stop("research must be the output of company_research()", call. = FALSE)
    if (is.null(output_file)) output_file <- paste0(research$ticker, ".html")
    if (is.null(quarto::quarto_path()))
        stop("Quarto not found; install it from https://quarto.org", call. = FALSE)
    dir <- tempfile("tearsheet")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    template <- system.file("tearsheet", "tearsheet.qmd", package = "companyresearch")
    if (!nzchar(template)) stop("Tearsheet template not found", call. = FALSE)
    file.copy(template, dir)
    saveRDS(research, file.path(dir, "research.rds"))
    quarto::quarto_render(file.path(dir, "tearsheet.qmd"),
        execute_params = list(data = file.path(dir, "research.rds")), quiet = quiet)
    dest <- file.path(output_dir, output_file)
    if (!file.copy(file.path(dir, "tearsheet.html"), dest, overwrite = TRUE))
        stop("Could not write ", dest, call. = FALSE)
    invisible(dest)
}
