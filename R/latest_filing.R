#' Find the latest filing in company facts
#'
#' `10-K/A` and `10-Q/A` forms are excluded by default. An amendment often
#' contains only the changed part, so it may not include the full statements.
#'
#' @noRd
#' @param facts The output of secfilings::get_companyfacts().
#' @param forms Form types to consider; amendments are excluded unless listed.
#' @return A one-row tibble with `accn`, `form` and `filed` for the most
#'     recently filed form in `forms`. It returns 0 rows if there is none.
latest_filing <- function(facts, forms = c("10-K", "10-Q")) {
    dplyr::filter(facts, form %in% forms) |>
        dplyr::arrange(dplyr::desc(filed), dplyr::desc(accn)) |>
        dplyr::slice(1) |>
        dplyr::select(accn, form, filed)
}
