#' Label a period by its length from start and end dates
#'
#' @noRd
#' @param start the start date as a date
#' @param end the end date as a date
#' @return a character string of "instant", "3M", "6M", "9M", "FY", "other"
period_of <- function(start, end) {
    days <- as.numeric(end - start) + 1
    dplyr::case_when(
        is.na(start)                   ~ "instant",
        dplyr::between(days, 77, 120)  ~ "3M",       # 11-17 weeks
        dplyr::between(days, 154, 210) ~ "6M",       # 22-30 weeks
        dplyr::between(days, 238, 294) ~ "9M",       # 34-42 weeks
        dplyr::between(days, 350, 378) ~ "FY",
        TRUE                          ~ "other")
}
