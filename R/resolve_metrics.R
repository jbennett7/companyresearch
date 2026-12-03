#' Resolve company facts to one value per metric per period
#'
#' Matches facts to the map on taxonomy, tag and unit. For each metric and
#' period, keeps the highest-priority tag, and within it the latest filing (so
#' restatements win). `first_filed` is the earliest filing that reported the
#' period, and for point-in-time use.
#'
#' Sub-annual facts filed more than 800 days after their period ended are
#' ignored: such a fact is not a normal comparative and has been seen mistagged
#' (AT&T's FY2019 10-K tagged its 2018 quarters with 2017 dates).
#'
#' @noRd
#' @param facts tibble from `secfilings::get_companyfacts()`
#' @param map metric map, default `metric_map()`
#' @return tibble with one row per metric and period: metric, tag, start,
#'   end, val, accn, form, filed, first_filed
resolve_metrics <- function(facts, map = metric_map()) {
    dplyr::inner_join(facts, map, by = c("taxonomy", "tag", "unit")) |>
        dplyr::filter(is.na(start) | as.numeric(end - start) >= 300 |
                      as.numeric(filed - end) <= 800) |>
        dplyr::group_by(metric, start, end) |>
        dplyr::mutate(first_filed = min(filed)) |>
        dplyr::arrange(priority, dplyr::desc(filed), .by_group = TRUE) |>
        dplyr::slice(1) |>
        dplyr::ungroup() |>
        dplyr::select(metric, tag, start, end, val, accn, form, filed, first_filed)
}
