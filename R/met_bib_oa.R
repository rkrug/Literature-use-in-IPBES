#' Open access
#'
#' Open access status of the works found in OpenAlex, as determined by
#' OpenAlex: `diamond`, `gold`, `hybrid`, `green`, `bronze` or `closed`. Per
#' status the number of works (`works`) and their share (`pc`). In
#' "All IPBES" a work cited in several assessments counts once.
#'
#' Not yet included: the baseline (status of all works in OpenAlex of the same
#' years).
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `oa_status`, `works`, `pc`
#' - `items`: one row per work (`group`, `id`, `year`, `oa_status`)
met_bib_oa <- function(
  data
) {
  items <- data$works |>
    dplyr::select(group, id, year, oa_status) |>
    with_all(data$groups, id = "id")

  summary <- items |>
    dplyr::count(group, oa_status, name = "works") |>
    dplyr::mutate(pc = 100 * works / sum(works), .by = group)

  list(summary = summary, items = items)
}

#' Figure: share of each open access status per group
plot_met_bib_oa <- function(
  result
) {
  levels <- c("diamond", "gold", "hybrid", "green", "bronze", "closed")
  d <- dplyr::mutate(result$summary, oa_status = factor(oa_status, levels = levels))
  ggplot2::ggplot(d, ggplot2::aes(factor(group, levels = rev(levels(group))), pc, fill = oa_status)) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_brewer(palette = "Set2", na.value = "grey70") +
    ggplot2::labs(x = NULL, y = "% of works", fill = "Status")
}
