#' Journals
#'
#' Journals of the works found in OpenAlex: the source of the primary location
#' (where OpenAlex considers the work published) of type `journal`. Per journal
#' the number of works (`works`) and their share of all works with a journal
#' (`pc`). In "All IPBES" a work cited in several assessments counts once.
#'
#' Not yet included: the baseline (all works of the journal in OpenAlex).
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source_id`, `journal`, `works`, `pc`
#' - `items`: one row per work with a journal (`group`, `id`, `source_id`,
#'   `journal`)
met_bib_journals <- function(
  data
) {
  items <- data$works |>
    dplyr::filter(source_type %in% "journal") |>
    dplyr::select(group, id, source_id, journal = source) |>
    with_all(data$groups, id = "id")

  summary <- items |>
    dplyr::count(group, source_id, journal, name = "works") |>
    dplyr::mutate(pc = 100 * works / sum(works), .by = group) |>
    dplyr::arrange(group, dplyr::desc(works))

  list(summary = summary, items = items)
}

#' Figure: the 20 most frequent journals in all IPBES assessments
plot_met_bib_journals <- function(
  result
) {
  d <- result$summary |>
    dplyr::filter(group == "All IPBES") |>
    dplyr::slice_max(works, n = 20, with_ties = FALSE)
  ggplot2::ggplot(d, ggplot2::aes(stats::reorder(journal, works), works)) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(x = NULL, y = "Works cited (All IPBES)")
}
