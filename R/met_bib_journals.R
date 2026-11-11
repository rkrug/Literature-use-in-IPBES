#' Journals
#'
#' Journals of the references, from both sources:
#' - OpenAlex: the source of the primary location (where OpenAlex considers
#'   the work published), if it is of type `journal`;
#' - Zotero: the field "Publication" of items of type `journalArticle`. The
#'   names are as entered in Zotero (spelled out or abbreviated, with
#'   variants); names that differ only in case, punctuation or spaces are
#'   counted together, under their most frequent spelling.
#'
#' Per journal the number of references (`n`) and their share of all
#' references with a journal (`pc`). In "All Assessments" a work cited in several
#' assessments counts once (Zotero: items with the same DOI).
#'
#' Not yet included: the baseline (all works of the journal in OpenAlex).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `journal`, `n`, `pc`
#' - `items`: one row per reference with a journal (`group`, `source`, `id`,
#'   `journal`, `source_id` (OpenAlex))
met_bib_journals <- function(
  data
) {
  z <- data$zotero[data$zotero$Item.Type == "journalArticle" & trimws(data$zotero$Publication.Title) != "", ]
  w <- data$works[data$works$source_type %in% "journal", ]
  items <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id, journal = trimws(z$Publication.Title)),
    tibble::tibble(group = w$group, id = w$id, journal = w$source, source_id = w$source_id),
    data$groups
  )

  # spelling variants: the most frequent spelling of each name key
  items$name_key <- gsub("[^a-z0-9]", "", tolower(items$journal))
  spelling <- items |>
    dplyr::count(source, name_key, journal) |>
    dplyr::slice_max(n, n = 1, with_ties = FALSE, by = c(source, name_key)) |>
    dplyr::select(source, name_key, spelling = journal)
  items <- items |>
    dplyr::left_join(spelling, by = c("source", "name_key")) |>
    dplyr::mutate(journal = spelling) |>
    dplyr::select(-name_key, -spelling)

  summary <- items |>
    dplyr::count(group, source, journal, name = "n") |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = c(group, source)) |>
    dplyr::arrange(group, source, dplyr::desc(n))

  list(summary = summary, items = items)
}

#' Figure: the 20 most frequent journals, one panel per group
#'
#' @param order Journals per panel or the same in all, see `top_bars()`.
plot_met_bib_journals <- function(
  result,
  order = bar_orders
) {
  order <- match.arg(order)
  d <- top_bars(result$summary, "journal", "pc", order = order)
  p <- ggplot2::ggplot(d, ggplot2::aes(pc, y, text = paste0(group, "<br>", journal, ": ", round(pc, 1), " % (", n, " references)"))) +
    ggplot2::geom_col() +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = "% of references with a journal")
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
