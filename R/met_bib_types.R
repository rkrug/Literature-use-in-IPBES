#' Document types
#'
#' Types of the references, from both sources: Zotero item type
#' (`journalArticle`, `book`, `report`, ...) and OpenAlex work type (`article`,
#' `review`, `book-chapter`, ...). The two use different vocabularies, so the
#' types are listed as they are, not matched. The comparison shows which types
#' the metrics based on OpenAlex miss: mostly those without DOI.
#'
#' Per type the number of references (`n`) and their share (`pc`). In "All
#' Assessments" a reference cited in several assessments counts once (Zotero: items
#' with the same DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `type`, `n`, `pc`
#' - `items`: one row per reference (`group`, `source`, `id`, `type`)
met_bib_types <- function(
  data
) {
  z <- data$zotero
  w <- data$works
  items <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id, type = z$Item.Type),
    tibble::tibble(group = w$group, id = w$id, type = dplyr::coalesce(w$type, "unknown")),
    data$groups
  )

  summary <- items |>
    dplyr::count(group, source, type, name = "n") |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = c(group, source)) |>
    dplyr::arrange(group, source, dplyr::desc(n))

  list(summary = summary, items = items)
}

#' Figure: the 15 most frequent types, one panel per group
#'
#' @param order Types per panel or the same in all, see `top_bars()`.
plot_met_bib_types <- function(
  result,
  order = bar_orders
) {
  order <- match.arg(order)
  d <- top_bars(result$summary, "type", "pc", n = 15, order = order)
  p <- ggplot2::ggplot(d, ggplot2::aes(pc, y, text = paste0(group, "<br>", type, ": ", round(pc, 1), " % (", n, " references)"))) +
    ggplot2::geom_col() +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = "% of references")
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
