#' Citation counts
#'
#' Two views, chosen above the figure:
#' - References per assessment: the number of references in Zotero (items)
#'   and of the works found in OpenAlex for their DOIs.
#' - Citations received: how often the works found in OpenAlex are cited in
#'   the literature (`cited_by_count`, as of the snapshot date, so older works
#'   had more time to be cited), and their citation percentile among works of
#'   the same publication year and field (OpenAlex
#'   `citation_normalized_percentile`): the share in the top 10 % and the top
#'   1 %. Only OpenAlex has citation counts; the Zotero rows have only
#'   `references`.
#'
#' In "All Assessments" a reference cited in several assessments counts once
#' (Zotero: items with the same DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `references`, and for OpenAlex `uncited`,
#'   `pc_uncited`, `median`, `mean`, `q90` (90th percentile), `max`,
#'   `pc_top_10`, `pc_top_1`
#' - `items`: one row per OpenAlex work (`group`, `source`, `id`, `year`,
#'   `title`, `cited_by_count`, `percentile`, `top_10`, `top_1`)
met_bib_citations <- function(
  data
) {
  z <- data$zotero
  w <- data$works
  references <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id),
    tibble::tibble(group = w$group, id = w$id),
    data$groups
  ) |>
    dplyr::count(group, source, name = "references")

  items <- tibble::tibble(
    group = w$group,
    source = "OpenAlex",
    id = w$id,
    year = w$year,
    title = w$title,
    cited_by_count = w$cited_by_count,
    percentile = w$percentile,
    top_10 = w$top_10,
    top_1 = w$top_1
  ) |>
    with_all(data$groups, id = "id")

  received <- items |>
    dplyr::summarise(
      uncited = sum(cited_by_count == 0, na.rm = TRUE),
      pc_uncited = 100 * mean(cited_by_count == 0, na.rm = TRUE),
      median = stats::median(cited_by_count, na.rm = TRUE),
      mean = mean(cited_by_count, na.rm = TRUE),
      q90 = stats::quantile(cited_by_count, 0.9, na.rm = TRUE, names = FALSE),
      max = max(cited_by_count, na.rm = TRUE),
      pc_top_10 = 100 * mean(top_10, na.rm = TRUE),
      pc_top_1 = 100 * mean(top_1, na.rm = TRUE),
      .by = c(group, source)
    )

  summary <- references |>
    dplyr::left_join(received, by = c("group", "source")) |>
    dplyr::arrange(group, source)

  list(summary = summary, items = items)
}

#' Figure: citations received (distribution per group) or number of
#' references per group
#'
#' @param view What to show.
plot_met_bib_citations <- function(
  result,
  view = c("Citations received" = "received", "References per assessment" = "references")
) {
  view <- match.arg(view)
  if (view == "references") {
    d <- result$summary
    return(
      ggplot2::ggplot(d, ggplot2::aes(references, factor(group, levels = rev(levels(group))), text = paste0(group, ": ", references, " references"))) +
        ggplot2::geom_col() +
        ggplot2::labs(y = NULL, x = "References")
    )
  }
  d <- dplyr::filter(result$items, !is.na(cited_by_count))
  ggplot2::ggplot(d, ggplot2::aes(cited_by_count + 1, factor(group, levels = rev(levels(group))))) +
    ggplot2::geom_boxplot() +
    ggplot2::scale_x_log10() +
    ggplot2::labs(y = NULL, x = "Citations received + 1 (log scale; OpenAlex only)")
}
