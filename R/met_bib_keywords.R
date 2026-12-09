#' Keywords
#'
#' Keywords OpenAlex assigns to the works found in OpenAlex (from title and
#' abstract, each with a score; usually up to ten per work, not the authors'
#' keywords). A work counts once for each of its keywords.
#'
#' Per keyword the number of works (`n`) and their share of the works with
#' keywords (`pc`). The figure shows the 30 keywords with the largest shares
#' (each assessment counting the same) for all assessments shown. In "All
#' Assessments" a work cited in several assessments counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `keyword`, `n`, `pc`
#' - `coverage`: `group`, `works`, `with_keywords`, `mean_keywords` (per work
#'   with keywords)
#' - `items`: one row per work and keyword (`group`, `id`, `keyword`,
#'   `score`); works without keywords have `keyword` `NA`
met_bib_keywords <- function(
  data
) {
  w <- data$works
  items <- tibble::tibble(group = w$group, id = w$id, keywords = w$keywords) |>
    tidyr::unnest(keywords, keep_empty = TRUE) |>
    dplyr::rename(keyword = display_name) |>
    with_all(data$groups, id = c("id", "keyword"))

  with_keywords <- items |>
    dplyr::filter(!is.na(keyword)) |>
    dplyr::summarise(all = dplyr::n_distinct(id), .by = group)
  summary <- items |>
    dplyr::filter(!is.na(keyword)) |>
    dplyr::count(group, keyword, name = "n") |>
    dplyr::left_join(with_keywords, by = "group") |>
    dplyr::mutate(pc = 100 * n / all) |>
    dplyr::select(-all) |>
    dplyr::arrange(group, dplyr::desc(n))

  coverage <- items |>
    dplyr::summarise(
      works = dplyr::n_distinct(id),
      with_keywords = dplyr::n_distinct(id[!is.na(keyword)]),
      mean_keywords = sum(!is.na(keyword)) / with_keywords,
      .by = group
    )

  # works without keywords: in coverage only (keeps the CSV small)
  list(summary = summary, coverage = coverage, items = items[!is.na(items$keyword), ])
}

#' Figure: heatmap of the 30 most frequent keywords (assessments across)
plot_met_bib_keywords <- function(
  result
) {
  d <- result$summary
  d$text <- paste0(d$group, "<br>", d$keyword, ": ", round(d$pc, 1), " % (", d$n, " works)")
  top_heatmap(d, "keyword", "pc", legend = "% of works")
}
