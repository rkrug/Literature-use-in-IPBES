#' Publication years
#'
#' Publication years of the references, from both sources: Zotero (the year of
#' the field "Date") and OpenAlex (`publication_year`). Years before 1500 or
#' after the year of the snapshot are treated as missing (typing errors).
#'
#' Per group and source: number of references with a year, median, quartiles,
#' the oldest, and the share published since 2000; per year the number and the
#' share of references. In "All Assessments" a reference cited in several assessments
#' counts once (Zotero: items with the same DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `references`, `median`, `q25`, `q75`,
#'   `oldest`, `pc_since_2000`
#' - `by_year`: `group`, `source`, `year`, `n`, `pc`
#' - `items`: one row per reference with a year (`group`, `source`, `id`,
#'   `year`)
met_bib_years <- function(
  data
) {
  z <- data$zotero
  w <- data$works
  items <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id, year = suppressWarnings(as.integer(z$Publication.Year))),
    tibble::tibble(group = w$group, id = w$id, year = w$year),
    data$groups
  ) |>
    dplyr::filter(year >= 1500, year <= as.integer(format(Sys.Date(), "%Y")))

  summary <- items |>
    dplyr::summarise(
      references = dplyr::n(),
      median = stats::median(year),
      q25 = stats::quantile(year, 0.25, names = FALSE),
      q75 = stats::quantile(year, 0.75, names = FALSE),
      oldest = min(year),
      pc_since_2000 = 100 * mean(year >= 2000),
      .by = c(group, source)
    ) |>
    dplyr::arrange(group, source)

  by_year <- items |>
    dplyr::count(group, source, year) |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = c(group, source)) |>
    dplyr::arrange(group, source, year)

  list(summary = summary, by_year = by_year, items = items)
}

#' Figure: share of references per publication year (since 1950), one panel
#' per group
plot_met_bib_years <- function(
  result
) {
  d <- dplyr::filter(result$by_year, year >= 1950)
  ggplot2::ggplot(d, ggplot2::aes(year, pc, text = paste0(group, "<br>", year, ": ", round(pc, 2), " % (", n, ")"))) +
    ggplot2::geom_col(width = 1) +
    ggplot2::facet_wrap(~group) +
    ggplot2::labs(x = "Publication year", y = "% of references")
}
