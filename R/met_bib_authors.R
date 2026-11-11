#' Authors per reference
#'
#' Number of authors of each reference, from both sources:
#' - Zotero: the names in the field "Author" (separated by `;`). Entries
#'   abbreviated with "et al." are not counted (the number is not known), nor
#'   are items without author.
#' - OpenAlex: the number of authorships (OpenAlex lists at most 100 authors
#'   per work). Works without authorships are not counted.
#'
#' Per group and source: number of references with a known number of authors,
#' mean, median and maximum, the share with one author and with ten or more,
#' and the number not counted (`unknown`). In "All Assessments" a reference cited in
#' several assessments counts once (Zotero: items with the same DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `references`, `mean`, `median`, `max`,
#'   `pc_single`, `pc_10_or_more`, `unknown`
#' - `items`: one row per reference (`group`, `source`, `id`, `authors`; `NA`
#'   if not known)
met_bib_authors <- function(
  data
) {
  z <- data$zotero
  w <- data$works
  z_authors <- lengths(strsplit(z$Author, ";"))
  z_authors[trimws(z$Author) == "" | grepl("et al", z$Author, ignore.case = TRUE)] <- NA
  w_authors <- vapply(w$authorships, function(a) if (is.null(a)) 0L else nrow(a), 1L)
  w_authors[w_authors == 0] <- NA
  items <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id, authors = z_authors),
    tibble::tibble(group = w$group, id = w$id, authors = w_authors),
    data$groups
  )

  summary <- items |>
    dplyr::summarise(
      references = sum(!is.na(authors)),
      mean = mean(authors, na.rm = TRUE),
      median = stats::median(authors, na.rm = TRUE),
      max = max(authors, na.rm = TRUE),
      pc_single = 100 * mean(authors == 1, na.rm = TRUE),
      pc_10_or_more = 100 * mean(authors >= 10, na.rm = TRUE),
      unknown = sum(is.na(authors)),
      .by = c(group, source)
    ) |>
    dplyr::arrange(group, source)

  list(summary = summary, items = items)
}

#' Figure: share of references by number of authors (10 or more together),
#' one panel per group
plot_met_bib_authors <- function(
  result
) {
  d <- result$items |>
    dplyr::filter(!is.na(authors)) |>
    dplyr::mutate(authors = factor(pmin(authors, 10), levels = 1:10, labels = c(1:9, "10+"))) |>
    dplyr::count(group, authors) |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = group)
  ggplot2::ggplot(d, ggplot2::aes(authors, pc, text = paste0(group, "<br>", authors, " authors: ", round(pc, 1), " % (", n, ")"))) +
    ggplot2::geom_col() +
    ggplot2::facet_wrap(~group) +
    ggplot2::labs(x = "Number of authors", y = "% of references")
}
