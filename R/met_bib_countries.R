#' Author countries
#'
#' Countries of the affiliations of all authors of the works found in
#' OpenAlex. Every author and every affiliation count the same: an author with
#' affiliations in two countries counts for both, a work with authors from five
#' countries counts for all five; first, last and corresponding authors are not
#' treated differently.
#'
#' Two counts per country:
#' - `works`: number of works with at least one author affiliated in the
#'   country, and `pc_works`, their share of all works with a country.
#' - `authorships`: number of author-country pairs (an author with affiliations
#'   in two countries gives two pairs).
#'
#' Countries are ISO 3166-1 alpha-2 codes, as given by OpenAlex. Works without
#' any country (no affiliation known) are counted separately. In "All Assessments" a
#' work cited in several assessments counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `country`, `works`, `pc_works`, `authorships`
#' - `items`: one row per work, author and country (`group`, `id`, `position`,
#'   `author`, `country`); works without country have `country` `NA`
met_bib_countries <- function(
  data
) {
  w <- data$works

  items <- lapply(seq_len(nrow(w)), function(i) {
    a <- w$authorships[[i]]
    if (is.null(a) || nrow(a) == 0) {
      return(tibble::tibble(group = w$group[i], id = w$id[i], country = NA_character_))
    }
    tibble::tibble(
      group = w$group[i],
      id = w$id[i],
      position = seq_len(nrow(a)),
      author = a$author$id,
      country = lapply(a$countries, function(x) if (length(x)) unique(x) else NA_character_)
    ) |>
      tidyr::unnest_longer(country)
  }) |>
    dplyr::bind_rows()
  items <- with_all(items, data$groups, id = c("id", "position", "country"))

  with_country <- items |>
    dplyr::filter(!is.na(country)) |>
    dplyr::summarise(n = dplyr::n_distinct(id), .by = group)

  summary <- items |>
    dplyr::filter(!is.na(country)) |>
    dplyr::summarise(
      works = dplyr::n_distinct(id),
      authorships = dplyr::n(),
      .by = c(group, country)
    ) |>
    dplyr::left_join(with_country, by = "group") |>
    dplyr::mutate(pc_works = 100 * works / n, .after = works) |>
    dplyr::select(-n) |>
    dplyr::arrange(group, dplyr::desc(works))

  no_country <- items |>
    dplyr::summarise(none = all(is.na(country)), .by = c(group, id)) |>
    dplyr::summarise(works_without_country = sum(none), works = dplyr::n(), .by = group)

  list(summary = summary, items = items, no_country = no_country)
}

#' Figure: the 20 most frequent countries, one panel per group
#'
#' @param order Countries per panel or the same in all, see `top_bars()`.
plot_met_bib_countries <- function(
  result,
  order = bar_orders
) {
  order <- match.arg(order)
  d <- result$summary |>
    top_bars("country", "pc_works", order = order)
  p <- ggplot2::ggplot(d, ggplot2::aes(pc_works, y, text = paste0(group, "<br>", country, ": ", round(pc_works, 1), " % (", works, " works)"))) +
    ggplot2::geom_col() +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = "% of works with an author in the country")
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
