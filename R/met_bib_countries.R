#' Author countries
#'
#' Countries of the affiliations of the authors of the works found in
#' OpenAlex, for two sets of authors, chosen above the figure:
#' - `all`: all authors. Every author and every affiliation count the same: an
#'   author with affiliations in two countries counts for both, a work with
#'   authors from five countries counts for all five.
#' - `corresponding`: only the corresponding authors, as marked by OpenAlex
#'   (usually one per work; about a fifth of the works have none marked and
#'   are left out). The corresponding author is usually the one who leads the
#'   study, so this shows where the cited research is led.
#'
#' Two counts per country:
#' - `works`: number of works with at least one (corresponding) author
#'   affiliated in the country, and `pc_works`, their share of all works with
#'   a (corresponding) author with a known country.
#' - `authorships`: number of author-country pairs (an author with affiliations
#'   in two countries gives two pairs).
#'
#' Countries are ISO 3166-1 alpha-2 codes, as given by OpenAlex. Works without
#' any country (no affiliation known) are counted separately. In "All
#' Assessments" a work cited in several assessments counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `authors` (`all`, `corresponding`), `country`,
#'   `works`, `pc_works`, `authorships`
#' - `items`: one row per work, author and country (`group`, `id`, `position`,
#'   `author`, `corresponding`, `country`); works without country have
#'   `country` `NA`
#' - `no_country`: per group the `works`, the `works_without_country` and the
#'   `works_with_corresponding` (a corresponding author with a country)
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
      corresponding = a$is_corresponding %in% TRUE,
      country = lapply(a$countries, function(x) if (length(x)) unique(x) else NA_character_)
    ) |>
      tidyr::unnest_longer(country)
  }) |>
    dplyr::bind_rows()
  items <- with_all(items, data$groups, id = c("id", "position", "country"))

  count <- function(x) {
    x <- dplyr::filter(x, !is.na(country))
    x |>
      dplyr::summarise(
        works = dplyr::n_distinct(id),
        authorships = dplyr::n(),
        .by = c(group, country)
      ) |>
      dplyr::left_join(dplyr::summarise(x, n = dplyr::n_distinct(id), .by = group), by = "group") |>
      dplyr::mutate(pc_works = 100 * works / n, .after = works) |>
      dplyr::select(-n)
  }
  summary <- dplyr::bind_rows(
    all = count(items),
    corresponding = count(items[items$corresponding %in% TRUE, ]),
    .id = "authors"
  ) |>
    dplyr::relocate(group) |>
    dplyr::arrange(group, authors, dplyr::desc(works))

  no_country <- items |>
    dplyr::summarise(
      none = all(is.na(country)),
      corresponding = any(corresponding %in% TRUE & !is.na(country)),
      .by = c(group, id)
    ) |>
    dplyr::summarise(
      works = dplyr::n(),
      works_without_country = sum(none),
      works_with_corresponding = sum(corresponding),
      .by = group
    )

  list(summary = summary, items = items, no_country = no_country)
}

#' Figure: the countries as a map, or the 20 most frequent as bars, one panel
#' per group
#'
#' @param authors All authors or only the corresponding authors.
#' @param view Map or bars.
#' @param order Bars: countries per panel or the same in all, see `top_bars()`.
plot_met_bib_countries <- function(
  result,
  authors = c("All authors" = "all", "Corresponding authors" = "corresponding"),
  view = c("Map" = "map", "Bars" = "bars"),
  order = bar_orders
) {
  authors <- match.arg(authors)
  view <- match.arg(view)
  order <- match.arg(order)
  d <- result$summary[result$summary$authors == authors, ]
  who <- if (authors == "all") "an author" else "a corresponding author"
  if (view == "map") {
    d$text <- paste0(round(d$pc_works, 1), " % (", d$works, " works)<br>", d$group)
    return(country_map(d, "pc_works", paste0("% of works with\n", who, "\nin the country")))
  }
  d <- top_bars(d, "country", "pc_works", order = order)
  p <- ggplot2::ggplot(d, ggplot2::aes(pc_works, y, text = paste0(group, "<br>", country, ": ", round(pc_works, 1), " % (", works, " works)"))) +
    ggplot2::geom_col() +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = paste0("% of works with ", who, " in the country"))
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
