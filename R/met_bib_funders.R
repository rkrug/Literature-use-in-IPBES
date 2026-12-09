#' Funders
#'
#' Funders of the works found in OpenAlex, as recorded by OpenAlex (from the
#' acknowledgements and from Crossref; for many works none is recorded, see
#' "Funded works"). A work with several funders counts for each. Two views,
#' chosen above the figure:
#' - Top funders: per funder the number of works (`works`) and their share of
#'   the works with a funder (`pc`).
#' - Funder countries: per country the number of works with at least one
#'   funder from the country, and their share of the works with a funder. The
#'   country of a funder is looked up in OpenAlex when the snapshot is made;
#'   funders OpenAlex has no country for (or no longer knows) count as country
#'   unknown (`NA`).
#'
#' In "All Assessments" a work cited in several assessments counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`, `funders`).
#'
#' @return A list with
#' - `summary`: `group`, `funder`, `funder_id`, `country`, `works`, `pc`
#' - `countries`: `group`, `country`, `works`, `pc`
#' - `items`: one row per work and funder (`group`, `id`, `funder_id`,
#'   `funder`, `country`)
met_bib_funders <- function(
  data
) {
  w <- data$works
  items <- tibble::tibble(group = w$group, id = w$id, funders = w$funders) |>
    dplyr::mutate(funders = lapply(funders, function(x) if (NROW(x)) tibble::tibble(funder_id = x$id, funder = x$display_name))) |>
    tidyr::unnest(funders) |>
    dplyr::left_join(dplyr::select(data$funders, funder_id, country), by = "funder_id") |>
    with_all(data$groups, id = c("id", "funder_id"))
  # a name used by several funders (e.g. a university and its foundation):
  # the country added, so that each bar is one funder
  dup <- unique(items[c("funder_id", "funder")])
  dup <- dup$funder[duplicated(dup$funder)]
  items$funder <- ifelse(items$funder %in% dup, paste0(items$funder, " (", items$country, ")"), items$funder)

  funded <- dplyr::summarise(items, n = dplyr::n_distinct(id), .by = group)
  summary <- items |>
    dplyr::summarise(works = dplyr::n_distinct(id), .by = c(group, funder, funder_id, country)) |>
    dplyr::left_join(funded, by = "group") |>
    dplyr::mutate(pc = 100 * works / n) |>
    dplyr::select(-n) |>
    dplyr::arrange(group, dplyr::desc(works))
  countries <- items |>
    dplyr::summarise(works = dplyr::n_distinct(id), .by = c(group, country)) |>
    dplyr::left_join(funded, by = "group") |>
    dplyr::mutate(pc = 100 * works / n) |>
    dplyr::select(-n) |>
    dplyr::arrange(group, dplyr::desc(works))

  list(summary = summary, countries = countries, items = items)
}

#' Figure: the 20 most frequent funders (one panel per group), or the funder
#' countries as a map
#'
#' @param view Top funders or the map of funder countries.
#' @param order Bars: funders per panel or the same in all, see `top_bars()`.
plot_met_bib_funders <- function(
  result,
  view = c("Top funders" = "bars", "Funder countries" = "map"),
  order = bar_orders
) {
  view <- match.arg(view)
  order <- match.arg(order)
  if (view == "map") {
    d <- result$countries[!is.na(result$countries$country), ]
    d$text <- paste0(round(d$pc, 1), " % (", d$works, " works)<br>", d$group)
    return(country_map(d, "pc", "% of funded works\nwith a funder\nfrom the country"))
  }
  d <- top_bars(result$summary, "funder", "pc", order = order)
  p <- ggplot2::ggplot(d, ggplot2::aes(pc, y, text = paste0(group, "<br>", funder, " (", country, "): ", round(pc, 1), " % (", works, " works)"))) +
    ggplot2::geom_col() +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = "% of works with a funder")
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
