#' Funded works
#'
#' Share of the works found in OpenAlex with one funder, with several
#' funders, and with no funder recorded. "No funder" means only that OpenAlex
#' has none (it takes funders from the acknowledgements and from Crossref):
#' many of these works were funded, and older works and books have funders
#' recorded less often. Per category the number of works (`works`) and their
#' share (`pc`). In "All Assessments" a work cited in several assessments
#' counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `funding` (`one funder`, `several funders`,
#'   `no funder`), `works`, `pc`
#' - `items`: one row per work (`group`, `id`, `year`, `funders`: the number
#'   of funders)
met_bib_funded <- function(
  data
) {
  w <- data$works
  items <- tibble::tibble(group = w$group, id = w$id, year = w$year, funders = vapply(w$funders, NROW, 1L)) |>
    with_all(data$groups, id = "id")

  summary <- items |>
    dplyr::mutate(funding = dplyr::case_when(funders == 0 ~ "no funder", funders == 1 ~ "one funder", .default = "several funders")) |>
    dplyr::count(group, funding, name = "works") |>
    dplyr::mutate(pc = 100 * works / sum(works), .by = group)

  list(summary = summary, items = items)
}

#' Figure: share of works with one, several or no funder per group
#'
#' @param sort Order of the groups: as selected, or by the share with a
#'   funder, largest at the top.
plot_met_bib_funded <- function(
  result,
  sort = c("None" = "none", "With a funder" = "funded")
) {
  sort <- match.arg(sort)
  d <- result$summary |>
    dplyr::mutate(funding = factor(funding, levels = c("several funders", "one funder", "no funder")))
  value <- if (sort == "funded") d$pc * (d$funding != "no funder")
  d$bar <- droplevels(bar_groups(d$group, value))
  d$text <- paste0(d$group, "<br>", d$funding, ": ", round(d$pc, 1), " % (", d$works, " works)")
  ggplot2::ggplot(d, ggplot2::aes(bar, pc, fill = funding, text = text)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
    highlight_all(d$bar) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c("several funders" = "#1F6F8B", "one funder" = "#7FB8C9", "no funder" = "#D9D9D9")) +
    ggplot2::labs(x = NULL, y = "% of works", fill = "Funding")
}
