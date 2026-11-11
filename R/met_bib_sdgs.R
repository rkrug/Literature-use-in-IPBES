#' Sustainable Development Goals
#'
#' Sustainable Development Goals (SDGs) of the works found in OpenAlex, as
#' assigned by OpenAlex (a classifier on title and abstract; each SDG with a
#' score, up to five per work, most works have one or two). Two ways of
#' counting, chosen above the figure:
#' - `first`: only the SDG with the highest score of each work;
#' - `all`: every SDG assigned to a work (a work with three SDGs counts three
#'   times).
#'
#' Works without SDG count as `none`. Per SDG the number (`n`) and the share
#' (`pc`) of the works (`first`) or of the assignments plus works without SDG
#' (`all`). In "All Assessments" a work cited in several assessments counts
#' once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `counting`, `sdg` (1 to 17, `none`), `name`, `n`,
#'   `pc`
#' - `coverage`: `group`, `works`, `with_sdg`, `pc_with_sdg`, `mean_sdgs`
#'   (SDGs per work with SDG)
#' - `items`: one row per work and SDG (`group`, `id`, `rank` (1 = highest
#'   score), `sdg`, `name`, `score`); works without SDG have `sdg` `none`
met_bib_sdgs <- function(
  data
) {
  w <- data$works
  items <- tibble::tibble(group = w$group, id = w$id, sdgs = w$sdgs) |>
    tidyr::unnest(sdgs, keep_empty = TRUE, names_sep = "_") |>
    dplyr::mutate(rank = dplyr::row_number(), .by = c(group, id)) |>
    dplyr::transmute(
      group,
      id,
      rank,
      sdg = dplyr::coalesce(sub("^.*/", "", sdgs_id), "none"),
      name = dplyr::coalesce(sdgs_display_name, "no SDG"),
      score = sdgs_score
    ) |>
    with_all(data$groups, id = c("id", "rank"))

  count <- function(x) {
    x |>
      dplyr::count(group, sdg, name, name = "n") |>
      dplyr::mutate(pc = 100 * n / sum(n), .by = group)
  }
  summary <- dplyr::bind_rows(
    first = count(items[items$rank == 1, ]),
    all = count(items),
    .id = "counting"
  ) |>
    dplyr::relocate(group) |>
    dplyr::arrange(group, counting, match(sdg, c(1:17, "none")))

  coverage <- items |>
    dplyr::summarise(
      works = dplyr::n_distinct(id),
      with_sdg = dplyr::n_distinct(id[sdg != "none"]),
      mean_sdgs = sum(sdg != "none") / with_sdg,
      .by = group
    ) |>
    dplyr::mutate(pc_with_sdg = 100 * with_sdg / works, .after = with_sdg)

  list(summary = summary, coverage = coverage, items = items)
}

#' Short names of the SDGs, as choices of the SDG selector
sdg_choices <- I(c(
  "1 No poverty" = "1", "2 Zero hunger" = "2", "3 Health" = "3", "4 Education" = "4",
  "5 Gender equality" = "5", "6 Water" = "6", "7 Energy" = "7", "8 Work and growth" = "8",
  "9 Industry and innovation" = "9", "10 Inequalities" = "10", "11 Cities" = "11",
  "12 Consumption and production" = "12", "13 Climate" = "13", "14 Life below water" = "14",
  "15 Life on land" = "15", "16 Peace and justice" = "16", "17 Partnerships" = "17"
))

#' Figure: share of each SDG per group
#'
#' @param counting Only the first (highest score) or all SDGs of each work.
#' @param sort Order of the groups: as selected, or by the share with an SDG
#'   or of the selected SDGs, largest at the top.
#' @param sdgs The SDGs shown separately (numbers as text); the others are
#'   shown together as "other SDGs".
plot_met_bib_sdgs <- function(
  result,
  counting = c("First SDG" = "first", "All SDGs" = "all"),
  sort = c("None" = "none", "With an SDG" = "any", "Selected SDGs" = "selected"),
  sdgs = sdg_choices
) {
  counting <- match.arg(counting)
  sort <- match.arg(sort)
  sdgs <- intersect(as.character(1:17), unclass(sdgs))
  # official SDG colours; other SDGs dark grey, no SDG light grey at the right;
  # the selected SDGs at the left
  colours <- c(
    "1" = "#E5243B", "2" = "#DDA63A", "3" = "#4C9F38", "4" = "#C5192D", "5" = "#FF3A21",
    "6" = "#26BDE2", "7" = "#FCC30B", "8" = "#A21942", "9" = "#FD6925", "10" = "#DD1367",
    "11" = "#FD9D24", "12" = "#BF8B2E", "13" = "#3F7E44", "14" = "#0A97D9", "15" = "#56C02B",
    "16" = "#00689D", "17" = "#19486A", other = "#8C8C8C", none = "#D9D9D9"
  )
  names <- c(stats::setNames(names(sdg_choices), unclass(sdg_choices)), other = "other SDGs", none = "no SDG")
  d <- result$summary[result$summary$counting == counting, ]
  d <- d |>
    dplyr::mutate(sdg = dplyr::if_else(sdg %in% c(sdgs, "none"), sdg, "other")) |>
    dplyr::summarise(n = sum(n), pc = sum(pc), .by = c(group, sdg)) |>
    dplyr::mutate(code = sdg, sdg = factor(sdg, levels = c(sdgs, "other", "none"), labels = names[c(sdgs, "other", "none")]))
  value <- switch(
    sort,
    none = NULL,
    any = d$pc * (d$code != "none"),
    selected = d$pc * (d$code %in% sdgs)
  )
  d$bar <- droplevels(bar_groups(d$group, value))
  d$text <- paste0(d$group, "<br>", d$sdg, ": ", round(d$pc, 1), " % (", d$n, ")")
  ggplot2::ggplot(d, ggplot2::aes(bar, pc, fill = sdg, text = text)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
    highlight_all(d$bar) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = stats::setNames(colours[names(names)], names)) +
    ggplot2::labs(
      x = NULL,
      y = if (counting == "first") "% of works" else "% of SDG assignments (and works without SDG)",
      fill = "SDG"
    )
}
