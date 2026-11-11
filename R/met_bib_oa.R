#' Open access
#'
#' Open access status of the works found in OpenAlex, as determined by
#' OpenAlex: `diamond`, `gold`, `hybrid`, `green`, `bronze` or `closed`. Per
#' status the number of works (`works`) and their share (`pc`). In
#' "All Assessments" a work cited in several assessments counts once.
#'
#' Not yet included: the baseline (status of all works in OpenAlex of the same
#' years).
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `oa_status`, `works`, `pc`
#' - `items`: one row per work (`group`, `id`, `year`, `oa_status`)
met_bib_oa <- function(
  data
) {
  items <- data$works |>
    dplyr::select(group, id, year, oa_status) |>
    with_all(data$groups, id = "id")

  summary <- items |>
    dplyr::count(group, oa_status, name = "works") |>
    dplyr::mutate(pc = 100 * works / sum(works), .by = group)

  list(summary = summary, items = items)
}

#' Figure: share of each open access status per group
#'
#' @param sort Order of the groups: as selected, or by the share of open
#'   access (all but closed) or of gold and diamond, largest at the top.
plot_met_bib_oa <- function(
  result,
  sort = c("None" = "none", "Open access" = "open", "Gold and diamond" = "gold")
) {
  sort <- match.arg(sort)
  levels <- c("diamond", "gold", "hybrid", "green", "bronze", "closed")
  d <- result$summary |>
    dplyr::mutate(oa_status = factor(oa_status, levels = levels))
  value <- switch(
    sort,
    none = NULL,
    open = d$pc * (!d$oa_status %in% c("closed", NA)),
    gold = d$pc * (d$oa_status %in% c("diamond", "gold"))
  )
  # colours as the names: open statuses from the left, closed (grey) at the right
  colours <- c(
    diamond = "#5BC0EB", gold = "#E8B500", hybrid = "#8E5EA2",
    green = "#2E9E44", bronze = "#A0522D", closed = "#BDBDBD"
  )
  d$bar <- droplevels(bar_groups(d$group, value))
  d$text <- paste0(d$group, "<br>", dplyr::coalesce(as.character(d$oa_status), "unknown"), ": ", round(d$pc, 1), " % (", d$works, " works)")
  ggplot2::ggplot(d, ggplot2::aes(bar, pc, fill = oa_status, text = text)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
    highlight_all(d$bar) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = colours, na.value = "grey90") +
    ggplot2::labs(x = NULL, y = "% of works", fill = "Status")
}
