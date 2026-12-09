#' Field-weighted citation impact
#'
#' Field-weighted citation impact (FWCI) of the works found in OpenAlex: the
#' citations a work received, divided by the citations expected for works of
#' the same field, type and publication year. 1 is the world average, 2 twice
#' as many citations as expected. Unlike the raw counts in "Citation counts",
#' it compares old and new works and works from different fields fairly. Very
#' recent works have unstable values; works OpenAlex has no FWCI for are left
#' out (`with_fwci`).
#'
#' Per group the median, mean and 90th percentile (`q90`), and the share of
#' works above the world average (`pc_above_1`) and without any citation
#' (`pc_zero`). In "All Assessments" a work cited in several assessments counts
#' once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `works`, `with_fwci`, `median`, `mean`, `q90`,
#'   `pc_above_1`, `pc_zero`
#' - `items`: one row per work (`group`, `id`, `year`, `fwci`)
met_bib_fwci <- function(
  data
) {
  items <- data$works |>
    dplyr::select(group, id, year, fwci) |>
    with_all(data$groups, id = "id")

  summary <- items |>
    dplyr::summarise(
      works = dplyr::n(),
      with_fwci = sum(!is.na(fwci)),
      median = stats::median(fwci, na.rm = TRUE),
      mean = mean(fwci, na.rm = TRUE),
      q90 = stats::quantile(fwci, 0.9, na.rm = TRUE, names = FALSE),
      pc_above_1 = 100 * mean(fwci > 1, na.rm = TRUE),
      pc_zero = 100 * mean(fwci == 0, na.rm = TRUE),
      .by = group
    )

  list(summary = summary, items = items)
}

#' Figure: distribution of the FWCI per group, the world average (1) dashed
#'
#' @param sort Order of the groups: as selected, or by the median, largest at
#'   the top.
plot_met_bib_fwci <- function(
  result,
  sort = c("None" = "none", "Median" = "median")
) {
  sort <- match.arg(sort)
  d <- dplyr::filter(result$items, !is.na(fwci))
  d$bar <- droplevels(bar_groups(d$group, if (sort == "median") d$fwci, fun = stats::median))
  ggplot2::ggplot(d, ggplot2::aes(fwci, bar)) +
    ggplot2::geom_boxplot(outlier.size = 0.5) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "#C0392B") +
    ggplot2::scale_x_continuous(trans = "log1p", breaks = c(0, 1, 2, 5, 10, 25, 50, 100, 250, 500)) +
    ggplot2::labs(y = NULL, x = "FWCI (log scale; 1 = world average)")
}
