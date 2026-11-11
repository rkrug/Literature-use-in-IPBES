#' Citations in the assessment
#'
#' How often a reference is cited in its assessment, from the IPBES Linked
#' Open Data (LOD): the number of subchapters citing it. The LOD records in
#' which subchapters a reference is cited, not how often within a subchapter,
#' so a reference cited three times in one subchapter counts as one.
#'
#' Only assessments with LOD, and only references the LOD links to a Zotero
#' item. Per group: number of references, mean, median and maximum number of
#' subchapters, and how many references are cited in 1, 2, 3, 4 and 5 or more
#' subchapters. "All Assessments" adds up the groups (a reference cited in two
#' assessments counts in each).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `lod`).
#'
#' @return A list with
#' - `summary`: `group`, `references`, `mean`, `median`, `max`, `n_1` ...
#'   `n_5_or_more`
#' - `items`: one row per reference (`group`, `key`, `type`, `year`, `title`,
#'   `subchapters`, `cited_in`)
met_use_citations <- function(
  data
) {
  z <- data$zotero
  items <- data$lod$references |>
    dplyr::mutate(group = data$groups$group[match(group_id, data$groups$group_id)]) |>
    dplyr::filter(!is.na(group)) |>
    dplyr::summarise(
      subchapters = dplyr::n_distinct(subchapter, na.rm = TRUE),
      cited_in = paste(sort(unique(sub("^.*/", "", stats::na.omit(subchapter)))), collapse = "; "),
      .by = c(group, key)
    )
  m <- match(paste(items$group, items$key), paste(z$group, z$Key))
  items <- items |>
    dplyr::mutate(
      type = z$Item.Type[m],
      year = suppressWarnings(as.integer(z$Publication.Year[m])),
      title = z$Title[m],
      .after = key
    ) |>
    with_all(data$groups)

  summary <- items |>
    dplyr::summarise(
      references = dplyr::n(),
      mean = mean(subchapters),
      median = stats::median(subchapters),
      max = max(subchapters),
      n_1 = sum(subchapters == 1),
      n_2 = sum(subchapters == 2),
      n_3 = sum(subchapters == 3),
      n_4 = sum(subchapters == 4),
      n_5_or_more = sum(subchapters >= 5),
      .by = group
    ) |>
    dplyr::arrange(group)

  list(summary = summary, items = items)
}

#' Figure: number of subchapters citing a reference, per group
#'
#' @param sort Order of the groups: as selected, or by the share of
#'   references cited in several subchapters (the coloured part of the bar),
#'   or by the mean number of subchapters, largest at the top.
plot_met_use_citations <- function(
  result,
  sort = c("None" = "none", "Cited in several subchapters" = "several", "Mean subchapters" = "mean")
) {
  sort <- match.arg(sort)
  d <- result$items |>
    dplyr::mutate(cited = pmin(subchapters, 5))
  value <- switch(sort, none = NULL, several = d$subchapters > 1, mean = d$subchapters)
  d$bar <- droplevels(bar_groups(d$group, value, mean))
  # shares per bar (for the mouse over), several subchapters at the left
  s <- d |>
    dplyr::mutate(cited = factor(cited, levels = 1:5, labels = c(1:4, "5+"))) |>
    dplyr::count(bar, group, cited) |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = bar)
  ggplot2::ggplot(s, ggplot2::aes(bar, pc, fill = cited, text = paste0(
    group, "<br>cited in ", cited, " subchapter", ifelse(cited == "1", "", "s"), ": ",
    round(pc, 1), " % (", n, ")"
  ))) +
    ggplot2::geom_col() +
    highlight_all(s$bar) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_brewer(palette = "Blues") +
    ggplot2::labs(x = NULL, y = "% of references", fill = "Subchapters")
}
