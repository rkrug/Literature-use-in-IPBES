#' Citations in the assessment
#'
#' How often a reference is cited in its assessment, from the IPBES Linked
#' Open Data (LOD): the number of subchapters citing it. The LOD records in
#' which subchapters a reference is cited, not how often within a subchapter,
#' so a reference cited three times in one subchapter counts as one.
#'
#' The number of chapters citing a reference is also given: subchapters are
#' divided to different depths in different assessments (`PPA16-2` to
#' `GA119-4.2.4.1.4`), so the number of subchapters is higher where they are
#' finer, and the number of chapters compares better between assessments.
#'
#' Only assessments with LOD, and only references the LOD links to a Zotero
#' item. Per group: number of references, mean, median and maximum number of
#' subchapters, how many references are cited in 1, 2, 3, 4 and 5 or more
#' subchapters, the mean number of chapters and how many references are cited
#' in more than one chapter. "All Assessments" adds up the groups (a
#' reference cited in two assessments counts in each).
#'
#' The figure shows, for the selected assessments (by subchapters or
#' chapters):
#' - **Distribution**: the share of references cited in 1, 2, 3, 4 and 5 or
#'   more.
#' - **Most cited references**: the 20 references cited in the most
#'   subchapters (chapters) of the selected assessments.
#' - **Citations elsewhere**: the OpenAlex citation count of the references
#'   (works found for their DOI), by how often they are cited in the
#'   assessment: do the assessments use most the works science cites most?
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`, `lod`).
#'
#' @return A list with
#' - `summary`: `group`, `references`, `mean`, `median`, `max`, `n_1` ...
#'   `n_5_or_more`
#' - `items`: one row per reference (`group`, `key`, `author`, `type`,
#'   `year`, `title`, `subchapters`, `chapters`, `cited_in`,
#'   `cited_by_count`: OpenAlex citations of the work, empty without it)
met_use_citations <- function(
  data
) {
  z <- data$zotero
  items <- data$lod$references |>
    dplyr::mutate(group = data$groups$group[match(group_id, data$groups$group_id)]) |>
    dplyr::filter(!is.na(group)) |>
    dplyr::summarise(
      subchapters = dplyr::n_distinct(subchapter, na.rm = TRUE),
      # chapter: the subchapter up to its first number (`GA119-4.2.1` -> `GA119-4`)
      chapters = dplyr::n_distinct(sub("^([^-]+-[0-9A-Za-z]+).*$", "\\1", sub("^.*/", "", stats::na.omit(subchapter)))),
      cited_in = paste(sort(unique(sub("^.*/", "", stats::na.omit(subchapter)))), collapse = "; "),
      .by = c(group, key)
    )
  m <- match(paste(items$group, items$key), paste(z$group, z$Key))
  w <- data$works
  items <- items |>
    dplyr::mutate(
      author = z$Author[m],
      type = z$Item.Type[m],
      year = suppressWarnings(as.integer(z$Publication.Year[m])),
      title = z$Title[m],
      .after = key
    ) |>
    dplyr::mutate(cited_by_count = w$cited_by_count[match(paste(group, z$doi[m]), paste(w$group, w$doi))]) |>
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
      mean_chapters = mean(chapters),
      several_chapters = sum(chapters > 1),
      .by = group
    ) |>
    dplyr::arrange(group)

  list(summary = summary, items = items)
}

#' Figure: how often the references are cited in the assessment
#'
#' @param view Distribution per group, the most cited references, or their
#'   OpenAlex citations by how often they are cited in the assessment.
#' @param unit Count subchapters or chapters.
#' @param sort Distribution: order of the groups, as selected, by the share
#'   of references cited more than once (the coloured part of the bar), or by
#'   the mean, largest at the top.
plot_met_use_citations <- function(
  result,
  view = c("Distribution" = "distribution", "Most cited references" = "top", "Citations elsewhere" = "impact"),
  unit = c("Subchapters" = "subchapters", "Chapters" = "chapters"),
  sort = c("None" = "none", "Cited more than once" = "several", "Mean" = "mean")
) {
  view <- match.arg(view)
  unit <- match.arg(unit)
  sort <- match.arg(sort)
  d <- result$items
  d$count <- d[[unit]]
  one <- sub("s$", "", unit)

  if (view == "top") {
    # the assessments only: All Assessments repeats their references
    d <- d[d$group != "All Assessments", ]
    d <- utils::head(d[order(-d$count, -d$subchapters), ], 20)
    # references the LOD links to a Zotero item that is not in the library
    # have no author or title (see the LOD checks)
    found <- !is.na(d$title)
    d$label <- ifelse(
      found,
      paste0(sub(",.*$", "", d$author), " ", d$year, ": ", substr(d$title, 1, 40), ifelse(nchar(d$title) > 40, "…", "")),
      paste("Zotero item", d$key, "not in the library")
    )
    d$label <- paste0(d$label, " (", d$group, ")")
    # one bar per reference, also where two have the same label
    d$y <- factor(paste(d$group, d$key), levels = rev(paste(d$group, d$key)))
    d$text <- paste0(
      d$group, ": cited in ", d$count, " ", unit, "<br>",
      ifelse(found, paste0(d$author, " (", d$year, ")<br>", d$title), paste("Zotero item", d$key, "not in the library"))
    )
    return(
      ggplot2::ggplot(d, ggplot2::aes(count, y, fill = droplevels(group), text = text)) +
        ggplot2::geom_col() +
        ggplot2::scale_y_discrete(labels = stats::setNames(d$label, paste(d$group, d$key))) +
        ggplot2::labs(x = paste("Cited in ...", unit), y = NULL, fill = NULL)
    )
  }

  d$cited <- factor(pmin(d$count, 5), levels = 1:5, labels = c(1:4, "5+"))
  if (view == "impact") {
    d <- d[d$group != "All Assessments" & !is.na(d$cited_by_count), ]
    s <- d |>
      dplyr::summarise(
        references = dplyr::n(),
        median = stats::median(cited_by_count),
        q1 = stats::quantile(cited_by_count, 0.25),
        q3 = stats::quantile(cited_by_count, 0.75),
        .by = cited
      )
    s$text <- paste0(
      "cited in ", s$cited, " ", ifelse(s$cited == "1", one, unit), ": ", s$references, " references",
      "<br>OpenAlex citations: median ", s$median, " (quartiles ", s$q1, " to ", s$q3, ")"
    )
    return(
      ggplot2::ggplot(s, ggplot2::aes(cited, median, text = text)) +
        ggplot2::geom_linerange(ggplot2::aes(ymin = q1, ymax = q3), linewidth = 6, colour = "grey75") +
        ggplot2::geom_point(size = 3) +
        ggplot2::scale_y_log10() +
        ggplot2::labs(
          x = paste("Cited in the assessment in ...", unit),
          y = "OpenAlex citations (median and quartiles; log scale)"
        )
    )
  }

  value <- switch(sort, none = NULL, several = d$count > 1, mean = d$count)
  d$bar <- droplevels(bar_groups(d$group, value, mean))
  # shares per bar (for the mouse over), several at the left
  s <- d |>
    dplyr::count(bar, group, cited) |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = bar)
  ggplot2::ggplot(s, ggplot2::aes(bar, pc, fill = cited, text = paste0(
    group, "<br>cited in ", cited, " ", ifelse(cited == "1", one, unit), ": ",
    round(pc, 1), " % (", n, ")"
  ))) +
    ggplot2::geom_col() +
    highlight_all(s$bar) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_brewer(palette = "Blues") +
    ggplot2::labs(x = NULL, y = "% of references", fill = paste0(toupper(substr(unit, 1, 1)), substring(unit, 2)))
}
