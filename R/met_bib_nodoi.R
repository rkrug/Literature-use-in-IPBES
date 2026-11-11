#' Items without DOI and grey literature
#'
#' Zotero items without a valid DOI, by item type. Item types counted as grey
#' literature (as in IPBES.LiteratureReport): report, thesis, web page,
#' document, presentation, manuscript, blog post, preprint, and here also
#' newspaper article, magazine article, film, podcast, interview, radio and TV
#' broadcast, and statute. Policy documents and ILK sources are not a Zotero
#' item type; they will be identified by a classifier later.
#'
#' Per group: number of items, items without DOI and their share (`pc`); per
#' item type the number without DOI and whether it is grey literature. "All
#' Assessments" adds up the groups (items without DOI cannot be matched across
#' groups).
#'
#' @param data The data of the pipeline (`groups`, `zotero`).
#'
#' @return A list with
#' - `summary`: `group`, `items`, `without_doi`, `pc`, `grey`, `pc_grey`
#'   (grey literature among the items without DOI)
#' - `by_type`: `group`, `type`, `grey`, `without_doi`, `pc`
#' - `items`: one row per item without DOI (`group`, `key`, `type`, `grey`,
#'   `year`, `title`)
met_bib_nodoi <- function(
  data
) {
  grey <- c(
    "report", "thesis", "webpage", "document", "presentation", "manuscript",
    "blogPost", "preprint", "newspaperArticle", "magazineArticle", "film",
    "podcast", "interview", "radioBroadcast", "tvBroadcast", "statute"
  )
  z <- data$zotero
  all <- tibble::tibble(
    group = z$group,
    key = z$Key,
    type = z$Item.Type,
    grey = z$Item.Type %in% grey,
    year = suppressWarnings(as.integer(z$Publication.Year)),
    title = z$Title,
    has_doi = !is.na(z$doi)
  ) |>
    with_all(data$groups)

  items <- dplyr::select(all[!all$has_doi, ], -has_doi)

  summary <- all |>
    dplyr::summarise(
      items = dplyr::n(),
      without_doi = sum(!has_doi),
      grey = sum(!has_doi & grey),
      .by = group
    ) |>
    dplyr::mutate(pc = 100 * without_doi / items, pc_grey = 100 * grey / without_doi, .after = without_doi) |>
    dplyr::relocate(pc_grey, .after = grey) |>
    dplyr::arrange(group)

  by_type <- items |>
    dplyr::count(group, type, grey, name = "without_doi") |>
    dplyr::mutate(pc = 100 * without_doi / sum(without_doi), .by = group) |>
    dplyr::arrange(group, dplyr::desc(without_doi))

  list(summary = summary, by_type = by_type, items = items)
}

#' Figure: share of items without DOI per group, grey literature or not
#'
#' @param sort Order of the groups: as selected, or by the share without DOI
#'   (the whole bar) or of grey literature without DOI, largest at the top.
plot_met_bib_nodoi <- function(
  result,
  sort = c("None" = "none", "Without DOI" = "nodoi", "Grey literature" = "grey")
) {
  sort <- match.arg(sort)
  d <- result$summary |>
    dplyr::mutate(other = pc * (1 - pc_grey / 100), grey = pc * pc_grey / 100) |>
    tidyr::pivot_longer(c(grey, other), names_to = "kind", values_to = "share") |>
    dplyr::mutate(kind = factor(kind, levels = c("grey", "other"), labels = c("grey literature", "other types"))) # grey at the left
  value <- switch(sort, none = NULL, nodoi = d$share, grey = d$share * (d$kind == "grey literature"))
  d$bar <- droplevels(bar_groups(d$group, value))
  d$text <- paste0(d$group, "<br>", d$kind, ": ", round(d$share, 1), " % of the items")
  ggplot2::ggplot(d, ggplot2::aes(bar, share, fill = kind, text = text)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
    highlight_all(d$bar, max(tapply(d$share, d$bar, sum), na.rm = TRUE)) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c("grey literature" = "grey55", "other types" = "#4A7FB0")) +
    ggplot2::labs(x = NULL, y = "% of items without DOI", fill = NULL)
}
