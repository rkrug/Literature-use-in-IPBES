#' Theses
#'
#' Theses cited (Zotero item type `thesis`), their level, and whether they
#' were written by an author of the assessment.
#'
#' - `level`: from the Zotero field "Type", checked in this order: `MSc` if it
#'   mentions master, MSc, MA, MPhil, magister, diploma, mestrado, maestría or
#'   mémoire; `PhD` if it mentions PhD, doctor/doctoral, doutor/doutorado,
#'   doctorado, Dr. or dissertation (so "Master dissertation" and "Dissertação
#'   de Mestrado" are MSc, "Dissertation" alone is PhD); `BSc` if it mentions
#'   bachelor, BSc, honours or licenciatura; otherwise `unknown` (field empty or
#'   not recognised; listed in `items` for review).
#' - `assessment_author`: the thesis author has the same last name and first
#'   initial (ignoring case, accents and punctuation) as an author of the
#'   assessment in the IPBES Linked Open Data (any role, any chapter). `NA` for
#'   groups without LOD. Name matches can be wrong for common names; the
#'   matched person is listed in `matched` for review.
#'
#' Per group: number of items, theses, their share, and theses per level and by
#' assessment authors. "All IPBES" adds up the groups (items cannot be matched
#' across groups without DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `lod`).
#'
#' @return A list with
#' - `summary`: `group`, `items`, `theses`, `pc`, `PhD`, `MSc`, `BSc`,
#'   `unknown`, `by_assessment_author`
#' - `items`: one row per thesis (`group`, `key`, `year`, `author`, `title`,
#'   `type_field`, `level`, `assessment_author`, `matched`)
met_bib_theses <- function(
  data
) {
  z <- data$zotero
  level <- function(type) {
    t <- tolower(iconv(type, to = "ASCII//TRANSLIT"))
    dplyr::case_when(
      grepl("master|m\\.? ?sc|\\bm\\.?a\\b|mphil|magister|diplom|mestrado|maestr|memoire", t) ~ "MSc",
      grepl("ph\\.? ?d|doctor|doutor|\\bdr\\b|dissertation", t) ~ "PhD",
      grepl("bachelor|b\\.? ?sc|honours|honors|licenciatura", t) ~ "BSc",
      TRUE ~ "unknown"
    )
  }
  norm <- function(x) gsub("[^a-z]", "", tolower(iconv(x, to = "ASCII//TRANSLIT")))

  # thesis author: first author in Zotero's "Last, First; ..." format
  first_author <- sub(";.*$", "", z$Author)
  theses <- tibble::tibble(
    group = z$group,
    key = z$Key,
    year = suppressWarnings(as.integer(z$Publication.Year)),
    author = first_author,
    title = z$Title,
    type_field = z$Type,
    level = level(z$Type),
    name = paste(norm(sub(",.*$", "", first_author)), substr(norm(sub("^[^,]*,?", "", first_author)), 1, 1))
  )[z$Item.Type == "thesis", ]

  # assessment authors from the LOD, per group
  a <- data$lod$authors |>
    dplyr::mutate(
      group = data$groups$group[match(group_id, data$groups$group_id)],
      name = paste(norm(last), substr(norm(first), 1, 1)),
      matched = paste(first, last)
    ) |>
    dplyr::distinct(group, name, matched)
  with_lod <- unique(a$group)

  items <- theses |>
    dplyr::left_join(
      dplyr::summarise(a, matched = paste(unique(matched), collapse = "; "), .by = c(group, name)),
      by = c("group", "name")
    ) |>
    dplyr::mutate(
      assessment_author = dplyr::if_else(group %in% with_lod, !is.na(matched), NA)
    ) |>
    dplyr::select(-name) |>
    with_all(data$groups)

  totals <- with_all(dplyr::select(z, group), data$groups) |>
    dplyr::count(group, name = "items")

  summary <- items |>
    dplyr::summarise(
      theses = dplyr::n(),
      PhD = sum(level == "PhD"),
      MSc = sum(level == "MSc"),
      BSc = sum(level == "BSc"),
      unknown = sum(level == "unknown"),
      by_assessment_author = sum(assessment_author, na.rm = TRUE),
      .by = group
    ) |>
    dplyr::right_join(totals, by = "group") |>
    dplyr::mutate(
      dplyr::across(theses:by_assessment_author, ~ dplyr::coalesce(.x, 0L)),
      pc = 100 * theses / items
    ) |>
    dplyr::relocate(group, items, theses, pc) |>
    dplyr::arrange(group)

  list(summary = summary, items = items)
}

#' Figure: theses per decade of publication and level, all IPBES
plot_met_bib_theses <- function(
  result
) {
  d <- result$items |>
    dplyr::filter(group == "All IPBES", !is.na(year)) |>
    dplyr::mutate(decade = 10 * (year %/% 10))
  ggplot2::ggplot(d, ggplot2::aes(decade, fill = level)) +
    ggplot2::geom_bar() +
    ggplot2::scale_fill_brewer(palette = "Set2") +
    ggplot2::labs(x = "Decade of publication", y = "Theses cited (All IPBES)", fill = "Level")
}
