#' Theses
#'
#' Theses cited, their level, and whether they were written by an author of
#' the assessment, from both sources:
#' - Zotero: items of type `thesis`;
#' - OpenAlex: works of type `dissertation` (OpenAlex has few theses: most
#'   have no DOI).
#'
#' - `level`: from the Zotero field "Type", checked in this order: `MSc` if it
#'   mentions master, MSc, MA, MPhil, magister, diploma, mestrado, maestría or
#'   mémoire; `PhD` if it mentions PhD, doctor/doctoral, doutor/doutorado,
#'   doctorado, Dr. or dissertation (so "Master dissertation" and "Dissertação
#'   de Mestrado" are MSc, "Dissertation" alone is PhD); `BSc` if it mentions
#'   bachelor, BSc, honours or licenciatura; otherwise `unknown` (field empty or
#'   not recognised; listed in `items` for review). OpenAlex has no level: all
#'   `unknown`.
#' - `assessment_author`: the thesis author (Zotero: first author; OpenAlex:
#'   first authorship) has the same last name and first initial (ignoring case,
#'   accents and punctuation) as an author of the assessment in the IPBES Linked
#'   Open Data (any role, any chapter). `NA` for groups without LOD. Name
#'   matches can be wrong for common names; the matched person is listed in
#'   `matched` for review.
#'
#' Per group and source: number of references (Zotero items, OpenAlex works),
#' theses, their share, and theses per level and by assessment authors. In "All
#' Assessments" a reference cited in several assessments counts once (Zotero: items
#' with the same DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`, `lod`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `items`, `theses`, `pc`, `PhD`, `MSc`,
#'   `BSc`, `unknown`, `by_assessment_author`
#' - `items`: one row per thesis (`group`, `source`, `id`, `year`, `author`,
#'   `title`, `type_field`, `level`, `assessment_author`, `matched`)
met_bib_theses <- function(
  data
) {
  z <- data$zotero
  w <- data$works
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
  name_key <- function(last, first) ifelse(is.na(last), NA, paste(norm(last), substr(norm(first), 1, 1)))

  # Zotero: first author in the format "Last, First; ..."
  zt <- z[z$Item.Type == "thesis", ]
  z_author <- sub(";.*$", "", zt$Author)
  # OpenAlex: first authorship, "First Last"
  wt <- w[w$type %in% "dissertation", ]
  w_author <- vapply(
    wt$authorships,
    function(a) if (is.null(a) || nrow(a) == 0) NA_character_ else a$author$display_name[1],
    ""
  )
  theses <- dplyr::bind_rows(
    Zotero = tibble::tibble(
      group = zt$group,
      id = zt$item_id,
      year = suppressWarnings(as.integer(zt$Publication.Year)),
      author = z_author,
      title = zt$Title,
      type_field = zt$Type,
      level = level(zt$Type),
      name = name_key(sub(",.*$", "", z_author), sub("^[^,]*,?", "", z_author))
    ),
    OpenAlex = tibble::tibble(
      group = wt$group,
      id = wt$id,
      year = wt$year,
      author = w_author,
      title = wt$title,
      type_field = NA_character_,
      level = "unknown",
      name = name_key(sub("^.* ", "", w_author), w_author)
    ),
    .id = "source"
  )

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
    dplyr::mutate(assessment_author = dplyr::if_else(group %in% with_lod, !is.na(matched), NA)) |>
    dplyr::select(-name) |>
    with_all(data$groups, id = c("source", "id")) |>
    dplyr::relocate(group, source)

  totals <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id),
    tibble::tibble(group = w$group, id = w$id),
    data$groups
  ) |>
    dplyr::count(group, source, name = "items")

  summary <- items |>
    dplyr::summarise(
      theses = dplyr::n(),
      PhD = sum(level == "PhD"),
      MSc = sum(level == "MSc"),
      BSc = sum(level == "BSc"),
      unknown = sum(level == "unknown"),
      by_assessment_author = sum(assessment_author, na.rm = TRUE),
      .by = c(group, source)
    ) |>
    dplyr::right_join(totals, by = c("group", "source")) |>
    dplyr::mutate(
      dplyr::across(theses:by_assessment_author, ~ dplyr::coalesce(.x, 0L)),
      pc = 100 * theses / items
    ) |>
    dplyr::relocate(group, source, items, theses, pc) |>
    dplyr::arrange(group, source)

  list(summary = summary, items = items)
}

#' Figure: theses per decade of publication and level, one panel per group
#'
plot_met_bib_theses <- function(
  result
) {
  d <- result$items |>
    dplyr::filter(!is.na(year)) |>
    dplyr::mutate(decade = 10 * (year %/% 10))
  ggplot2::ggplot(d, ggplot2::aes(decade, fill = level)) +
    ggplot2::geom_bar() +
    ggplot2::scale_fill_brewer(palette = "Set2") +
    ggplot2::facet_wrap(~group, scales = "free_y") +
    ggplot2::labs(x = "Decade of publication", y = "Theses cited", fill = "Level")
}
