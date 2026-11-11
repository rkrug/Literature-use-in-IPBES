#' Language
#'
#' Language of the references, from both sources:
#' - Zotero: the field "Language", filled for about a third of the items and
#'   written in many ways (`en`, `English`, `eng`, `en-US`, `anglais`, ...).
#'   It is reduced to the two-letter code (ISO 639-1): the part before `-`, `_`
#'   or ` (`, and the names and three-letter codes of the most frequent
#'   languages. Values with several languages or not recognised are `other`.
#' - OpenAlex: `language` (two-letter code, detected by OpenAlex from title and
#'   abstract).
#'
#' Per language the number of references (`n`) and their share of the
#' references with a language (`pc`); per group and source how many have a
#' language. In "All Assessments" a reference cited in several assessments counts
#' once (Zotero: items with the same DOI).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `source`, `language`, `n`, `pc`
#' - `coverage`: `group`, `source`, `references`, `with_language`, `pc`
#' - `items`: one row per reference (`group`, `source`, `id`, `language`,
#'   `language_field` (Zotero, as entered))
met_bib_language <- function(
  data
) {
  z <- data$zotero
  w <- data$works
  items <- both_sources(
    tibble::tibble(group = z$group, id = z$item_id, language = language_code(z$Language), language_field = z$Language),
    tibble::tibble(group = w$group, id = w$id, language = w$language),
    data$groups
  )

  summary <- items |>
    dplyr::filter(!is.na(language)) |>
    dplyr::count(group, source, language, name = "n") |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = c(group, source)) |>
    dplyr::arrange(group, source, dplyr::desc(n))

  coverage <- items |>
    dplyr::summarise(
      references = dplyr::n(),
      with_language = sum(!is.na(language)),
      .by = c(group, source)
    ) |>
    dplyr::mutate(pc = 100 * with_language / references) |>
    dplyr::arrange(group, source)

  list(summary = summary, coverage = coverage, items = items)
}

#' Two-letter language code of the Zotero field "Language"
#'
#' @param x Values of the field.
#'
#' @return ISO 639-1 code, `other`, or `NA` for empty values.
language_code <- function(
  x
) {
  names <- c(
    english = "en", eng = "en", anglais = "en", spanish = "es", "español" = "es", espanol = "es",
    spa = "es", sp = "es", castellano = "es", french = "fr", "français" = "fr", francais = "fr",
    fre = "fr", fra = "fr", portuguese = "pt", "português" = "pt", portugues = "pt", por = "pt",
    german = "de", deutsch = "de", ger = "de", deu = "de", italian = "it", italiano = "it",
    ita = "it", chinese = "zh", chi = "zh", zho = "zh", japanese = "ja", jpn = "ja", dutch = "nl",
    nld = "nl", dut = "nl", russian = "ru", rus = "ru"
  )
  x <- tolower(trimws(x))
  x <- sub("[-_ (.].*$", "", x)
  x <- dplyr::coalesce(unname(names[x]), x)
  x[x == ""] <- NA
  x[!is.na(x) & !grepl("^[a-z]{2}$", x)] <- "other"
  x
}

#' Figure: the 10 most frequent languages, one panel per group
#'
#' @param order Languages per panel or the same in all, see `top_bars()`.
plot_met_bib_language <- function(
  result,
  order = bar_orders
) {
  order <- match.arg(order)
  d <- top_bars(result$summary, "language", "pc", n = 10, order = order)
  p <- ggplot2::ggplot(d, ggplot2::aes(pc, y, text = paste0(group, "<br>", language, ": ", round(pc, 1), " % (", n, " references)"))) +
    ggplot2::geom_col() +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = "% of references with a language")
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
