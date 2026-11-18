#' Topics
#'
#' Research areas of the works found in OpenAlex: the primary topic OpenAlex
#' assigns to each work (a classifier on title, abstract, journal and
#' citations), at four levels, chosen above the figure: 4 domains, 26 fields,
#' about 250 subfields and about 4,500 topics. Each work has one primary
#' topic, so each work counts once per level. Note that OpenAlex puts
#' Environmental Science and Earth and Planetary Sciences in the domain
#' Physical Sciences, so most ecological work is there, not in Life Sciences.
#'
#' Per level and name the number of works (`n`) and their share of the works
#' with a topic (`pc`). The figure shows the 30 names with the largest shares
#' (each assessment counting the same) for all assessments shown, so that they
#' can be compared. In "All Assessments" a work cited in several assessments
#' counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `level` (`domain`, `field`, `subfield`, `topic`),
#'   `name`, `n`, `pc`
#' - `coverage`: `group`, `works`, `with_topic`
#' - `items`: one row per work (`group`, `id`, `domain`, `field`, `subfield`,
#'   `topic`)
met_bib_topics <- function(
  data
) {
  items <- data$works |>
    dplyr::select(group, id, domain, field, subfield, topic) |>
    with_all(data$groups, id = "id")

  summary <- items |>
    dplyr::filter(!is.na(topic)) |>
    tidyr::pivot_longer(c(domain, field, subfield, topic), names_to = "level", values_to = "name") |>
    dplyr::count(group, level, name, name = "n") |>
    dplyr::mutate(pc = 100 * n / sum(n), .by = c(group, level)) |>
    dplyr::arrange(group, match(level, c("domain", "field", "subfield", "topic")), dplyr::desc(n))

  coverage <- dplyr::summarise(items, works = dplyr::n(), with_topic = sum(!is.na(topic)), .by = group)

  list(summary = summary, coverage = coverage, items = items)
}

#' Figure: heatmap of the 30 most frequent names (assessments across)
#'
#' @param level Level of the topic classification.
plot_met_bib_topics <- function(
  result,
  level = c("Field" = "field", "Domain" = "domain", "Subfield" = "subfield", "Topic" = "topic")
) {
  level <- match.arg(level)
  d <- result$summary[result$summary$level == level, ]
  d$text <- paste0(d$group, "<br>", d$name, ": ", round(d$pc, 1), " % (", d$n, " works)")
  top_heatmap(d, "name", "pc", legend = "% of works")
}
