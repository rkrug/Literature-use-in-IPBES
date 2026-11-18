#' Institution types
#'
#' Types of the institutions the authors of the works found in OpenAlex are
#' affiliated with, as classified by OpenAlex (from ROR): `education`
#' (universities), `facility` (research institutes), `government`,
#' `nonprofit`, `company`, `healthcare`, `archive`, `funder`, `other`. Each
#' institution counts once per work, however many of its authors it has.
#'
#' Per type:
#' - `n`: number of work-institution pairs, and `pc`, their share of all pairs
#'   (the figure; adds up to 100 %);
#' - `works`: number of works with at least one institution of the type, and
#'   `pc_works`, their share of the works with an institution.
#'
#' In "All Assessments" a work cited in several assessments counts once.
#'
#' @param data The data of the pipeline (`groups`, `works`).
#'
#' @return A list with
#' - `summary`: `group`, `type`, `n`, `pc`, `works`, `pc_works`
#' - `items`: one row per work and institution (`group`, `id`, `institution`,
#'   `name`, `type`, `country`)
met_bib_institution_types <- function(
  data
) {
  w <- data$works
  items <- lapply(seq_len(nrow(w)), function(i) {
    a <- w$authorships[[i]]
    inst <- if (NROW(a)) dplyr::bind_rows(lapply(a$institutions, function(x) if (NROW(x)) tibble::as_tibble(x)[c("id", "display_name", "type", "country_code")]))
    if (!NROW(inst)) {
      return(NULL)
    }
    tibble::tibble(
      group = w$group[i],
      id = w$id[i],
      institution = inst$id,
      name = inst$display_name,
      type = inst$type,
      country = inst$country_code
    ) |>
      dplyr::distinct(institution, .keep_all = TRUE)
  }) |>
    dplyr::bind_rows() |>
    with_all(data$groups, id = c("id", "institution"))

  summary <- items |>
    dplyr::summarise(n = dplyr::n(), works = dplyr::n_distinct(id), .by = c(group, type)) |>
    dplyr::left_join(dplyr::summarise(items, all = dplyr::n_distinct(id), .by = group), by = "group") |>
    dplyr::mutate(pc = 100 * n / sum(n), pc_works = 100 * works / all, .by = group) |>
    dplyr::select(group, type, n, pc, works, pc_works) |>
    dplyr::arrange(group, dplyr::desc(n))

  list(summary = summary, items = items)
}

#' Figure: share of each institution type per group
#'
#' @param sort Order of the groups: as selected, or by the share of a type,
#'   largest at the top.
plot_met_bib_institution_types <- function(
  result,
  sort = c("None" = "none", "Education" = "education", "Facility" = "facility", "Government" = "government", "Company" = "company")
) {
  sort <- match.arg(sort)
  colours <- c(
    education = "#1F6F8B", facility = "#7FB8C9", government = "#E8B500", nonprofit = "#2E9E44",
    company = "#C0392B", healthcare = "#8E5EA2", archive = "#A0522D", funder = "#5BC0EB", other = "#BDBDBD"
  )
  d <- result$summary |>
    dplyr::mutate(type = factor(dplyr::coalesce(type, "other"), levels = names(colours)))
  value <- if (sort != "none") d$pc * (d$type == sort)
  d$bar <- droplevels(bar_groups(d$group, value))
  d$text <- paste0(d$group, "<br>", d$type, ": ", round(d$pc, 1), " % (", d$works, " works, ", round(d$pc_works, 1), " %)")
  ggplot2::ggplot(d, ggplot2::aes(bar, pc, fill = type, text = text)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
    highlight_all(d$bar) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = colours) +
    ggplot2::labs(x = NULL, y = "% of work-institution pairs", fill = "Type")
}
