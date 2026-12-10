#' Authors of the assessments and their roles
#'
#' The experts who wrote each assessment, with their roles, from the IPBES
#' Linked Open Data (LOD): co-chairs, coordinating lead authors (CLA), lead
#' authors (LA), contributing authors (CA), fellows and review editors. Only
#' the assessments counted in All Assessments are used (`in_total` in the
#' configuration); not all of them have LOD (APA has none).
#'
#' The LOD of SUA and TCA lists no contributing authors, and that of SCM only
#' three: there the numbers are not comparable with the other assessments.
#'
#' A person is matched across assessments by name: the words of the name in
#' lower case, without accents or punctuation, in any order. The LOD's person
#' identifiers differ between assessments (`Arneth_Almut`, `arneth_almut`),
#' and PPA and SCM give no name fields, only the identifier with the first
#' name first (`Jane_Memmott`). Two people with the same name count as one;
#' the same person written differently (e.g. with and without a middle name)
#' counts as two.
#'
#' A person can have several roles in one assessment (e.g. in different
#' chapters): the tables list every role. Where one role is needed (Sankey),
#' the highest counts: co-chair, CLA, LA, review editor, CA, fellow.
#'
#' The figure shows, for the selected assessments:
#' - **Roles**: the people per role in each assessment. All Assessments counts
#'   a person once per role.
#' - **Overlap**: how many people the assessments share (Euler diagram for
#'   two to five, UpSet chart otherwise; All Assessments is not drawn).
#' - **Sankey**: the people in more than one of the selected assessments, with
#'   the assessments in order of time as columns and the roles as rows (the
#'   same in every column); each band links a person's role in one
#'   assessment to their role in their next one.
#'
#' @param data The data of the pipeline (`groups`, `lod`).
#'
#' @return A list with
#' - `summary`: `group`, `role`, `people`, `repeated` (of them, in more than
#'   one assessment), `pc` (share of `repeated`)
#' - `items`: one row per person, assessment and role: `group`, `id` (the
#'   words of the name, sorted), `name`, `country`, `role`, `chapters`
#' - `repeated`: one row per person in more than one assessment: `id`,
#'   `name`, `n` (assessments), `assessments`, `path` (role per assessment, in
#'   order of time)
met_use_experts <- function(
  data
) {
  g <- data$groups
  a <- data$lod$authors
  a$group <- g$group[match(a$group_id, g$group_id)]
  a <- a[a$group %in% g$group[g$in_total], ]
  a$name <- expert_name(a)
  a$id <- expert_id(a$name)
  a$chapter <- sub("^.*[ -]ch", "", a$role_text)

  items <- a |>
    dplyr::mutate(role = factor(expert_roles[role], levels = expert_roles)) |>
    dplyr::summarise(
      name = name[1],
      country = country[1],
      chapters = paste(sort(unique(chapter)), collapse = ", "),
      .by = c(group, id, role)
    ) |>
    with_all(g, id = c("id", "role")) |>
    dplyr::arrange(group, role, name)

  per_person <- dplyr::distinct(
    items[items$group != "All Assessments", ],
    id,
    group
  )
  n <- table(per_person$id)
  multi <- names(n)[n > 1]

  summary <- items |>
    dplyr::summarise(
      people = dplyr::n(),
      repeated = sum(id %in% multi),
      .by = c(group, role)
    ) |>
    dplyr::mutate(pc = 100 * repeated / people) |>
    dplyr::arrange(group, role)

  repeated <- expert_main_role(items[
    items$id %in% multi & items$group != "All Assessments",
  ]) |>
    dplyr::arrange(group) |>
    dplyr::summarise(
      name = name[1],
      n = dplyr::n(),
      assessments = paste(group, collapse = ", "),
      path = paste(paste(group, role), collapse = " → "),
      .by = id
    ) |>
    dplyr::arrange(dplyr::desc(n), name)

  list(summary = summary, items = items, repeated = repeated)
}

# LOD role codes and their labels, highest first
expert_roles <- c(
  cs = "Co-chair",
  cl = "CLA",
  la = "LA",
  re = "Review editor",
  ca = "CA",
  fl = "Fellow"
)

# Name of each LOD person: first and last name, or, where these are missing
# (PPA, SCM), the identifier (`Jane_Memmott`; elsewhere last name first,
# `Arneth_Almut`)
expert_name <- function(a) {
  ifelse(
    is.na(a$first) | is.na(a$last),
    gsub("_+", " ", sub("^.*/", "", a$person)),
    paste(a$first, a$last)
  )
}

# Key of a person: the words of the name in lower case, without accents,
# sorted (the same in either order)
expert_id <- function(name) {
  ascii <- tolower(iconv(name, "UTF-8", "ASCII//TRANSLIT", sub = ""))
  words <- strsplit(gsub("[^a-z]+", " ", ascii), " ")
  vapply(words, function(w) paste(sort(w[w != ""]), collapse = "_"), "")
}

# One row per person and assessment: the highest of their roles there
expert_main_role <- function(items) {
  items |>
    dplyr::arrange(role) |>
    dplyr::distinct(id, group, .keep_all = TRUE)
}

#' Figure: roles per assessment, overlap of the people, or their path over
#' time between the assessments (Sankey)
#'
#' @param view What to show.
#' @param roles The roles shown (check boxes in the app). A person with several
#'   roles in an assessment counts in the Sankey with the highest of these.
plot_met_use_experts <- function(
  result,
  view = c("Roles" = "roles", "Overlap" = "overlap", "Sankey" = "sankey"),
  roles = I(unname(expert_roles))
) {
  view <- match.arg(view)
  items <- result$items[result$items$role %in% roles, ]
  shiny::validate(shiny::need(nrow(items) > 0, "Select at least one role."))
  if (view == "roles") {
    d <- dplyr::count(items, group, role, name = "people")
    d$text <- paste0(d$group, ", ", d$role, ": ", d$people, " people")
    return(
      ggplot2::ggplot(
        d,
        ggplot2::aes(bar_groups(group), people, fill = role, text = text)
      ) +
        ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE)) +
        ggplot2::coord_flip() +
        ggplot2::labs(x = NULL, y = "People", fill = "Role")
    )
  }

  # the assessments only: All Assessments contains them all
  items <- droplevels(items[items$group != "All Assessments", ])
  if (view == "overlap") {
    return(plot_met_bib_overlap(list(items = items), unit = "people"))
  }
  expert_sankey(expert_main_role(items))
}
#' Sankey of the people in more than one assessment
#'
#' Columns: the assessments in order of time (factor levels of `group`).
#' Rows: the roles, at the same height in every column (from the top: fellow,
#' CA, LA, CLA, co-chair, review editor); where nodes would overlap, plotly
#' moves them apart. Bands: from a person's role in one assessment to their
#' role in their next one. The nodes can be moved with the mouse.
#'
#' @param items One row per person and assessment (`id`, `group`, `role`).
#'
#' @return A plotly figure.
expert_sankey <- function(
  items
) {
  rows <- c("Fellow", "CA", "LA", "CLA", "Co-chair", "Review editor")
  items <- items[items$id %in% items$id[duplicated(items$id)], ]
  steps <- items |>
    dplyr::arrange(id, group) |>
    dplyr::mutate(to_group = dplyr::lead(group), to_role = dplyr::lead(role), .by = id) |>
    dplyr::filter(!is.na(to_group)) |>
    dplyr::count(group, role, to_group, to_role)
  shiny::validate(shiny::need(nrow(steps) > 0, "No person is in more than one of the selected assessments."))

  # node size: the larger of the people leaving and arriving
  out <- dplyr::summarise(steps, n_out = sum(n), .by = c(group, role))
  inn <- dplyr::summarise(steps, n_in = sum(n), .by = c(to_group, to_role)) |>
    dplyr::rename(group = to_group, role = to_role)
  nodes <- dplyr::full_join(out, inn, by = c("group", "role")) |>
    dplyr::mutate(n = pmax(n_out, n_in, na.rm = TRUE), row = match(role, rows)) |>
    dplyr::arrange(group, row)
  cols <- levels(droplevels(nodes$group))
  # rows: as high as their largest node, centred in it, with gaps between
  band <- vapply(seq_along(rows), function(r) max(c(0, nodes$n[nodes$row == r])), 1)
  band <- band + 0.15 * max(band) * (band > 0)
  centre <- (cumsum(band) - band / 2) / sum(band)
  nodes$x <- (match(nodes$group, cols) - 1) / max(length(cols) - 1, 1) * 0.98 + 0.01
  nodes$y <- centre[nodes$row]
  key <- paste(nodes$group, nodes$role)

  colours <- stats::setNames(c("#7b3294", "#d7191c", "#fdae61", "#808080", "#2b83ba", "#1a9641"), expert_roles)
  rgba <- function(x, alpha) {
    v <- grDevices::col2rgb(x)
    sprintf("rgba(%d,%d,%d,%s)", v[1, ], v[2, ], v[3, ], alpha)
  }
  plotly::plot_ly(
    type = "sankey",
    arrangement = "snap",
    valueformat = "d",
    # the role on the node; the assessment as column header and on mouse over
    node = list(
      label = as.character(nodes$role),
      customdata = key,
      x = nodes$x,
      y = nodes$y,
      color = colours[as.character(nodes$role)],
      pad = 4,
      hovertemplate = "%{customdata}: %{value} people<extra></extra>"
    ),
    link = list(
      source = match(paste(steps$group, steps$role), key) - 1,
      target = match(paste(steps$to_group, steps$to_role), key) - 1,
      value = steps$n,
      color = rgba(colours[as.character(steps$role)], 0.4),
      hovertemplate = "%{source.customdata} → %{target.customdata}: %{value} people<extra></extra>"
    )
  ) |>
    plotly::layout(
      font = list(size = 10),
      margin = list(t = 50),
      annotations = lapply(seq_along(cols), function(i) {
        list(
          x = (i - 1) / max(length(cols) - 1, 1) * 0.98 + 0.01, y = 1.04,
          xref = "paper", yref = "paper", showarrow = FALSE,
          text = paste0("<b>", cols[i], "</b>")
        )
      })
    )
}
