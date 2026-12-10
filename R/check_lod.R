#' Inconsistencies in the LOD
#'
#' For internal use: differences between the LOD files of the assessments, and
#' problems in single files, to report to the LOD maintainers. A tab of the
#' local app only: not in the report, and not deployed (the target
#' `lod_checks` is not in the app's Posit file list).
#'
#' Checks:
#' - **No LOD:** an assessment counted in All Assessments has no LOD file.
#' - **Person without name:** no `foaf:firstName` / `foaf:lastName`; only the
#'   identifier gives the name.
#' - **Person identifier format:** how the identifiers are written
#'   (`Last__First`, `last_first`, `First_Last`, ...), one row per assessment.
#'   The same person has a different identifier in different assessments.
#' - **Person in several assessments with different identifiers:** matched by
#'   name (as in the metric on the authors).
#' - **Same name, several identifiers in one assessment.**
#' - **Role label:** the label in the role text differs from the usual one
#'   (case, `Chair` for `Co-chair`, spaces at the end).
#' - **Chapter format:** the chapter in the role text is not written
#'   `<report>-ch<n>` (e.g. `AFA18 ch5`, `BBA26 Ch5`), or a co-chair has a
#'   chapter (co-chairs have none, e.g. `Co-chair in SUA22-SPM`).
#' - **Role missing:** the assessment lists nobody in a role (e.g. no
#'   contributing authors).
#' - **Person without country.**
#' - **Zotero link with `//items/`:** written
#'   `http://zotero.org/groups/<id>//items/<key>`.
#' - **Reference not in the Zotero library:** the Zotero item the reference is
#'   linked to is not in the library (deleted or merged, or another library).
#' - **Zotero item not in the LOD:** an item of the library that no
#'   subchapter cites.
#' - **Subchapter identifier ends with a dot** (`AFA18-2.5.`).
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `lod`).
#'
#' @return A list with
#' - `summary`: `group`, `check`, `n` (rows in `items`; 0 where the check
#'   found nothing), `flag` (to fix or check: `n` above 0, for the identifier
#'   format above 1; red in the app). Not every flag is an error: a role can
#'   be missing because the assessment had nobody in it, a library can hold
#'   items the report does not cite, two people can have the same name.
#' - `items`: one row per finding: `group`, `check`, `detail`
check_lod <- function(
  data
) {
  g <- data$groups[
    data$groups$in_total |
      data$groups$group %in% lod_group(data$lod$authors$lod),
  ]
  a <- data$lod$authors
  r <- data$lod$references
  z <- data$zotero
  a$group <- lod_group(a$lod)
  r$group <- lod_group(r$lod)
  a$name <- expert_name(a)
  a$id <- expert_id(a$name)
  a$uri <- sub("^.*/", "", a$person)
  a$label <- sub(" in .*$", "", a$role_text)
  row <- function(group, check, detail) {
    tibble::tibble(group = group, check = check, detail = detail)
  }

  # identifier format of each person
  a$style <- dplyr::case_when(
    grepl("__", a$uri) ~ "Last__First",
    is.na(a$first) | is.na(a$last) ~ "First_Last (no name fields)",
    a$uri == tolower(a$uri) ~ "last_first (lower case)",
    TRUE ~ "Last_First"
  )
  styles <- dplyr::distinct(a, group, style, .keep_all = TRUE)

  # people in several assessments with different identifiers
  ids <- dplyr::distinct(a, group, id, name, uri)
  across <- ids |>
    dplyr::filter(
      dplyr::n_distinct(group) > 1 & dplyr::n_distinct(uri) > 1,
      .by = id
    ) |>
    dplyr::arrange(id, group) |>
    dplyr::mutate(
      all = paste(paste0(group, ": ", uri), collapse = ", "),
      .by = id
    )
  within <- ids |>
    dplyr::summarise(
      uris = paste(uri, collapse = ", "),
      n = dplyr::n(),
      name = name[1],
      .by = c(group, id)
    ) |>
    dplyr::filter(n > 1)

  usual <- c(
    cs = "Co-chair",
    cl = "Coordinating Lead Author",
    la = "Lead Author",
    ca = "Contributing Author",
    re = "Review Editor",
    fl = "Fellow"
  )
  labels <- dplyr::distinct(a[a$label != usual[a$role], ], group, role, label)
  # co-chairs have no chapter (`Co-chair in AFA18`), everyone else one
  chapter_ok <- ifelse(
    a$role == "cs",
    grepl(" in [A-Z0-9]+$", a$role_text),
    grepl("^[A-Z0-9]+-ch[0-9]+$", sub("^.* in ", "", a$role_text))
  )
  chapters <- a[!chapter_ok, ] |>
    dplyr::distinct(group, role_text)
  missing_roles <- tidyr::expand_grid(
    group = unique(a$group),
    role = names(usual)
  ) |>
    dplyr::anti_join(dplyr::distinct(a, group, role), by = c("group", "role"))
  no_country <- dplyr::distinct(
    a[is.na(a$country) | a$country == "", ],
    group,
    name
  )

  refs <- dplyr::distinct(r, group, ref, zotero, group_id, key)
  refs$library <- data$groups$group[match(refs$group_id, data$groups$group_id)]
  in_zotero <- paste(refs$library, refs$key) %in% paste(z$group, z$Key)
  cited <- paste(z$group, z$Key) %in% paste(refs$library, refs$key)
  dots <- dplyr::distinct(r[grepl("[.]$", r$subchapter), ], group, subchapter)

  items <- dplyr::bind_rows(
    row(setdiff(g$group, a$group), "No LOD", "no LOD file"),
    row(
      a$group[is.na(a$first) | is.na(a$last)],
      "Person without name",
      a$uri[is.na(a$first) | is.na(a$last)]
    ) |>
      dplyr::distinct(),
    row(
      styles$group,
      "Person identifier format",
      paste0(styles$style, " (e.g. ", styles$uri, ")")
    ),
    row(
      across$group,
      "Person in several assessments with different identifiers",
      paste0(across$name, ": ", across$all)
    ),
    row(
      within$group,
      "Same name, several identifiers in one assessment",
      paste0(within$name, ": ", within$uris)
    ),
    row(
      labels$group,
      "Role label",
      paste0(unname(usual[labels$role]), ": \"", labels$label, "\"")
    ),
    row(chapters$group, "Chapter format", chapters$role_text),
    row(missing_roles$group, "Role missing", unname(usual[missing_roles$role])),
    row(no_country$group, "Person without country", no_country$name),
    row(
      refs$group[grepl("//items/", refs$zotero)],
      "Zotero link with //items/",
      refs$zotero[grepl("//items/", refs$zotero)]
    ),
    row(
      refs$group[!in_zotero],
      "Reference not in the Zotero library",
      paste(refs$library[!in_zotero], refs$key[!in_zotero])
    ),
    row(
      z$group[!cited & z$group %in% r$group],
      "Zotero item not in the LOD",
      paste(z$Key, z$Title)[!cited & z$group %in% r$group]
    ),
    row(
      dots$group,
      "Subchapter identifier ends with a dot",
      sub("^.*/", "", dots$subchapter)
    )
  ) |>
    dplyr::mutate(
      group = factor(group, levels = g$group),
      check = factor(check, levels = unique(check))
    ) |>
    dplyr::arrange(group, check, detail)

  # to fix or check: any finding, except the identifier format, which is
  # listed once per format: there more than one (mixed formats)
  summary <- dplyr::count(items, group, check, .drop = FALSE) |>
    dplyr::mutate(flag = n > ifelse(check == "Person identifier format", 1, 0))

  list(summary = summary, items = items)
}

# Assessment (group name) of a LOD file: `AFA_v01.ttl` -> `AFA`
lod_group <- function(file) {
  sub("_.*$", "", file)
}
