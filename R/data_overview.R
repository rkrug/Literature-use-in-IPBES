#' Overview of the data
#'
#' The references of each assessment come from three sources:
#' - **Zotero**: the library (Zotero group) of the assessment, exported by
#'   IPBES.LiteratureReport. Only references are used: Zotero child items (PDF
#'   annotations, notes and attachments stored under a reference) are left out
#'   of all counts and metrics.
#' - **OpenAlex**: the works OpenAlex has for the DOIs of the Zotero items.
#'   Items without DOI (most grey literature, many books and reports) are not
#'   in OpenAlex here, so metrics based on OpenAlex describe only that part of
#'   the references.
#' - **IPBES Linked Open Data (LOD)**: the references cited in each subchapter
#'   of the assessment report, linked to the Zotero items. Not all assessments
#'   have LOD.
#'
#' "All Assessments" combines the assessments; left out are the groups with
#' `in_total: false` in the configuration: the ILK library (which collects ILK
#' references of several assessments), the workshop reports (PAND, IPCC) and
#' the Nature Futures Framework (NFF), which is not an assessment.
#' A reference with a DOI cited in several
#' assessments counts once; references without DOI cannot be matched across
#' libraries and count per assessment. The LOD references are added up.
#'
#' **Duplicates.** For one assessment, `references` counts every Zotero item,
#' also items with the same DOI as another item of the library (the same work
#' entered twice). The Zotero side of the metrics counts them in the same way.
#' For All Assessments, a DOI counts once, also when one library holds it
#' twice. The OpenAlex side has one work per DOI and assessment, so there each
#' work counts once.
#'
#' Columns:
#' - `references`: Zotero items (references of the assessment); for All
#'   Assessments the distinct references (by DOI where there is one);
#' - `duplicates`: of these, items whose DOI is also in another item of the
#'   library; for All Assessments the items left out because their DOI is
#'   already counted (in the same or another library);
#' - `in_lod`, `pc_lod`: references in the LOD (empty without LOD), and their
#'   number as share of the Zotero references. It can be above 100 %: the LOD
#'   lists all references of the report, also some that are not (or no longer)
#'   in the Zotero library;
#' - `in_openalex`, `pc_openalex`: works found in OpenAlex, and their share of
#'   the Zotero references;
#' - `with_doi`, `pc_doi`: Zotero references with a valid DOI, and their share;
#' - `zotero_downloaded`: date of the Zotero export.
#'
#' @param data The data of the pipeline (`groups`, `zotero`, `works`, `lod`).
#' @param snapshot The snapshot manifest (download dates).
#'
#' @return A tibble with one row per group and All Assessments.
# One sentence naming the groups left out of All Assessments (app and report).
excluded_text <- function(groups) {
  x <- groups[!groups$in_total, ]
  paste0(
    "**All Assessments** combines the assessments, without: ",
    paste0(x$group, " (", x$title, ")", collapse = "; "), "."
  )
}

data_overview <- function(
  data,
  snapshot
) {
  g <- data$groups
  z <- dplyr::select(data$zotero, group, item_id, doi)
  zotero <- with_all(z, g, id = "item_id") |>
    dplyr::summarise(
      references = dplyr::n(),
      duplicates = sum(duplicated(item_id)),
      with_doi = sum(!is.na(doi)),
      .by = group
    )
  # All Assessments: items of the included libraries not counted
  zotero$duplicates[zotero$group == "All Assessments"] <-
    sum(z$group %in% g$group[g$in_total]) - zotero$references[zotero$group == "All Assessments"]
  works <- with_all(dplyr::select(data$works, group, id), g, id = "id") |>
    dplyr::count(group, name = "in_openalex")
  lod <- data$lod$references |>
    dplyr::mutate(group = g$group[match(group_id, g$group_id)]) |>
    dplyr::filter(!is.na(group)) |>
    dplyr::distinct(group, key) |>
    with_all(g) |>
    dplyr::count(group, name = "in_lod")
  downloaded <- vapply(g$group, function(x) snapshot$groups[[x]]$zotero_downloaded, "")

  zotero |>
    dplyr::left_join(works, by = "group") |>
    dplyr::left_join(lod, by = "group") |>
    dplyr::mutate(
      pc_doi = 100 * with_doi / references,
      pc_lod = 100 * in_lod / references,
      pc_openalex = 100 * in_openalex / references,
      zotero_downloaded = c(downloaded, NA)[match(group, c(g$group, "All Assessments"))]
    ) |>
    dplyr::select(
      group, references, duplicates, in_lod, pc_lod, in_openalex, pc_openalex, with_doi, pc_doi,
      zotero_downloaded
    ) |>
    dplyr::arrange(group)
}
