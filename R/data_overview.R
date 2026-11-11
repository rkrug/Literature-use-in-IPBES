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
#' references of several assessments) and the workshop reports (PAND, IPCC).
#' A reference with a DOI cited in several
#' assessments counts once; references without DOI cannot be matched across
#' libraries and count per assessment. The LOD references are added up.
#'
#' Columns:
#' - `references`: Zotero items (references of the assessment);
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
data_overview <- function(
  data,
  snapshot
) {
  g <- data$groups
  zotero <- with_all(dplyr::select(data$zotero, group, item_id, doi), g, id = "item_id") |>
    dplyr::summarise(references = dplyr::n(), with_doi = sum(!is.na(doi)), .by = group)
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
      group, references, in_lod, pc_lod, in_openalex, pc_openalex, with_doi, pc_doi,
      zotero_downloaded
    ) |>
    dplyr::arrange(group)
}
