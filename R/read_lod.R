#' Read the IPBES Linked Open Data of the snapshot
#'
#' Parses the TTL files in `input/snapshot/lod/` (IPBES ontology) into two
#' tables.
#'
#' - `references`: one row per reference and subchapter citing it. A
#'   reference is the Zotero item it is the same as
#'   (`owl:sameAs <http://zotero.org/groups/<group_id>/items/<key>>`). The LOD
#'   records in which subchapters a reference is cited, not how often within
#'   one subchapter. `zotero` is the link as written in the LOD, `group_id`
#'   and `key` are taken from it.
#' - `authors`: one row per person, role and chapter. Roles are coded in the
#'   LOD as `cl` (coordinating lead author), `la` (lead author), `ca`
#'   (contributing author), `fl` (fellow), `re` (review editor) and `cs`
#'   (co-chair). `country` is the country name(s), `;`-separated.
#'
#' `group_id` of the authors is the Zotero group most of the report's
#' references belong to.
#'
#' @param files The TTL files.
#'
#' @return A list with the tibbles `references` and `authors`.
read_lod <- function(
  files
) {
  ipbes <- "http://ontology.ipbes.net/report" # the LOD's ipbes: prefix (no trailing /)
  out <- lapply(files, function(f) {
    rdf <- rdflib::rdf_parse(f, format = "turtle")
    # all triples at once, selected in R: SPARQL joins are very slow in redland
    all <- rdflib::rdf_query(rdf, "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")
    type_of <- all[all$p == "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", ]
    triples <- function(type) {
      all[all$s %in% type_of$s[type_of$o == type], ]
    }
    value <- function(t, p) t$o[t$p == p][match(unique(t$s), t$s[t$p == p])]

    r <- triples(paste0(ipbes, "Reference"))
    zot <- r[r$p == "http://www.w3.org/2002/07/owl#sameAs", c("s", "o")]
    sub <- r[r$p == paste0(ipbes, "SubChapter"), c("s", "o")]
    references <- tibble::tibble(
      lod = basename(f),
      ref = zot$s,
      zotero = zot$o,
      # some files have ".../groups/<id>//items/<key>"
      group_id = sub("^.*/groups/([0-9]+)/+items/.*$", "\\1", zot$o),
      key = sub("^.*/items/", "", zot$o)
    ) |>
      dplyr::left_join(
        dplyr::rename(sub, ref = s, subchapter = o),
        by = "ref",
        relationship = "one-to-many"
      ) |>
      dplyr::mutate(
        report = sub("^.*/", "", value(r, paste0(ipbes, "Report"))[match(ref, unique(r$s))])
      )

    p <- triples("http://xmlns.com/foaf/0.1/Person")
    people <- unique(p$s)
    roles <- p[p$p %in% paste0(ipbes, c("cl", "la", "ca", "fl", "re", "cs")), ]
    authors <- tibble::tibble(
      lod = basename(f),
      person = roles$s,
      role = sub(ipbes, "", roles$p, fixed = TRUE),
      role_text = roles$o
    ) |>
      dplyr::mutate(
        first = value(p, "http://xmlns.com/foaf/0.1/firstName")[match(person, people)],
        last = value(p, "http://xmlns.com/foaf/0.1/lastName")[match(person, people)],
        country = value(p, paste0(ipbes, "country"))[match(person, people)],
        report = sub("^.*/", "", value(p, paste0(ipbes, "Report"))[match(person, people)])
      )

    list(references = references, authors = authors)
  })

  references <- dplyr::bind_rows(lapply(out, `[[`, "references"))
  authors <- dplyr::bind_rows(lapply(out, `[[`, "authors"))

  # Zotero group of each report: the one most of its references are in
  report_group <- references |>
    dplyr::distinct(report, ref, group_id) |>
    dplyr::count(report, group_id) |>
    dplyr::slice_max(n, by = report, with_ties = FALSE) |>
    dplyr::select(report, group_id)
  authors <- dplyr::left_join(authors, report_group, by = "report")

  list(references = references, authors = authors)
}
