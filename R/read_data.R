#' Read the Zotero CSV files of a group
#'
#' As `read_zotero()` in IPBES.LiteratureReport: all columns as strings, empty
#' fields as `""`.
#'
#' @param dir Directory with the Zotero CSV files of one group.
#'
#' @return A tibble with one row per Zotero item.
read_zotero <- function(
  dir
) {
  files <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
  cols <- names(arrow::read_csv_arrow(files[1], as_data_frame = FALSE))
  lapply(
    files,
    arrow::read_csv_arrow,
    col_names = cols,
    col_types = arrow::schema(stats::setNames(rep(list(arrow::string()), length(cols)), cols)),
    skip = 1,
    na = character()
  ) |>
    dplyr::bind_rows()
}

#' The groups of the analysis
#'
#' @param config The configuration (`input/config.yaml`).
#'
#' @return A tibble with `group` (name), `group_id`, `in_total` and `folder`
#'   (`IPBES_<name>_<id>`).
read_groups <- function(
  config
) {
  tibble::tibble(
    group = vapply(config$groups, `[[`, "", "name"),
    group_id = vapply(config$groups, function(g) as.character(g$id), ""),
    in_total = vapply(config$groups, `[[`, TRUE, "in_total")
  ) |>
    dplyr::mutate(folder = paste0("IPBES_", group, "_", group_id))
}

#' Zotero items of all groups
#'
#' Column names as in IPBES.LiteratureReport (`make.names()`: `Item Type` ->
#' `Item.Type`). Added: `group`, `doi` (valid DOI, lower case, from the DOI
#' field; where OpenAlex has the work under another DOI, that DOI, from the
#' DOI check of IPBES.LiteratureReport).
#'
#' @param groups From [read_groups()].
#' @param dir The snapshot directory.
#'
#' @return A tibble with one row per item and group.
read_zotero_all <- function(
  groups,
  dir = "input/snapshot"
) {
  lapply(seq_len(nrow(groups)), function(i) {
    z <- read_zotero(file.path(dir, "zotero_groups", groups$folder[i]))
    names(z) <- make.names(names(z), unique = TRUE)
    z$doi <- tolower(openalexPro::extract_doi(z$DOI, non_doi_value = NA_character_, what = "doi"))
    check <- file.path(dir, "doi_check", paste0(groups$folder[i], ".rds"))
    if (file.exists(check)) {
      alias <- readRDS(check)
      alias <- alias[alias$found %in% TRUE & alias$oa_doi != alias$doi, ]
      z$doi <- dplyr::coalesce(tolower(alias$oa_doi[match(z$doi, alias$doi)]), z$doi)
    }
    dplyr::mutate(z, group = groups$group[i], .before = 1)
  }) |>
    dplyr::bind_rows()
}

#' OpenAlex works of all groups
#'
#' The works found in OpenAlex for the DOIs of each group, one row per work and
#' group, with the columns needed by the metrics. Nested columns
#' (`authorships`, `funders`, ...) stay list columns.
#'
#' @param groups From [read_groups()].
#' @param dir The snapshot directory.
#'
#' @return A tibble with `group`, `id`, `doi`, `year`, `type`, `oa_status`,
#'   `source_id`, `source`, `source_type`, `authorships`, `funders`.
read_works_all <- function(
  groups,
  dir = "input/snapshot"
) {
  lapply(seq_len(nrow(groups)), function(i) {
    w <- arrow::open_dataset(file.path(dir, "zotero_works", groups$folder[i])) |>
      dplyr::select(id, doi, publication_year, type, open_access, primary_location, authorships, funders) |>
      dplyr::collect()
    tibble::tibble(
      group = groups$group[i],
      id = w$id,
      doi = tolower(openalexPro::extract_doi(w$doi, non_doi_value = NA_character_, what = "doi")),
      year = as.integer(w$publication_year),
      type = w$type,
      oa_status = w$open_access$oa_status,
      source_id = w$primary_location$source$id,
      source = w$primary_location$source$display_name,
      source_type = w$primary_location$source$type,
      authorships = w$authorships,
      funders = w$funders
    ) |>
      dplyr::distinct(id, .keep_all = TRUE)
  }) |>
    dplyr::bind_rows()
}

#' Add "All IPBES" to per-group rows
#'
#' Appends the rows of all groups with `in_total` (config) as group
#' `All IPBES`. With `id`, rows with the same id (e.g. the same OpenAlex work
#' cited in several assessments) are counted once.
#'
#' @param x Rows with a column `group`.
#' @param groups From [read_groups()].
#' @param id Optional: column identifying the same record across groups.
#'
#' @return `x` with the `All IPBES` rows added; `group` is a factor in config
#'   order, `All IPBES` last.
with_all <- function(
  x,
  groups,
  id = NULL
) {
  all <- x[x$group %in% groups$group[groups$in_total], ]
  if (!is.null(id)) {
    all <- dplyr::distinct(all, dplyr::across(dplyr::all_of(id)), .keep_all = TRUE)
  }
  all$group <- "All IPBES"
  x <- dplyr::bind_rows(x, all)
  x$group <- factor(x$group, levels = c(groups$group, "All IPBES"))
  x
}
