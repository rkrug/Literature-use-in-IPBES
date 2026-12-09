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
    col_types = arrow::schema(stats::setNames(
      rep(list(arrow::string()), length(cols)),
      cols
    )),
    skip = 1,
    na = character()
  ) |>
    dplyr::bind_rows()
}

#' The groups of the analysis
#'
#' @param config The configuration (`input/config.yaml`).
#'
#' @return A tibble with `group` (name), `group_id`, `in_total`, `title` (full
#'   name; the name if none) and `folder`
#'   (`IPBES_<name>_<id>`).
read_groups <- function(
  config
) {
  tibble::tibble(
    group = vapply(config$groups, `[[`, "", "name"),
    group_id = vapply(config$groups, function(g) as.character(g$id), ""),
    in_total = vapply(config$groups, `[[`, TRUE, "in_total"),
    title = vapply(
      config$groups,
      function(g) if (is.null(g$title)) g$name else g$title,
      ""
    )
  ) |>
    dplyr::mutate(folder = paste0("IPBES_", group, "_", group_id))
}

#' Zotero items of all groups
#'
#' Column names as in IPBES.LiteratureReport (`make.names()`: `Item Type` ->
#' `Item.Type`). Added: `group`, `doi` (valid DOI, lower case, from the DOI
#' field; where OpenAlex has the work under another DOI, that DOI, from the
#' DOI check of IPBES.LiteratureReport), and `item_id`: the DOI, or for items
#' without DOI `<group> <Key>`, so that an item with a DOI cited in several
#' assessments counts once in "All Assessments".
#'
#' Zotero child items (item types `annotation`, `note`, `attachment`: PDF
#' highlights and notes, without title or author) are not references and are
#' left out.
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
    z$doi <- tolower(openalexPro::extract_doi(
      z$DOI,
      non_doi_value = NA_character_,
      what = "doi"
    ))
    check <- file.path(dir, "doi_check", paste0(groups$folder[i], ".rds"))
    if (file.exists(check)) {
      alias <- readRDS(check)
      alias <- alias[alias$found %in% TRUE & alias$oa_doi != alias$doi, ]
      z$doi <- dplyr::coalesce(
        tolower(alias$oa_doi[match(z$doi, alias$doi)]),
        z$doi
      )
    }
    z <- z[!z$Item.Type %in% c("annotation", "note", "attachment"), ]
    dplyr::mutate(
      z,
      group = groups$group[i],
      item_id = dplyr::coalesce(doi, paste(groups$group[i], Key)),
      .before = 1
    )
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
#' @return A tibble with `group`, `id`, `doi`, `title`, `year`, `type`,
#'   `language`, `oa_status`, `source_id`, `source`, `source_type`,
#'   `cited_by_count`, `percentile` (citation percentile among works of the
#'   same year and field, 0-1), `top_1`, `top_10` (in the top 1 % / 10 %),
#'   `sdgs` (SDGs assigned by OpenAlex: `id`, `score`, `display_name`, highest
#'   score first), `fwci` (field-weighted citation impact), `domain`, `field`,
#'   `subfield`, `topic` (names of the primary topic and its parents),
#'   `keywords` (`display_name`, `score`), `authorships`, `funders`.
read_works_all <- function(
  groups,
  dir = "input/snapshot"
) {
  lapply(seq_len(nrow(groups)), function(i) {
    w <- arrow::open_dataset(file.path(
      dir,
      "zotero_works",
      groups$folder[i]
    )) |>
      dplyr::select(
        id,
        doi,
        title,
        publication_year,
        type,
        language,
        open_access,
        primary_location,
        cited_by_count,
        citation_normalized_percentile,
        sustainable_development_goals,
        fwci,
        primary_topic,
        keywords,
        authorships,
        funders
      ) |>
      dplyr::collect()
    tibble::tibble(
      group = groups$group[i],
      id = w$id,
      doi = tolower(openalexPro::extract_doi(
        w$doi,
        non_doi_value = NA_character_,
        what = "doi"
      )),
      title = w$title,
      year = as.integer(w$publication_year),
      type = w$type,
      language = w$language,
      oa_status = w$open_access$oa_status,
      source_id = w$primary_location$source$id,
      source = w$primary_location$source$display_name,
      source_type = w$primary_location$source$type,
      cited_by_count = as.integer(w$cited_by_count),
      percentile = w$citation_normalized_percentile$value,
      top_1 = w$citation_normalized_percentile$is_in_top_1_percent,
      top_10 = w$citation_normalized_percentile$is_in_top_10_percent,
      # same column order in all groups (the parquet files differ)
      sdgs = lapply(w$sustainable_development_goals, function(x) {
        if (is.null(x)) {
          NULL
        } else {
          tibble::as_tibble(x)[c("id", "score", "display_name")]
        }
      }),
      fwci = as.numeric(w$fwci),
      domain = w$primary_topic$domain$display_name,
      field = w$primary_topic$field$display_name,
      subfield = w$primary_topic$subfield$display_name,
      topic = w$primary_topic$display_name,
      keywords = lapply(w$keywords, function(x) {
        if (is.null(x)) {
          NULL
        } else {
          tibble::as_tibble(x)[c("display_name", "score")]
        }
      }),
      # only the fields the metrics use: newer OpenAlex data adds fields
      # (contributor_roles), which bind_rows() cannot combine with older groups
      authorships = lapply(w$authorships, function(x) {
        if (is.null(x)) {
          NULL
        } else {
          tibble::as_tibble(x)[c(
            "author",
            "institutions",
            "countries",
            "is_corresponding"
          )]
        }
      }),
      funders = w$funders
    ) |>
      dplyr::distinct(id, .keep_all = TRUE)
  }) |>
    dplyr::bind_rows()
}

#' Funders of the works, with their country
#'
#' Looked up in OpenAlex by `update_snapshot()` (the works give only the
#' funder's id and name). An older snapshot without the lookup gives an empty
#' table: funder countries are then unknown.
#'
#' @param dir The snapshot directory.
#'
#' @return A tibble with `funder_id`, `funder`, `country` (ISO 3166-1
#'   alpha-2).
read_funders <- function(
  dir = "input/snapshot"
) {
  file <- file.path(dir, "funders.csv")
  if (!file.exists(file)) {
    warning(
      "No funders.csv in the snapshot: run update_snapshot() for funder countries."
    )
    return(tibble::tibble(
      funder_id = character(),
      funder = character(),
      country = character()
    ))
  }
  utils::read.csv(file, colClasses = "character", na.strings = "") |>
    tibble::as_tibble()
}

#' Add "All Assessments" to per-group rows
#'
#' Appends the rows of all groups with `in_total` (config) as group
#' `All Assessments`. With `id`, rows with the same id (e.g. the same OpenAlex work
#' cited in several assessments) are counted once.
#'
#' @param x Rows with a column `group`.
#' @param groups From [read_groups()].
#' @param id Optional: column identifying the same record across groups.
#'
#' @return `x` with the `All Assessments` rows added; `group` is a factor in config
#'   order, `All Assessments` last.
with_all <- function(
  x,
  groups,
  id = NULL
) {
  all <- x[x$group %in% groups$group[groups$in_total], ]
  if (!is.null(id)) {
    all <- dplyr::distinct(
      all,
      dplyr::across(dplyr::all_of(id)),
      .keep_all = TRUE
    )
  }
  all$group <- "All Assessments"
  x <- dplyr::bind_rows(x, all)
  x$group <- factor(x$group, levels = c(groups$group, "All Assessments"))
  x
}

#' Rows of a metric from both sources, with "All Assessments"
#'
#' Binds the Zotero and the OpenAlex rows of a metric with a column `source`
#' (`Zotero`, `OpenAlex`) and adds "All Assessments" per source: rows with the same
#' `id` (Zotero: `item_id`, the DOI where there is one; OpenAlex: the work)
#' count once.
#'
#' @param zotero,openalex Rows with `group` and `id`.
#' @param groups From [read_groups()].
#'
#' @return The rows of both, with `source` first and the "All Assessments" rows.
both_sources <- function(
  zotero,
  openalex,
  groups
) {
  dplyr::bind_rows(Zotero = zotero, OpenAlex = openalex, .id = "source") |>
    with_all(groups, id = c("source", "id")) |>
    dplyr::relocate(group, source)
}
