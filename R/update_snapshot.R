#' Update the snapshot of the input data
#'
#' Replaces the data in `input/snapshot/` with the data of
#' IPBES.LiteratureReport and the IPBES Linked Open Data (LOD). Called by hand,
#' never by the pipeline, so that all results are based on one fixed set of
#' data. The next `targets::tar_make()` then recalculates everything.
#'
#' The data of IPBES.LiteratureReport come from
#' - `source = "local"`: `snapshot$report_output` (`output/` of a working copy,
#'   after its `tar_make()`), as it is;
#' - `source = "github"`: the release asset `snapshot_data.zip` of
#'   `snapshot$report_repo`: a zip of the folders `zotero_groups/`,
#'   `zotero_works/` and `doi_check/` of `output/`, made in the report
#'   repository with `cd output && zip -r snapshot_data.zip zotero_groups
#'   zotero_works doi_check` and attached to the release.
#'
#' Copied per group of `input/config.yaml`:
#' - `zotero_groups/IPBES_<name>_<id>/`: the Zotero CSV export,
#' - `zotero_works/IPBES_<name>_<id>/`: the OpenAlex works of the DOIs (the
#'   `parquet/` folder),
#' - `doi_check/IPBES_<name>_<id>.rds`: DOIs under which OpenAlex has a work
#'   (if there).
#'
#' Downloaded: all TTL files of `snapshot$lod_repo` outside `Archive/` into
#' `lod/`, at one commit.
#'
#' Written: `snapshot.json` with the date, the sources (commit, and release for
#' `"github"`, of the report repository; commit of the LOD), the openalexPro
#' version, the number of items and works per group, and the MD5 checksum of
#' every file.
#'
#' The assessments are those in the data (folders `IPBES_<name>_<id>`): the
#' `groups` of the configuration are updated first (see [merge_groups()]),
#' then the data of these groups are copied.
#'
#' The new snapshot is built next to the old one and replaces it only when it
#' is complete, so a failed update leaves the old snapshot as it was (the
#' configuration is already updated).
#'
#' @param config_file The configuration.
#' @param dir The snapshot directory.
#' @param source Where the data of IPBES.LiteratureReport come from: `"local"`
#'   or `"github"`.
#' @param rev Revision to take, as a named character vector with the elements
#'   `report` and/or `lod`: a release tag, another tag, a branch or a commit.
#'   `report` needs `source = "github"` and must point to a commit with a
#'   release; missing or `"latest"` means the latest release. Missing or
#'   `"latest"` `lod` means the current commit of the default branch. Example:
#'   `rev = c(report = "v0.5.0", lod = "v1.0")`.
#'
#' @return The path of `snapshot.json`, invisibly.
update_snapshot <- function(
  config_file = "input/config.yaml",
  dir = "input/snapshot",
  source = c("local", "github"),
  rev = c(report = NA, lod = NA)
) {
  source <- match.arg(source)
  config <- yaml::read_yaml(config_file)
  stopifnot(!is.null(names(rev)), all(names(rev) %in% c("report", "lod")))
  revs <- c(report = NA_character_, lod = NA_character_)
  revs[names(rev)] <- as.character(rev)
  revs[revs %in% "latest"] <- NA

  new <- paste0(dir, ".new")
  unlink(new, recursive = TRUE)
  if (!dir.create(new)) stop("Cannot create ", new)
  on.exit(unlink(new, recursive = TRUE))

  # IPBES.LiteratureReport
  if (source == "github") {
    repo <- config$snapshot$report_repo
    release <- github_release(repo, revs[["report"]])
    i <- match("snapshot_data.zip", release$assets$name) # assets is list() if none
    if (is.na(i)) {
      stop("Release ", release$tag_name, " of ", repo, " has no asset snapshot_data.zip.")
    }
    url <- release$assets$browser_download_url[i]
    zip <- tempfile(fileext = ".zip")
    src <- tempfile()
    on.exit(unlink(c(zip, src), recursive = TRUE), add = TRUE)
    message("Downloading snapshot_data.zip of ", repo, " ", release$tag_name, " (", round(release$assets$size[i] / 1e6), " MB) ...")
    utils::download.file(url, zip, mode = "wb", quiet = FALSE)
    message("Unzipping ...")
    utils::unzip(zip, exdir = src)
    report_repository <- list(
      source = "github",
      repository = repo,
      release = release$tag_name,
      commit = github_api(repo, paste0("commits/", release$tag_name))$sha,
      asset = url
    )
  } else {
    if (!is.na(revs[["report"]])) {
      stop(
        "rev[\"report\"] needs source = \"github\". For \"local\", check out the ",
        "revision in the working copy and run its tar_make()."
      )
    }
    src <- path.expand(config$snapshot$report_output)
    stopifnot(dir.exists(src))
    report_repository <- list(
      source = "local",
      path = config$snapshot$report_output,
      commit = system2("git", c("-C", shQuote(dirname(src)), "rev-parse", "HEAD"), stdout = TRUE)
    )
  }

  copy_dir <- function(from, to) {
    if (!dir.exists(from)) stop("Not found: ", from)
    dir.create(to, recursive = TRUE)
    file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE)
  }

  # the assessments are those in the data: the config is updated first
  assessments <- merge_groups(config$groups, list.files(file.path(src, "zotero_groups")), config$snapshot$exclude)
  write_groups(config_file, assessments)

  groups <- list()
  for (g in assessments) {
    message("Copying group ", g$name, " (", match(list(g), assessments), "/", length(assessments), ")")
    folder <- paste0("IPBES_", g$name, "_", g$id)
    copy_dir(file.path(src, "zotero_groups", folder), file.path(new, "zotero_groups", folder))
    copy_dir(file.path(src, "zotero_works", folder, "parquet"), file.path(new, "zotero_works", folder))
    check <- file.path(src, "doi_check", paste0(folder, ".rds"))
    if (file.exists(check)) {
      dir.create(file.path(new, "doi_check"), showWarnings = FALSE)
      file.copy(check, file.path(new, "doi_check"))
    }
    csv <- list.files(file.path(src, "zotero_groups", folder), "\\.csv$", full.names = TRUE)
    groups[[g$name]] <- list(
      # mtime of the files from a zip is the time they were zipped from
      zotero_downloaded = format(max(file.mtime(csv)), "%Y-%m-%d %H:%M:%S %Z"),
      items = nrow(read_zotero(file.path(new, "zotero_groups", folder))),
      works = nrow(arrow::open_dataset(file.path(new, "zotero_works", folder)))
    )
  }

  # funders: the works give only id and name; the country from OpenAlex
  message("Looking up the funders in OpenAlex ...")
  funders <- lookup_funders(file.path(new, "zotero_works"))
  utils::write.csv(funders, file.path(new, "funders.csv"), row.names = FALSE, na = "")

  # LOD: all TTL files at one commit
  lod_repo <- config$snapshot$lod_repo
  lod_commit <- github_api(lod_repo, paste0("commits/", if (is.na(revs[["lod"]])) "HEAD" else revs[["lod"]]))$sha
  tree <- github_api(lod_repo, paste0("git/trees/", lod_commit, "?recursive=1"))
  ttl <- tree$tree$path[grepl("\\.ttl$", tree$tree$path) & !startsWith(tree$tree$path, "Archive/")]
  dir.create(file.path(new, "lod"))
  for (p in ttl) {
    message("Downloading LOD ", basename(p), " (", match(p, ttl), "/", length(ttl), ")")
    url <- paste0("https://raw.githubusercontent.com/", lod_repo, "/", lod_commit, "/", utils::URLencode(p))
    utils::download.file(url, file.path(new, "lod", basename(p)), mode = "wb", quiet = TRUE)
  }

  files <- list.files(new, recursive = TRUE)
  manifest <- list(
    date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    report_repository = report_repository,
    lod = list(
      repository = lod_repo,
      rev = revs[["lod"]],
      commit = lod_commit,
      files = basename(ttl)
    ),
    openalexPro = as.character(utils::packageVersion("openalexPro")),
    funders = list(funders = nrow(funders), with_country = sum(!is.na(funders$country))),
    groups = groups,
    md5 = as.list(tools::md5sum(file.path(new, files)) |> stats::setNames(files))
  )
  message("Writing snapshot.json and replacing the snapshot")
  jsonlite::write_json(manifest, file.path(new, "snapshot.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")

  # complete: replace the old snapshot
  unlink(dir, recursive = TRUE)
  file.rename(new, dir)
  message("Done. Next: targets::tar_make()")
  invisible(file.path(dir, "snapshot.json"))
}

#' Country of the funders of the works
#'
#' The funders of all works in the snapshot, looked up in OpenAlex (with the
#' API key of openalexPro, `pro_api_key()`), as of the date of the snapshot.
#'
#' @param dir `zotero_works` of the new snapshot.
#'
#' @return A tibble with `funder_id`, `funder`, `country` (`NA` where OpenAlex
#'   has none).
lookup_funders <- function(
  dir
) {
  # per group: the parquet schemas differ between groups
  ids <- lapply(list.files(dir, full.names = TRUE), function(g) {
    f <- dplyr::collect(dplyr::select(arrow::open_dataset(g), funders))$funders
    unlist(lapply(f, function(x) x$id))
  })
  ids <- unique(unlist(ids))
  folder <- tempfile()
  on.exit(unlink(folder, recursive = TRUE))
  q <- openalexPro::pro_query("funders", id = sub("^.*/", "", ids), select = c("id", "display_name", "country_code"))
  f <- openalexPro::pro_fetch(q, project_folder = folder, progress = FALSE) |>
    arrow::open_dataset() |>
    dplyr::collect()
  missing <- setdiff(ids, f$id)
  if (length(missing)) warning(length(missing), " funders not found in OpenAlex.")
  # merged funders come back more than once
  tibble::tibble(funder_id = f$id, funder = f$display_name, country = f$country_code) |>
    dplyr::distinct(funder_id, .keep_all = TRUE) |>
    dplyr::arrange(funder_id)
}

#' Call the GitHub API
#'
#' Unauthenticated (60 calls per hour), enough for `update_snapshot()`.
#'
#' @param repo `owner/name`.
#' @param path Path after `repos/<repo>/`.
#'
#' @return The parsed JSON.
github_api <- function(
  repo,
  path
) {
  jsonlite::fromJSON(paste0("https://api.github.com/repos/", repo, "/", path))
}

#' The release of a repository at a revision
#'
#' @param repo `owner/name`.
#' @param rev A release tag, another tag, a branch or a commit; `NA` for the
#'   latest release.
#'
#' @return The release (GitHub API), with `tag_name` and `assets`.
github_release <- function(
  repo,
  rev
) {
  if (is.na(rev)) {
    return(github_api(repo, "releases/latest"))
  }
  sha <- github_api(repo, paste0("commits/", rev))$sha
  tags <- github_api(repo, "tags?per_page=100")
  releases <- github_api(repo, "releases?per_page=100")$tag_name
  tag <- intersect(c(rev, tags$name[tags$commit$sha == sha]), releases)
  if (!length(tag)) {
    stop("No release of ", repo, " at ", rev, " (commit ", substr(sha, 1, 7), ").")
  }
  github_api(repo, paste0("releases/tags/", tag[1]))
}

#' Check the snapshot against its checksums
#'
#' Stops with a list of the files which are missing or changed since
#' [update_snapshot()], so that no result is based on other data than the
#' snapshot describes.
#'
#' @param manifest_file `snapshot.json`.
#' @param files All files of the snapshot (tracked by the pipeline).
#'
#' @return The manifest (list).
check_snapshot <- function(
  manifest_file,
  files
) {
  manifest <- jsonlite::read_json(manifest_file)
  dir <- dirname(manifest_file)
  expected <- unlist(manifest$md5)
  actual <- tools::md5sum(file.path(dir, names(expected)))
  bad <- names(expected)[is.na(actual) | actual != expected]
  extra <- setdiff(sub(paste0("^", dir, "/"), "", files), c(names(expected), "snapshot.json"))
  if (length(bad) || length(extra)) {
    stop(
      "The snapshot does not match snapshot.json. Run update_snapshot() or restore the files.\n",
      if (length(bad)) paste0("Missing or changed: ", paste(utils::head(bad, 10), collapse = ", "), "\n"),
      if (length(extra)) paste0("Not in snapshot.json: ", paste(utils::head(extra, 10), collapse = ", "))
    )
  }
  manifest
}

#' The assessments of a snapshot
#'
#' The groups of the configuration, updated to the Zotero groups in the data:
#' groups still in the data keep their settings (`year`, `in_total`, `title`)
#' unchanged, new ones are added with `year: null` and `title: null` (to be
#' filled in) and `in_total: true`, and
#' groups no longer in the data are removed. Each change is reported. Sorted
#' by year, then name; groups without year last.
#'
#' @param groups `groups` of the configuration (list of `name`, `id`,
#'   `in_total`).
#' @param folders Folder names in `zotero_groups/` of the data
#'   (`IPBES_<name>_<id>`; others are ignored).
#' @param exclude Names of groups in the data that are not assessments.
#'
#' @return The updated list of groups.
merge_groups <- function(
  groups,
  folders,
  exclude = NULL
) {
  pattern <- "^IPBES_(.+)_([0-9]+)$"
  folders <- grep(pattern, folders, value = TRUE)
  folders <- folders[!sub(pattern, "\\1", folders) %in% exclude]
  found <- paste0("IPBES_", vapply(groups, function(g) paste0(g$name, "_", g$id), ""))
  kept <- groups[found %in% folders]
  for (g in groups[!found %in% folders]) {
    message("Assessment ", g$name, " (", g$id, ") is not in the data: removed from the configuration")
  }
  added <- lapply(setdiff(folders, found), function(f) {
    g <- list(name = sub(pattern, "\\1", f), id = as.integer(sub(pattern, "\\2", f)), year = NULL, in_total = TRUE, title = NULL)
    message("New assessment ", g$name, " (", g$id, "): added to the configuration; fill in its year and title")
    g
  })
  groups <- c(kept, added)
  year <- vapply(groups, function(g) if (is.null(g$year)) NA_integer_ else as.integer(g$year), 1L)
  name <- vapply(groups, `[[`, "", "name")
  groups[order(is.na(year), year, name)]
}

#' Write the groups into the configuration
#'
#' Replaces the list under `groups:` in the configuration file, one line per
#' group; comments and the other settings stay as they are.
#'
#' @param config_file The configuration.
#' @param groups From [merge_groups()].
#'
#' @return `config_file`, invisibly.
write_groups <- function(
  config_file,
  groups
) {
  lines <- readLines(config_file)
  start <- grep("^groups:", lines)
  end <- start
  while (end < length(lines) && grepl("^  - ", lines[end + 1])) end <- end + 1
  entries <- vapply(groups, function(g) {
    year <- if (is.null(g$year)) "null" else g$year
    title <- if (is.null(g$title)) "null" else paste0('"', g$title, '"')
    sprintf(
      "  - {name: %-5s id: %s, year: %s, in_total: %s, title: %s}",
      paste0(g$name, ","), g$id, year, tolower(isTRUE(g$in_total)), title
    )
  }, "")
  writeLines(c(lines[seq_len(start)], entries, lines[-seq_len(end)]), config_file)
  invisible(config_file)
}
