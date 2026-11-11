#' Update the snapshot of the input data
#'
#' Replaces the data in `input/snapshot/` with the current data of
#' IPBES.LiteratureReport and the IPBES Linked Open Data (LOD). Called by hand,
#' never by the pipeline, so that all results are based on one fixed set of
#' data. The next `targets::tar_make()` then recalculates everything.
#'
#' Copied per group of `input/config.yaml`, from `snapshot$report_output`:
#' - `zotero_groups/IPBES_<name>_<id>/`: the Zotero CSV export,
#' - `zotero_works/IPBES_<name>_<id>/parquet/`: the OpenAlex works of the DOIs,
#' - `doi_check/IPBES_<name>_<id>.rds`: DOIs under which OpenAlex has a work
#'   (if there).
#'
#' Downloaded: all TTL files of `snapshot$lod_repo` outside `Archive/`, at the
#' current commit, into `lod/`.
#'
#' Written: `snapshot.json` with the date, the sources (commit of the report
#' repository and of the LOD), the openalexPro version, the number of items
#' and works per group, and the MD5 checksum of every file.
#'
#' @param config_file The configuration.
#' @param dir The snapshot directory.
#'
#' @return The path of `snapshot.json`, invisibly.
update_snapshot <- function(
  config_file = "input/config.yaml",
  dir = "input/snapshot"
) {
  config <- yaml::read_yaml(config_file)
  src <- path.expand(config$snapshot$report_output)
  stopifnot(dir.exists(src))

  unlink(file.path(dir, c("zotero_groups", "zotero_works", "doi_check", "lod")), recursive = TRUE)

  copy_dir <- function(from, to) {
    stopifnot(dir.exists(from))
    dir.create(to, recursive = TRUE)
    file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE)
  }

  groups <- list()
  for (g in config$groups) {
    folder <- paste0("IPBES_", g$name, "_", g$id)
    copy_dir(file.path(src, "zotero_groups", folder), file.path(dir, "zotero_groups", folder))
    copy_dir(file.path(src, "zotero_works", folder, "parquet"), file.path(dir, "zotero_works", folder))
    check <- file.path(src, "doi_check", paste0(folder, ".rds"))
    if (file.exists(check)) {
      dir.create(file.path(dir, "doi_check"), showWarnings = FALSE)
      file.copy(check, file.path(dir, "doi_check"))
    }
    csv <- list.files(file.path(src, "zotero_groups", folder), "\\.csv$", full.names = TRUE)
    groups[[g$name]] <- list(
      zotero_downloaded = format(max(file.mtime(csv)), "%Y-%m-%d %H:%M:%S %Z"),
      items = nrow(read_zotero(file.path(dir, "zotero_groups", folder))),
      works = nrow(arrow::open_dataset(file.path(dir, "zotero_works", folder)))
    )
  }

  # LOD: all current TTL files, at one commit
  api <- paste0("https://api.github.com/repos/", config$snapshot$lod_repo)
  tree <- jsonlite::fromJSON(paste0(api, "/git/trees/HEAD?recursive=1"))
  ttl <- tree$tree$path[grepl("\\.ttl$", tree$tree$path) & !startsWith(tree$tree$path, "Archive/")]
  dir.create(file.path(dir, "lod"))
  for (p in ttl) {
    url <- paste0(
      "https://raw.githubusercontent.com/", config$snapshot$lod_repo, "/", tree$sha, "/",
      utils::URLencode(p)
    )
    utils::download.file(url, file.path(dir, "lod", basename(p)), mode = "wb", quiet = TRUE)
  }

  files <- list.files(dir, recursive = TRUE)
  files <- files[files != "snapshot.json"]
  report_repo <- dirname(src)

  manifest <- list(
    date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    report_repository = list(
      path = config$snapshot$report_output,
      commit = system2("git", c("-C", shQuote(report_repo), "rev-parse", "HEAD"), stdout = TRUE)
    ),
    lod = list(repository = config$snapshot$lod_repo, commit = tree$sha, files = basename(ttl)),
    openalexPro = as.character(utils::packageVersion("openalexPro")),
    groups = groups,
    md5 = as.list(tools::md5sum(file.path(dir, files)) |> stats::setNames(files))
  )

  file <- file.path(dir, "snapshot.json")
  jsonlite::write_json(manifest, file, auto_unbox = TRUE, pretty = TRUE)
  invisible(file)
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
