#' Render the Supplementary Material
#'
#' Writes the tables of each metric as CSV to `output/reports/data/`
#' (`<metric>_<table>.csv`), renders `input/supplement.qmd` into one
#' self-contained HTML file and moves it to `output/reports/index.html`.
#'
#' @param metrics Named list of the metric results.
#' @param snapshot The snapshot manifest.
#' @param ... Files the report depends on (tracked by the pipeline).
#'
#' @return The files written.
render_report <- function(
  metrics,
  snapshot,
  ...
) {
  out <- "output/reports"
  unlink(file.path(out, "data"), recursive = TRUE)
  dir.create(file.path(out, "data"), recursive = TRUE)
  csv <- unlist(lapply(names(metrics), function(m) {
    tables <- Filter(is.data.frame, metrics[[m]])
    vapply(names(tables), function(t) {
      f <- file.path(out, "data", paste0(m, "_", t, ".csv"))
      utils::write.csv(tables[[t]], f, row.names = FALSE, na = "")
      f
    }, "")
  }))

  quarto::quarto_render("input/supplement.qmd", output_file = "index.html", execute_dir = getwd(), quiet = TRUE)
  file.rename("input/index.html", file.path(out, "index.html"))
  c(file.path(out, "index.html"), csv)
}

#' Documentation of a metric
#'
#' The roxygen block of `R/<metric>.R` (description and value) as markdown,
#' for the report.
#'
#' @param metric Name of the metric function.
#'
#' @return Markdown text: title on the first line, then the description.
metric_doc <- function(
  metric
) {
  lines <- readLines(file.path("R", paste0(metric, ".R")))
  lines <- lines[seq_len(which(!startsWith(lines, "#'"))[1] - 1)]
  lines <- sub("^#' ?", "", lines)
  lines <- lines[!grepl("^@param|^@export", lines)]
  lines <- sub("^@return ", "**Output:** ", lines)
  # markdown needs a blank line before a list
  first_item <- grepl("^- ", lines) & !grepl("^(- |  |$)", c("", utils::head(lines, -1)))
  lines[first_item] <- paste0("\n", lines[first_item])
  paste(lines, collapse = "\n")
}
