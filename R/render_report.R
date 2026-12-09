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

#' Choices of `order` in `top_bars()` and the plot functions using it
bar_orders <- c(Separate = "separate", Combined = "combined", "As left" = "first", "As right" = "second")

#' Top bars per panel
#'
#' The `n` largest values per group, for a horizontal bar chart with one panel
#' per group (`facet_wrap(~group)`). `order`:
#' - `"separate"`: each panel its own top `n`, in its own order;
#' - `"combined"`: the same `n` labels in all panels, the largest by the sum of
#'   their shares in the groups (each group counts the same, whatever its size);
#' - `"first"`, `"second"`: the top `n` of the first (left) or second (right)
#'   group, in all panels.
#'
#' @param d Table with `group` (factor; its levels are the panel order), the
#'   label and the value columns.
#' @param label,value Names of the label and value columns.
#' @param n Number of bars.
#' @param order See above. `"second"` with one group is `"separate"`.
#'
#' @return `d` limited to the bars, with `y` for the y axis (use
#'   `scale_y_discrete(labels = strip_within)`) and the attribute `free`: whether
#'   each panel has its own y axis.
top_bars <- function(
  d,
  label,
  value,
  n = 20,
  order = "separate"
) {
  ref <- switch(
    order,
    combined = d,
    first = d[d$group == levels(d$group)[1], ],
    second = d[d$group %in% levels(d$group)[2], ]
  )
  if (is.null(ref) || nrow(ref) == 0) {
    d <- dplyr::slice_max(d, .data[[value]], n = n, with_ties = FALSE, by = group)
    d$y <- stats::reorder(paste(d[[label]], d$group, sep = "___"), d[[value]])
    attr(d, "free") <- TRUE
    return(d)
  }
  top <- ref |>
    dplyr::mutate(share = .data[[value]] / sum(.data[[value]]), .by = group) |>
    dplyr::summarise(share = sum(share), .by = dplyr::all_of(label)) |>
    dplyr::slice_max(share, n = n, with_ties = FALSE)
  d <- d[d[[label]] %in% top[[label]], ]
  d$y <- factor(d[[label]], levels = rev(top[[label]]))
  attr(d, "free") <- FALSE
  d
}

#' Axis labels of `top_bars()`: the label without the group suffix, at most
#' 40 characters
#'
#' In the app, the labels of the second of two panels side by side are put
#' at its right (`mirror_panels()`): plotly leaves no room for long labels
#' between panels.
#'
#' @param x Levels of `y`.
strip_within <- function(
  x
) {
  x <- sub("___.*$", "", x)
  # long names (journals) shortened; the full name is in the mouse-over
  ifelse(nchar(x) > 40, paste0(substr(x, 1, 38), "\u2026"), x)
}

#' Panels: the selected group and source per side
#'
#' Limits every table of a metric result to the selected sides and replaces
#' `group` by the panel label, so that the plot functions draw one panel (or
#' bar) per side, in the order of `sides`. The label is the group, plus
#' ` · <source>` for metrics with a column `source`; a label used twice (the
#' same selection on both sides) gets ` (2)`. Tables without `source` ignore
#' the source of the sides. A table without `group` but with `assessments`
#' (one row per reference, the groups citing it separated by ", ") keeps the
#' rows cited in at least one of the sides.
#'
#' @param result The result of a metric.
#' @param sides Data frame with `group` and `source`, one row per side.
#'
#' @return `result` with the tables limited to the sides; `group` is a factor
#'   of the labels.
panels <- function(
  result,
  sides
) {
  has_source <- any(vapply(result, function(t) is.data.frame(t) && "source" %in% names(t), TRUE))
  label <- if (has_source) paste(sides$group, sides$source, sep = " · ") else as.character(sides$group)
  label <- ifelse(duplicated(label), paste(label, "(2)"), label)
  lapply(result, function(t) {
    if (!is.data.frame(t)) {
      return(t)
    }
    if (!"group" %in% names(t)) {
      if ("assessments" %in% names(t)) {
        t <- t[vapply(strsplit(t$assessments, ", ", fixed = TRUE), function(a) any(a %in% sides$group), TRUE), ]
      }
      return(t)
    }
    out <- dplyr::bind_rows(lapply(seq_len(nrow(sides)), function(i) {
      keep <- t$group %in% sides$group[i]
      if ("source" %in% names(t)) keep <- keep & t$source %in% sides$source[i]
      r <- t[keep, ]
      r$group <- rep(label[i], nrow(r))
      r
    }))
    out$group <- factor(out$group, levels = label)
    out
  })
}

#' Order of the groups in a chart with one horizontal bar per group
#'
#' @param group The groups (factor; its levels are the order without sorting).
#' @param value `NULL` for no sorting, or one value per row: the groups are
#'   sorted by `fun(value)` per group, largest at the top.
#' @param fun Function summarising `value` per group.
#'
#' @return `group` as a factor whose levels give the bars from bottom to top
#'   (for `coord_flip()` or a discrete y axis).
bar_groups <- function(
  group,
  value = NULL,
  fun = sum
) {
  ord <- if (is.null(value)) {
    levels(group)
  } else {
    names(sort(tapply(value, group, fun), decreasing = TRUE, na.last = TRUE))
  }
  factor(group, levels = rev(ord))
}

#' Frame around the "All Assessments" bar
#'
#' For charts with one horizontal bar per group (`coord_flip()`), so that the
#' combined value stands out from the assessments.
#'
#' @param x The groups on the axis as drawn: factor without unused levels.
#' @param ymax Length of the longest bar (finite: interactive plots cannot draw
#'   to infinity).
#'
#' @return A ggplot layer, or `NULL` if "All Assessments" is not shown.
highlight_all <- function(
  x,
  ymax = 100
) {
  i <- match("All Assessments", levels(x))
  if (is.na(i)) {
    return(NULL)
  }
  ggplot2::annotate(
    "rect",
    xmin = i - 0.5, xmax = i + 0.5, ymin = 0, ymax = ymax,
    fill = NA, colour = "black", linewidth = 0.9
  )
}

#' Two panels side by side in plotly, the labels of the second at its right
#'
#' plotly places the y labels of a second panel between the panels and, with
#' long labels (journal names), squeezes both panels to slivers. Here each
#' panel gets half of the width, the first with its labels at the left, the
#' second at the right; strip titles and shapes are moved along.
#'
#' @param w A plotly figure from `ggplotly()` with one row of two panels.
#'
#' @return The built figure.
mirror_panels <- function(
  w
) {
  b <- plotly::plotly_build(w)
  l <- b$x$layout
  if (is.null(l$xaxis2) || !is.null(l$xaxis3)) {
    return(b)
  }
  old <- list(l$xaxis$domain, l$xaxis2$domain)
  new <- list(c(0, 0.48), c(0.52, 1))
  remap <- function(x) {
    for (i in 1:2) {
      if (x >= old[[i]][1] - 1e-6 && x <= old[[i]][2] + 1e-6) {
        return(new[[i]][1] + (x - old[[i]][1]) / diff(old[[i]]) * diff(new[[i]]))
      }
    }
    x
  }
  b$x$layout$xaxis$domain <- new[[1]]
  b$x$layout$xaxis2$domain <- new[[2]]
  b$x$layout$yaxis$automargin <- TRUE
  if (!is.null(l$yaxis2)) {
    b$x$layout$yaxis2$side <- "right"
    b$x$layout$yaxis2$automargin <- TRUE
  }
  b$x$layout$shapes <- lapply(b$x$layout$shapes, function(s) {
    if (identical(s$xref, "paper")) {
      s$x0 <- remap(s$x0)
      s$x1 <- remap(s$x1)
    }
    s
  })
  b$x$layout$annotations <- lapply(b$x$layout$annotations, function(a) {
    if (identical(a$xref, "paper") && !is.null(a$x)) a$x <- remap(a$x)
    a
  })
  b
}

#' World map with one panel per group
#'
#' Countries filled by a value (log scale), for charts of countries (ISO
#' 3166-1 alpha-2, as in OpenAlex). Outlines from the package maps, without
#' Antarctica; countries without data are grey. Territories that maps draws as
#' part of another country (Hong Kong in China) are not shown separately.
#'
#' @param d Table with `group` (factor; its levels are the panels), `country`,
#'   the value column and `text` (mouse-over, after the country name).
#' @param value Name of the value column.
#' @param legend Title of the colour legend.
#'
#' @return A ggplot.
country_map <- function(
  d,
  value,
  legend
) {
  m <- world_outlines()
  d$fill <- d[[value]]
  m <- dplyr::cross_join(tibble::tibble(group = factor(levels(d$group), levels(d$group))), m) |>
    dplyr::left_join(dplyr::select(d, group, country, fill, text), by = c("group", "country")) |>
    dplyr::mutate(text = paste0(region, ": ", dplyr::coalesce(text, "none"))) |>
    dplyr::arrange(group, poly, order)
  ggplot2::ggplot(m, ggplot2::aes(long, lat, group = poly, fill = fill, text = text)) +
    ggplot2::geom_polygon(colour = "white", linewidth = 0.1) +
    ggplot2::coord_quickmap() +
    ggplot2::facet_wrap(~group, ncol = 1) +
    ggplot2::scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10", na.value = "grey85") +
    ggplot2::labs(fill = legend) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
}

#' Country outlines for `country_map()`
#'
#' From the package maps, without Antarctica, with ISO alpha-2 codes. Every
#' third point of the larger polygons only (small islands complete): a third
#' of the points, so that the interactive map is drawn faster. Made once per R
#' session.
world_outlines <- local({
  outlines <- NULL
  function() {
    if (is.null(outlines)) {
      m <- ggplot2::map_data("world")
      m$country <- maps::iso.alpha(m$region, n = 2)
      m <- m[!is.na(m$country) & m$country != "AQ", ]
      m <- m[m$order %% 3 == 1 | stats::ave(m$order, m$group, FUN = length) < 30, ]
      outlines <<- dplyr::transmute(m, long = round(long, 2), lat = round(lat, 2), poly = group, order, region, country)
    }
    outlines
  }
})

#' Heatmap of the most frequent labels: groups across, labels down
#'
#' The same `n` labels for all groups (`top_bars()`, `order = "combined"`: by
#' the sum of their shares, each group counting the same), the most frequent at
#' the top. Labels a group does not have are blank.
#'
#' @param d Table with `group` (factor; its levels are the columns), the label
#'   and the value columns and `text` (mouse-over).
#' @param label,value Names of the label and value columns.
#' @param n Number of labels.
#' @param legend Title of the colour legend.
#'
#' @return A ggplot.
top_heatmap <- function(
  d,
  label,
  value,
  n = 30,
  legend = value
) {
  d <- top_bars(d, label, value, n = n, order = "combined")
  d$fill <- d[[value]]
  ggplot2::ggplot(d, ggplot2::aes(group, y, fill = fill, text = text)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = round(fill)), size = 2.5, colour = "grey20") +
    ggplot2::scale_y_discrete(labels = strip_within) +
    # light colours: the numbers stay readable on every tile
    ggplot2::scale_fill_gradient(low = "#EEF6F9", high = "#4A9BBB") +
    ggplot2::labs(x = NULL, y = NULL, fill = legend) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), panel.grid = ggplot2::element_blank())
}
