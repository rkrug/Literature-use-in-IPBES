#' Overlap of references
#'
#' How many references the assessments share: a reference is the same in two
#' assessments if it has the same DOI (Zotero DOI, or the DOI under which
#' OpenAlex has the work). References without DOI cannot be matched between
#' Zotero libraries and count only for their own assessment, so the overlap
#' is a lower bound.
#'
#' The figure shows the selected assessments (and "All Assessments", which
#' contains every assessment counted in it): for two to five an
#' area-proportional Euler diagram (eulerr: exact for two, fitted with
#' ellipses for more; the numbers are always the exact counts), otherwise the
#' 30 largest combinations (references cited in exactly these of the selected
#' assessments, UpSet chart). The table gives, for every pair, the
#' references of `group` that are also cited in `other`.
#'
#' @param data The data of the pipeline (`groups`, `zotero`).
#'
#' @return A list with
#' - `summary`: `group`, `other`, `references` (of `group`), `shared`, `pc`
#'   (share of the references of `group`)
#' - `items`: one row per reference and group (`group`, `id`: the DOI, or
#'   `<group> <Key>` without DOI)
#' - `references`: one row per reference, most widely cited first: `id`,
#'   `author`, `year`, `title` (from the first Zotero record of the reference
#'   that has a title), `n` (number of assessments citing it, every Zotero
#'   group counted, also those not in "All Assessments"), `assessments` (the
#'   groups citing it, with "All Assessments" if one of them is counted in
#'   it). In the app it lists the references cited in at least one of the
#'   selected assessments.
met_bib_overlap <- function(
  data
) {
  z <- data$zotero
  items <- tibble::tibble(group = z$group, id = z$item_id) |>
    dplyr::distinct() |>
    with_all(data$groups, id = "id")

  ids <- split(items$id, items$group)
  pairs <- expand.grid(group = names(ids), other = names(ids), stringsAsFactors = FALSE)
  pairs <- pairs[pairs$group != pairs$other, ]
  summary <- tibble::tibble(
    group = factor(pairs$group, levels = levels(items$group)),
    other = factor(pairs$other, levels = levels(items$group)),
    references = lengths(ids[pairs$group]),
    shared = mapply(function(a, b) length(intersect(ids[[a]], ids[[b]])), pairs$group, pairs$other)
  ) |>
    dplyr::mutate(pc = 100 * shared / references) |>
    dplyr::arrange(group, dplyr::desc(shared))

  meta <- tibble::tibble(id = z$item_id, author = z$Author, year = z$Publication.Year, title = z$Title) |>
    dplyr::arrange(title == "") |>
    dplyr::distinct(id, .keep_all = TRUE)
  references <- items |>
    dplyr::arrange(group) |>
    dplyr::summarise(
      n = sum(group != "All Assessments"),
      assessments = paste(group, collapse = ", "),
      .by = id
    ) |>
    dplyr::left_join(meta, by = "id") |>
    dplyr::select(id, author, year, title, n, assessments) |>
    dplyr::arrange(dplyr::desc(n), id)

  list(summary = summary, items = items, references = references)
}

#' Figure: overlap of the selected groups (area-proportional Euler diagram
#' for 2 to 5, UpSet chart otherwise)
#'
#' @param chart Euler diagram (for 2 to 5 groups; otherwise always the UpSet
#'   chart) or UpSet chart.
#' @param sort Order of the groups: as selected, or by size: the number of
#'   references only in that group (its single black dot; "All Assessments",
#'   which contains the assessments, is not counted as a second group),
#'   largest first.
#' @param unit What is counted, for the labels (not an option of the app).
plot_met_bib_overlap <- function(
  result,
  chart = c("Euler (Venn)" = "euler", "UpSet" = "upset"),
  sort = c("None" = "none", "Size" = "size"),
  unit = "references"
) {
  chart <- match.arg(chart)
  sort <- match.arg(sort)
  d <- dplyr::distinct(result$items, id, group)
  sets <- levels(droplevels(d$group))
  if (sort == "size") {
    # the own column of a group: the group alone, plus "All Assessments" if
    # the group is part of it
    all_ids <- d$id[d$group == "All Assessments"]
    own <- vapply(sets, function(g) {
      in_all <- g != "All Assessments" && length(all_ids) > 0 && all(d$id[d$group == g] %in% all_ids)
      setdiff(c(g, if (in_all) "All Assessments"), character(0)) |> sort() |> paste(collapse = " & ")
    }, "")
    key <- tapply(as.character(d$group), d$id, function(g) paste(sort(g), collapse = " & "))
    size <- vapply(own, function(k) sum(key == k), 1)
    sets <- sets[order(-size)]
  }
  # references per combination: in exactly these of the selected groups
  combos <- d |>
    dplyr::summarise(key = paste(sort(match(as.character(group), sets)), collapse = ","), .by = id) |>
    dplyr::count(key)
  combos$members <- lapply(strsplit(combos$key, ","), as.integer)
  combos$label <- vapply(combos$members, function(i) paste(sets[i], collapse = " & "), "")
  if (chart == "euler" && length(sets) %in% 2:5) euler_plot(combos, sets, unit) else upset_plot(combos, sets, unit)
}

#' Area-proportional Euler diagram of two to five sets
#'
#' Fitted with eulerr: circles for two sets (exact), ellipses for more (as
#' close as possible; the largest error is given under the figure). The
#' numbers are the exact counts of each region; regions the fit cannot draw
#' are listed under the figure. The names give the total of each set.
#'
#' @param combos Counts per combination (`members`: set indices, `n`,
#'   `label`), from [plot_met_bib_overlap()].
#' @param sets Names of the sets.
euler_plot <- function(
  combos,
  sets,
  unit = "references"
) {
  k <- length(sets)
  total <- vapply(seq_len(k), function(i) sum(combos$n[vapply(combos$members, function(m) i %in% m, TRUE)]), 1)
  counts <- stats::setNames(combos$n, vapply(combos$members, function(m) paste(sets[m], collapse = "&"), ""))
  fit <- eulerr::euler(counts, shape = if (k == 2) "circle" else "ellipse")
  e <- fit$ellipses[sets, ]

  angle <- seq(0, 2 * pi, length.out = 200)
  outline <- do.call(rbind, lapply(seq_len(k), function(i) {
    p <- e[i, ]
    data.frame(
      set = sets[i],
      x = p$h + p$a * cos(angle) * cos(p$phi) - p$b * sin(angle) * sin(p$phi),
      y = p$k + p$a * cos(angle) * sin(p$phi) + p$b * sin(angle) * cos(p$phi)
    )
  }))
  outline$set <- factor(outline$set, levels = sets)

  # region of each point of a grid (bit mask of the sets it is in); label of a
  # region at its point nearest to the region's centre
  grid <- expand.grid(
    x = seq(min(outline$x), max(outline$x), length.out = 300),
    y = seq(min(outline$y), max(outline$y), length.out = 300)
  )
  inside <- vapply(seq_len(k), function(i) {
    p <- e[i, ]
    dx <- grid$x - p$h
    dy <- grid$y - p$k
    u <- dx * cos(p$phi) + dy * sin(p$phi)
    v <- -dx * sin(p$phi) + dy * cos(p$phi)
    (u / p$a)^2 + (v / p$b)^2 <= 1
  }, logical(nrow(grid)))
  mask <- as.vector(matrix(inside, ncol = k) %*% 2^(seq_len(k) - 1))
  combos$mask <- vapply(combos$members, function(m) sum(2^(m - 1)), 1)
  pos <- t(vapply(combos$mask, function(m) {
    g <- grid[mask == m, ]
    if (nrow(g) == 0) return(c(NA, NA))
    c0 <- colMeans(g)
    unlist(g[which.min((g$x - c0[1])^2 + (g$y - c0[2])^2), ])
  }, c(0, 0)))
  labels <- data.frame(
    x = pos[, 1], y = pos[, 2], n = combos$n,
    text = paste0(combos$label, ifelse(lengths(combos$members) == 1, " only", ""), ": ", combos$n, " ", unit)
  )
  missing <- labels$n[is.na(labels$x) & labels$n > 0]
  labels <- labels[!is.na(labels$x), ]

  # names with totals at the outer tip of each shape (farthest from the
  # centre of all shapes), a little outside; a shape around all others: on top
  height <- diff(range(outline$y))
  centre <- c(mean(e$h), mean(e$k))
  tips <- do.call(rbind, lapply(split(outline, outline$set), function(o) {
    dist <- (o$x - centre[1])^2 + (o$y - centre[2])^2
    tip <- o[which.max(dist), ]
    v <- c(tip$x - centre[1], tip$y - centre[2])
    v <- v / sqrt(sum(v^2))
    if (all(o$x <= max(outline$x)) && max(o$y) == max(outline$y) && min(o$y) == min(outline$y)) {
      tip <- o[which.max(o$y), ] # encloses everything: name on top
      v <- c(0, 1)
    }
    data.frame(set = tip$set, x = tip$x + v[1] * 0.05 * height, y = tip$y + v[2] * 0.05 * height)
  }))
  names <- data.frame(
    x = tips$x, y = tips$y,
    label = paste0(sets, " (", format(total, big.mark = ",", trim = TRUE), ")")[match(tips$set, sets)]
  )
  note <- paste0(
    if (k == 2) "Areas exact." else sprintf("Areas fitted (ellipses); largest error of a region: %.1f %% of all %s.", 100 * fit$diagError, unit),
    if (length(missing)) {
      sprintf(
        "\n%d small region%s not drawn (%s %s; see the table, or select fewer).",
        length(missing), if (length(missing) == 1) "" else "s", format(sum(missing), big.mark = ","), unit
      )
    }
  )

  ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = outline,
      ggplot2::aes(x, y, group = set, fill = set),
      alpha = 0.25, colour = "grey30"
    ) +
    # invisible points carry the mouse-over (plotly shows none for text labels)
    ggplot2::geom_point(data = labels, ggplot2::aes(x, y, text = text), size = 8, alpha = 0) +
    ggplot2::geom_text(data = labels, ggplot2::aes(x, y, label = format(n, big.mark = ",", trim = TRUE)), size = 3.5) +
    ggplot2::geom_text(data = names, ggplot2::aes(x, y, label = label), fontface = "bold", size = 3.5) +
    ggplot2::annotate("text", x = mean(range(outline$x)), y = min(outline$y) - 0.06 * height, label = note, size = 3) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.15)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::coord_equal() +
    ggplot2::theme_void() +
    ggplot2::theme(legend.position = "none")
}

#' UpSet chart: references per combination of sets, largest first
#'
#' Each bar counts the references in exactly the marked sets and in none of
#' the other selected; the total of each set (all its references, also those
#' in other sets) is given with its name.
#'
#' @inheritParams euler_plot
#' @param top Number of combinations shown.
upset_plot <- function(
  combos,
  sets,
  unit = "references",
  top = 30
) {
  k <- length(sets)
  # totals over all combinations, before keeping the largest
  total <- vapply(seq_len(k), function(i) sum(combos$n[vapply(combos$members, function(m) i %in% m, TRUE)]), 1)
  combos <- utils::head(combos[order(-combos$n), ], top)
  combos$x <- seq_len(nrow(combos))
  combos$text <- paste0(combos$label, ": ", combos$n, " ", unit)
  h <- max(combos$n) * 0.06
  dots <- expand.grid(x = combos$x, s = seq_len(k))
  dots$member <- mapply(function(x, s) s %in% combos$members[[x]], dots$x, dots$s)
  dots$y <- -dots$s * h
  dots$text <- paste0(sets[dots$s], ifelse(dots$member, "", " (not)"))
  lines <- dots[dots$member, ] |>
    dplyr::summarise(ymin = min(y), ymax = max(y), .by = x)
  breaks <- pretty(c(0, max(combos$n)))
  ggplot2::ggplot() +
    ggplot2::geom_col(data = combos, ggplot2::aes(x, n, text = text), fill = "grey30") +
    ggplot2::geom_segment(data = lines, ggplot2::aes(x = x, xend = x, y = ymin, yend = ymax)) +
    ggplot2::geom_point(data = dots, ggplot2::aes(x, y, colour = member, text = text), size = 2.5) +
    ggplot2::scale_colour_manual(values = c("TRUE" = "black", "FALSE" = "grey85"), guide = "none") +
    ggplot2::scale_y_continuous(breaks = c(breaks, -seq_len(k) * h), labels = c(breaks, paste0(sets, " (", format(total, big.mark = ",", trim = TRUE), ")"))) +
    ggplot2::labs(
      x = paste("Bars:", unit, "in exactly the marked assessments and in none of the other selected; total of each in brackets"),
      y = paste0(toupper(substr(unit, 1, 1)), substring(unit, 2))
    ) +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
}
