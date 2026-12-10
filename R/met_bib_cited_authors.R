#' Most cited authors
#'
#' The authors of the references, from OpenAlex (authors of the works found
#' for the DOIs; OpenAlex's author identities, which can split one person
#' into several or merge two). Per author the number of references of the
#' assessment they wrote or co-wrote (`n`). In "All Assessments" a work cited
#' in several assessments counts once.
#'
#' Each author is compared with the experts of all IPBES assessments in the
#' LOD (all roles, all assessments with LOD): `ipbes` lists their roles,
#' `in_assessment` whether they had a role in the citing assessment itself
#' (for All Assessments: in any assessment counted in it). An author is
#' matched with an expert by first and last name (in lower case, without
#' accents; middle names left out), so `S. Díaz` (initial only) is not found
#' and two people with the same first and last name are taken as one.
#'
#' The table `own_authors` gives, per assessment, how many references have at
#' least one author with a role in that assessment, and with a role in any
#' IPBES assessment.
#'
#' @param data The data of the pipeline (`groups`, `works`, `lod`).
#'
#' @return A list with
#' - `summary`: the 100 most cited authors per group: `group`, `author`
#'   (name), `author_id` (OpenAlex), `n`, `pc` (share of the references with
#'   authors), `in_assessment`, `ipbes` (roles: assessment and role)
#' - `items`: one row per reference and author of `summary`: `group`, `id`
#'   (OpenAlex work), `author_id`, `author`
#' - `own_authors`: `group`, `works` (references with authors), `own`
#'   (with an author of the assessment), `pc_own`, `any_ipbes` (with an
#'   author of any assessment), `pc_any_ipbes`
met_bib_cited_authors <- function(
  data
) {
  g <- data$groups
  w <- data$works
  authors <- tibble::tibble(
    group = rep(
      w$group,
      vapply(w$authorships, function(a) length(a$author$id), 1L)
    ),
    id = rep(w$id, vapply(w$authorships, function(a) length(a$author$id), 1L)),
    author_id = unlist(lapply(w$authorships, function(a) a$author$id)),
    # typographic hyphens (Reyes‐García) as plain ones
    author = gsub("\u2010", "-", unlist(lapply(w$authorships, function(a) a$author$display_name)))
  ) |>
    dplyr::filter(!is.na(author_id)) |>
    dplyr::distinct(group, id, author_id, .keep_all = TRUE)
  authors$key <- name_key(authors$author)

  # IPBES experts: all roles in all assessments with LOD
  e <- data$lod$authors
  e$group <- lod_group(e$lod)
  e$key <- name_key(expert_name(e))
  e$role <- expert_roles[e$role]
  experts <- dplyr::distinct(e, key, group, role)
  roles <- experts |>
    dplyr::summarise(
      ipbes = paste(unique(paste(group, role)), collapse = ", "),
      .by = key
    )
  in_total <- g$group[g$in_total]
  # role in the citing assessment; for All Assessments in any counted in it
  own <- function(group, key) {
    paste(
      key,
      ifelse(group == "All Assessments", "*", as.character(group))
    ) %in%
      c(
        paste(experts$key, experts$group),
        paste(experts$key[experts$group %in% in_total], "*")
      )
  }

  authors <- with_all(authors, g, id = c("id", "author_id"))
  authors$own <- own(authors$group, authors$key)
  authors$any_ipbes <- authors$key %in% experts$key

  works <- dplyr::summarise(authors, works = dplyr::n_distinct(id), .by = group)
  summary <- authors |>
    dplyr::summarise(
      author = author[1],
      key = key[1],
      n = dplyr::n(),
      in_assessment = own[1],
      .by = c(group, author_id)
    ) |>
    dplyr::left_join(works, by = "group") |>
    dplyr::mutate(pc = 100 * n / works) |>
    dplyr::slice_max(n, n = 100, with_ties = FALSE, by = group) |>
    dplyr::left_join(roles, by = "key") |>
    dplyr::select(group, author, author_id, n, pc, in_assessment, ipbes) |>
    dplyr::arrange(group, dplyr::desc(n))

  items <- authors |>
    dplyr::semi_join(summary, by = c("group", "author_id")) |>
    dplyr::select(group, id, author_id, author)

  own_authors <- authors |>
    dplyr::summarise(
      own = any(own),
      any_ipbes = any(any_ipbes),
      .by = c(group, id)
    ) |>
    dplyr::summarise(
      works = dplyr::n(),
      own = sum(own),
      any_ipbes = sum(any_ipbes),
      .by = group
    ) |>
    dplyr::mutate(
      pc_own = 100 * own / works,
      pc_any_ipbes = 100 * any_ipbes / works
    ) |>
    dplyr::select(group, works, own, pc_own, any_ipbes, pc_any_ipbes) |>
    dplyr::arrange(group)

  # order of the assessments (for the legend of the figure; not a table)
  list(summary = summary, items = items, own_authors = own_authors, assessments = g$group)
}

# Key of a person's name for matching authors with experts: first and last
# word in lower case, without accents (`Sandra M. Díaz` -> `sandra diaz`)
name_key <- function(name) {
  ascii <- tolower(iconv(name, "UTF-8", "ASCII//TRANSLIT", sub = ""))
  words <- strsplit(trimws(gsub("[^a-z]+", " ", ascii)), " ")
  vapply(
    words,
    function(w) if (length(w)) paste(w[1], w[length(w)]) else "",
    ""
  )
}

#' Figure: the 20 most cited authors, one panel per group
#'
#' Right: the references of each author (bars). Left, in the same rows: the
#' author's roles in the IPBES assessments (columns, in order of time; only
#' those where a shown author had a role). A cell gives the roles there
#' (CS co-chair, CLA, LA, RE review editor, CA, F fellow; several joined by
#' "/"), its colour the highest of them. The column of the citing assessment
#' is shaded.
#'
#' @param order Authors per panel or the same in all, see `top_bars()`.
#' @param roles The IPBES roles shown (check boxes in the app).
plot_met_bib_cited_authors <- function(
  result,
  order = bar_orders,
  roles = I(unname(expert_roles))
) {
  order <- match.arg(order)
  abbr <- c("Co-chair" = "CS", CLA = "CLA", LA = "LA", "Review editor" = "RE", CA = "CA", Fellow = "F")
  fills <- c("Co-chair" = "#08306b", CLA = "#2171b5", LA = "#6baed6", "Review editor" = "#756bb1", CA = "#bdd7e7", Fellow = "#deebf7")
  d <- result$summary
  # two OpenAlex authors with the same name: told apart by their id
  same <- d$author %in% d$author[duplicated(d$author) & !duplicated(d[c("author", "author_id")])]
  d$author[same] <- paste0(d$author[same], " (", sub("^.*/", "", d$author_id[same]), ")")
  d <- top_bars(d, "author", "n", order = order)
  d$text <- paste0(
    d$group, "<br>", d$author, ": ", d$n, " references (", round(d$pc, 1), " %)",
    "<br>IPBES: ", ifelse(is.na(d$ipbes), "no role found", d$ipbes)
  )

  # one cell per author and assessment with a selected role
  e <- d |>
    dplyr::select(group, author, y, ipbes) |>
    dplyr::filter(!is.na(ipbes)) |>
    tidyr::separate_longer_delim(ipbes, ", ") |>
    dplyr::mutate(
      assessment = sub(" .*$", "", ipbes),
      role = factor(sub("^\\S+ ", "", ipbes), levels = unname(expert_roles))
    ) |>
    dplyr::filter(role %in% roles) |>
    dplyr::arrange(role) |>
    dplyr::summarise(
      label = paste(abbr[as.character(role)], collapse = "/"),
      role = role[1],
      text = paste0(author[1], ": ", paste(role, collapse = ", "), " in ", assessment[1]),
      .by = c(group, author, y, assessment)
    )
  cols <- intersect(result$assessments, e$assessment)
  w <- max(d$n) / 7 # column width, in references
  x0 <- -(length(cols) + 0.5) * w # left edge of the matrix
  e$x <- x0 + (match(e$assessment, cols) - 0.5) * w
  e$role <- droplevels(e$role)
  dark_roles <- c("Co-chair", "CLA", "Review editor") # white text
  dark <- e$role %in% dark_roles

  # the citing assessment's column, in every row of its panel
  own <- d[as.character(d$group) %in% cols, c("group", "y")]
  own$x <- x0 + (match(as.character(own$group), cols) - 0.5) * w
  ticks <- pretty(c(0, max(d$n)))

  p <- ggplot2::ggplot(d, ggplot2::aes(n, y, text = text)) +
    ggplot2::geom_col(fill = "grey60") +
    ggplot2::scale_y_discrete(labels = strip_within) +
    ggplot2::scale_x_continuous(
      breaks = c(x0 + (seq_along(cols) - 0.5) * w, ticks),
      labels = c(cols, ticks)
    ) +
    ggplot2::facet_wrap(~group, nrow = 1, scales = if (attr(d, "free")) "free_y" else "fixed") +
    ggplot2::labs(y = NULL, x = "Expert in (roles)  |  References", fill = "Role") +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank()
    )
  if (nrow(own)) {
    # ggplotly fails on an empty layer
    p <- p + ggplot2::geom_tile(data = own, ggplot2::aes(x, y), inherit.aes = FALSE, width = w, fill = "#fff3b0")
    p$layers <- p$layers[c(length(p$layers), seq_len(length(p$layers) - 1))] # behind the bars
  }
  if (nrow(e)) {
    p <- p +
      # text: mouse-over in the app (ggplot itself ignores it)
      suppressWarnings(ggplot2::geom_tile(
        data = e,
        ggplot2::aes(x, y, fill = role, text = text),
        inherit.aes = FALSE, width = w * 0.95, height = 0.9
      )) +
      lapply(split(e, dark), function(x) ggplot2::geom_text(data = x, ggplot2::aes(x, y, label = label), inherit.aes = FALSE, size = 2.2, colour = if (x$role[1] %in% dark_roles) "white" else "black")) +
      ggplot2::scale_fill_manual(values = fills)
  }
  attr(p, "mirror") <- TRUE # app: labels of a second panel at its right
  p
}
