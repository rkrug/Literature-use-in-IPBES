# Shiny app with the results of the pipeline: one tab per metric, with its
# definition, figure and tables, for one assessment or two side by side, each
# from Zotero or OpenAlex (for the metrics calculated from both).
# Run from the repo root after targets::tar_make(): shiny::runApp()

for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

metrics <- targets::tar_read(metrics)
snapshot <- targets::tar_read(snapshot)
overview <- targets::tar_read(overview)
# shown in the sidebar, to see which version is deployed: app version and the
# time the results were computed (last tar_make() that changed them)
version <- readLines("VERSION", warn = FALSE)[1]
computed <- format(targets::tar_meta(metrics, time)$time, "%Y-%m-%d %H:%M %Z")
choices <- levels(metrics[[1]]$summary$group)

# full names of the assessments, shown on mouse over in the selectors
groups <- targets::tar_read(groups)
titles <- c(
  stats::setNames(groups$title, groups$group),
  "All Assessments" = paste0(
    "All assessments together (without ", paste(groups$group[!groups$in_total], collapse = ", "),
    "); a reference with DOI cited in several counts once"
  ),
  "(none)" = "Only the first assessment"
)
with_titles <- function(x) lapply(x, function(g) shiny::span(g, title = titles[[g]]))
sources <- c("OpenAlex", "Zotero")

# metrics drawn as one bar per assessment: any number of assessments can be
# selected (check boxes instead of the two sides)
multi_tabs <- c(
  "met_bib_overlap", "met_bib_oa", "met_bib_sdgs", "met_bib_institution_types", "met_bib_funded",
  "met_bib_topics", "met_bib_keywords", "met_bib_fwci", "met_bib_nodoi", "met_use_citations", "met_use_experts")
multi_js <- paste0("[", paste0("'", multi_tabs, "'", collapse = ","), "].includes(input.tab)")

# options of a plot function: its arguments with a choice of values as default,
# shown above the figure: radio buttons for one value (e.g. `order =
# bar_orders`), check boxes for several, all selected at first (default in `I()`)
plot_options <- function(m) {
  f <- get0(paste0("plot_", m), mode = "function")
  if (is.null(f)) return(list())
  Filter(function(x) is.character(x) && length(x) > 1, lapply(formals(f)[-1], eval))
}
is_multi <- function(x) inherits(x, "AsIs")
option_label <- function(o) if (is.na(option_labels[o])) o else option_labels[[o]]
option_labels <- c(
  order = "Sorting of the bars", view = "Show", sort = "Order of the assessments",
  counting = "Count", sdgs = "SDGs shown", roles = "Roles shown", chart = "Chart (Euler: 2 to 5 groups)"
)

# Info: the data of all assessments, not filtered by the selection
info_tab <- function() {
  doc <- strsplit(metric_doc("data_overview"), "\n")[[1]]
  rr <- snapshot$report_repository
  bslib::nav_panel(
    "Info",
    value = "info",
    bslib::card(
      bslib::card_header("Snapshot"),
      shiny::markdown(c(
        paste0("All results are calculated from one snapshot of the data, taken on ", snapshot$date, ":"),
        "",
        paste0(
          "- Zotero libraries and OpenAlex works: IPBES.LiteratureReport",
          if (!is.null(rr$release)) paste0(", release ", rr$release),
          ", commit `", substr(rr$commit, 1, 7), "`, openalexPro ", snapshot$openalexPro
        ),
        paste0(
          "- IPBES Linked Open Data: ", snapshot$lod$repository, ", commit `", substr(snapshot$lod$commit, 1, 7),
          "`: ", paste(unlist(snapshot$lod$files), collapse = ", ")
        ),
        "",
        excluded_text(groups)
      ))
    ),
    bslib::card(
      bslib::card_header("References per assessment"),
      DT::datatable(
        overview,
        rownames = FALSE,
        options = list(pageLength = 20, dom = "t", scrollX = TRUE)
      ) |>
        DT::formatRound(c("pc_lod", "pc_openalex", "pc_doi"), 1)
    ),
    bslib::card(
      bslib::card_header("Sources"),
      shiny::markdown(doc[-1])
    )
  )
}

# Internal: inconsistencies in the LOD (check_lod()); only where the target
# exists, i.e. not in the deployed app, whose files do not include it
lod_checks <- if (file.exists("_targets/objects/lod_checks")) targets::tar_read(lod_checks)
lod_tab <- function() {
  doc <- strsplit(metric_doc("check_lod"), "\n")[[1]]
  s <- lod_checks$summary
  groups <- levels(s$group)
  # counts, and hidden flag columns that colour them: red where to fix or check
  wide <- cbind(
    tidyr::pivot_wider(s[c("check", "group", "n")], names_from = group, values_from = n),
    tidyr::pivot_wider(s[c("check", "group", "flag")], names_from = group, values_from = flag, names_prefix = "flag_")[-1]
  )
  bslib::nav_panel(
    "LOD checks",
    value = "lod_checks",
    shiny::p(shiny::em("Internal: for the LOD maintainers; not in the report or the deployed app.")),
    bslib::card(
      bslib::card_header("Findings per assessment (red: to fix or check)"),
      DT::datatable(
        wide,
        rownames = FALSE,
        options = list(
          pageLength = 20, dom = "t", scrollX = TRUE,
          columnDefs = list(list(visible = FALSE, targets = which(startsWith(names(wide), "flag_")) - 1))
        )
      ) |>
        DT::formatStyle(groups, valueColumns = paste0("flag_", groups), backgroundColor = DT::styleEqual(TRUE, "#f4b6b6"))
    ),
    bslib::card(
      bslib::card_header("Details"),
      DT::datatable(lod_checks$items, rownames = FALSE, filter = "top", options = list(pageLength = 20, scrollX = TRUE))
    ),
    bslib::card(bslib::card_header("Checks"), shiny::markdown(doc[-1]))
  )
}

# legend entries of plots with several mapped aesthetics: plotly names them
# "(CLA,ECA,1)"; shown as "CLA · ECA"
legend_names <- function(w) {
  w <- plotly::plotly_build(w)
  merged <- vapply(w$x$data, function(t) !is.null(t$name) && grepl("^\\(.*\\)$", t$name), TRUE)
  if (!any(merged)) return(w)
  w$x$data <- lapply(w$x$data, function(t) {
    if (!is.null(t$name) && grepl("^\\(.*\\)$", t$name)) {
      parts <- strsplit(sub("^\\((.*)\\)$", "\\1", t$name), ",")[[1]]
      t$name <- paste(setdiff(parts, c("1", "NA")), collapse = " · ")
    }
    t
  })
  # the merged title ("Role<br>Expert in") would not fit the entries
  w$x$layout$legend$title$text <- NULL
  w
}

has_source <- function(m) any(vapply(metrics[[m]], function(t) is.data.frame(t) && "source" %in% names(t), TRUE))

metric_tab <- function(m) {
  doc <- strsplit(metric_doc(m), "\n")[[1]]
  tables <- names(Filter(is.data.frame, metrics[[m]]))
  options <- plot_options(m)
  bslib::nav_panel(
    doc[1],
    value = m,
    if (!has_source(m)) {
      shiny::p(shiny::em("This metric has one data source (see Definition); the choice of Zotero or OpenAlex does not apply."))
    },
    bslib::card(
      bslib::card_header("Figure"),
      # one choice: radio buttons above the figure
      lapply(names(Filter(Negate(is_multi), options)), function(o) {
        shiny::radioButtons(paste0(m, "_", o), option_label(o), options[[o]], inline = TRUE)
      }),
      # several choices: a list of check boxes in small text left of the figure
      if (any(vapply(options, is_multi, TRUE))) {
        bslib::layout_columns(
          col_widths = c(2, 10),
          shiny::div(
            class = "plot-multi",
            style = "font-size: 0.8em;",
            shiny::tags$style(".plot-multi .checkbox { margin: 0; } .plot-multi label { line-height: 1.25; }"),
            lapply(names(Filter(is_multi, options)), function(o) {
              shiny::checkboxGroupInput(paste0(m, "_", o), option_label(o), unclass(options[[o]]), unclass(options[[o]]))
            })
          ),
          plotly::plotlyOutput(paste0(m, "_plot"), height = "600px")
        )
      } else {
        plotly::plotlyOutput(paste0(m, "_plot"), height = "600px")
      },
      shiny::uiOutput(paste0(m, "_missing"))
    ),
    bslib::navset_card_tab(
      !!!lapply(tables, function(t) bslib::nav_panel(t, DT::DTOutput(paste0(m, "_", t))))
    ),
    bslib::card(
      bslib::card_header("Definition"),
      shiny::markdown(c(doc[-1], "", paste0("*Code: `R/", m, ".R`, function `", m, "()`.*")))
    )
  )
}

ui <- bslib::page_navbar(
  title = paste0(
    "Literature use in IPBES (v", version, ", data ",
    snapshot$report_repository$release %||% substr(snapshot$report_repository$commit, 1, 7), ")"
  ),
  id = "tab",
  fillable = FALSE,
  header = shiny::tags$script(shiny::HTML(
    "Shiny.addCustomMessageHandler('sources_disabled', function(off) {
       document.querySelectorAll('#src_a input, #src_b input').forEach(function(e) { e.disabled = off; });
       document.querySelectorAll('#src_a, #src_b').forEach(function(e) { e.style.opacity = off ? 0.4 : 1; });
     });"
  )),
  sidebar = bslib::sidebar(
    shiny::conditionalPanel(
      paste0("!", multi_js),
      shiny::radioButtons("src_a", "Source", sources, inline = TRUE),
      shiny::radioButtons("a", "Assessment", choiceNames = with_titles(choices), choiceValues = choices, selected = "All Assessments"),
      shiny::hr(),
      shiny::radioButtons("src_b", "Source", sources, inline = TRUE),
      shiny::radioButtons("b", "Combined with", choiceNames = with_titles(c("(none)", choices)), choiceValues = c("(none)", choices), selected = "(none)")
    ),
    shiny::conditionalPanel(
      multi_js,
      shiny::checkboxGroupInput("multi", "Assessments", choiceNames = with_titles(choices), choiceValues = choices, selected = choices)
    ),
    shiny::p(
      shiny::tags$small(
        "Version ", version, ", results of ", computed, ". ",
        "Snapshot of ", snapshot$date, ". IPBES.LiteratureReport ",
        substr(snapshot$report_repository$commit, 1, 7), ", LOD ",
        substr(snapshot$lod$commit, 1, 7), "."
      )
    )
  ),
  info_tab(),
  !!!c(if (!is.null(lod_checks)) list(lod_tab()), lapply(names(metrics), metric_tab))
)

server <- function(input, output, session) {
  # one row per side: assessment and source, in the order left / right
  sides <- shiny::reactive({
    s <- data.frame(group = c(input$a, input$b), source = c(input$src_a, input$src_b))
    s[s$group != "(none)", ]
  })

  # the source choice applies only to metrics calculated from both sources
  shiny::observeEvent(input$tab, session$sendCustomMessage("sources_disabled", !has_source(input$tab)))

  for (m in names(metrics)) local({
    m <- m
    plot_fun <- get0(paste0("plot_", m), mode = "function")
    shown <- shiny::reactive({
      s <- if (m %in% multi_tabs) data.frame(group = input$multi, source = rep("OpenAlex", length(input$multi))) else sides()
      shiny::validate(shiny::need(nrow(s) > 0, "Select at least one assessment."))
      panels(metrics[[m]], s)
    })
    # selected assessments without data (e.g. no LOD) are named, not dropped silently
    output[[paste0(m, "_missing")]] <- shiny::renderUI({
      s <- shown()$summary$group
      missing <- setdiff(levels(s), as.character(s))
      if (length(missing)) shiny::p(shiny::em(paste0("No data for: ", paste(missing, collapse = ", "), ".")))
    })
    # interactive figure: values on mouse over (the plot's `text` aesthetic
    # where it has one, else all aesthetics)
    output[[paste0(m, "_plot")]] <- plotly::renderPlotly({
      shiny::req(plot_fun)
      args <- list(shown())
      options <- plot_options(m)
      for (o in names(options)) {
        value <- input[[paste0(m, "_", o)]]
        # no check box ticked: none selected; radio buttons not yet set: default
        if (is.null(value) && inherits(options[[o]], "AsIs")) value <- character(0)
        if (!is.null(value)) args[[o]] <- value
      }
      p <- do.call(plot_fun, args)
      if (inherits(p, "plotly")) return(p) # drawn with plotly already (Sankey)
      has_text <- !is.null(p$mapping$text) || any(vapply(p$layers, function(l) !is.null(l$mapping$text), TRUE))
      plotly::ggplotly(p, tooltip = if (has_text) "text" else "all") |>
        # small legend, so that long ones (19 SDG entries) fit without scrolling
        plotly::layout(legend = list(font = list(size = 9), tracegroupgap = 0, itemsizing = "constant")) |>
        (\(w) if (isTRUE(attr(p, "mirror"))) mirror_panels(w) else w)() |>
        legend_names()
    })
    for (t in names(Filter(is.data.frame, metrics[[m]]))) local({
      t <- t
      output[[paste0(m, "_", t)]] <- DT::renderDT({
        d <- shown()[[t]]
        DT::datatable(d, rownames = FALSE, filter = "top", options = list(pageLength = 20, scrollX = TRUE)) |>
          DT::formatRound(names(Filter(is.double, d)), 1)
      })
    })
  })
}

shiny::shinyApp(ui, server)
