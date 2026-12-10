# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this repo is

Analysis for a paper on how IPBES assessments use literature. A `targets` pipeline ([_targets.R](_targets.R)) computes metrics per assessment (Zotero group) plus "All Assessments" and renders the Supplementary Material (Quarto, HTML only) to `output/reports/` (to be published as GitHub Pages). Not a package: `_targets.R` sources every `R/*.R`.

## Commands

From R in the repo root (renv activates via `.Rprofile`; `renv::restore()` in a new working copy):

```r
targets::tar_make()                 # run the pipeline (~2.5 min from scratch; met_bib_countries ~45 s)
targets::tar_visnetwork()           # DAG
shiny::runApp()                     # app.R: the results as a Shiny app (reads the targets store)
targets::tar_read(metrics)          # all metric results, named by function
targets::tar_read(bib_theses)       # one metric (target name = function name without "met_")

# refresh the input data (by hand, never in the pipeline):
for (f in list.files("R", "[.]R$", full.names = TRUE)) source(f)
update_snapshot()                   # then tar_make()
```

There are no tests. Check a metric by comparing a group with IPBES.LiteratureReport where the definition is the same (e.g. PAND: `met_prof_oa`, `met_prof_countries` in `~/GitHub/IPBES-Data/IPBES.LiteratureReport/output/metrics/IPBES_PAND_2499181.rds` match `bib_oa`, `bib_countries`).

## Main rule: every metric must be easy to review by people

- One metric = one file `R/met_<area>_<name>.R` (areas: `bib`, `ilk`, `content`, `use`), listed under `metrics` in [input/config.yaml](input/config.yaml). `_targets.R` makes one target per entry.
  - The target name is the function name without `met_`, because a target named like a function it calls would depend on itself.
- The roxygen block is the published definition. `metric_doc()` ([R/render_report.R](R/render_report.R)) shows it in the report, so write it for readers. Say how "All Assessments" treats works cited in several assessments.
- Signature `met_x(data)`. `data` is a list with `groups`, `zotero`, `works`, `lod` and `funders`.
  - It returns a list of tibbles: `summary` (shown as a table) and `items` (the rows behind it), plus optional further tables.
  - Every tibble is written as CSV to `output/reports/data/<metric>_<table>.csv` and linked from the report.
  - `plot_met_<area>_<name>(result, <options>)` in the same file draws the figure (optional; `_metric.qmd` and `app.R` find it with `get0(paste0("plot_", m))`, so the full function name including `met_` is required). It draws every `group` in `result`, one panel or bar each, in the order of the factor levels: the caller selects them with `panels()` first.
  - Options are arguments whose default is a choice of values, used with `match.arg()` (e.g. `order = bar_orders`, `view = c("Label" = "value", ...)`). The app shows them as radio buttons above the figure; the report uses the first value. A default wrapped in `I()` (e.g. `sdgs = sdg_choices`) is a multiple choice: check boxes left of the figure, all ticked at first; the function gets the ticked values.
  - The app draws the figures with `plotly::ggplotly()`: give the plot a `text` aesthetic (in `ggplot(aes(...))`) for the mouse-over text, and name colour groups by their labels (factor labels, not `scale_*(labels = )`, which plotly ignores). No infinite positions (`Inf`) in layers. Top-n bar charts use `top_bars()` and `order` (`separate`, `combined`, `first`, `second`).
- **Sources:** a metric calculated from Zotero and OpenAlex has a column `source` (`Zotero`, `OpenAlex`) in every table (also where a table has only one source). Build its rows with `both_sources(zotero, openalex, groups)`, with `id` = `item_id` (Zotero: the DOI, else `<group> <Key>`) and the OpenAlex work id. Metrics with one source (countries, OA, items without DOI, LOD citations) have no `source` column, and the app says the source choice does not apply.
- **Panels:** `panels(result, sides)` ([R/render_report.R](R/render_report.R)) limits every table to the sides (data frame `group`, `source`) and relabels `group` as `<group> · <source>` (or `<group>` for one-source metrics; repeated labels get ` (2)`). A table without `group` but with `assessments` (one row per reference, groups separated by ", ") keeps the rows cited in one of the sides. The app passes the two sidebar selections; the report passes All Assessments with each source of the metric.
- **App** ([app.R](app.R)): an Info tab (target `overview` from `data_overview()` in [R/data_overview.R](R/data_overview.R): references, DOIs, OpenAlex and LOD counts per assessment; its roxygen block explains the sources and is also the report's Data section), then one tab per metric (figure, tables, definition), built from `metrics`, `metric_doc()` and the plot function's options, so a new metric needs no change there. Objects the app reads must be listed in the Posit config in `.posit/publish/`. Metrics drawn as one bar per assessment are listed in `multi_tabs` in `app.R`: their tabs show check boxes for any number of assessments instead of the two sides. Selected assessments without data are named under the figure. A plot function may return a plotly figure (the Sankey of `met_use_experts`: movable nodes, highlighted links), used without `ggplotly()`; the report shows only the first view, so it never prints one. The tab "LOD checks" (target `lod_checks`, [R/check_lod.R](R/check_lod.R)) is internal: shown only where the target exists, so it is deliberately not in the Posit file list, nor in the report.
- Use `with_all(x, groups, id)` ([R/read_data.R](R/read_data.R)) to add the "All Assessments" rows. Groups with `in_total: false` in the config (the ILK library, the workshop reports PAND and IPCC, the Nature Futures Framework NFF) are left out. `id` deduplicates across groups.

## Layout

- `input/`: everything the pipeline reads:
  - [config.yaml](input/config.yaml): groups and the metric list;
  - the snapshot;
  - the report sources: `supplement.qmd`, plus `_metric.qmd`, the child rendered once per metric;
  - later, the human gold standards in `gold/`.
- `output/`: everything produced. Only `output/reports/` is in git.
- **Assessments** are those in the snapshot data (`IPBES_<name>_<id>` folders). `update_snapshot()` updates `groups:` in the config (`merge_groups()`, `write_groups()`): new ones added with `year`/`title` null, missing ones removed, existing entries untouched; `snapshot$exclude` skips non-assessment libraries (`Safe_Edit_Test`). Groups are sorted by `year`, then name; that order is used everywhere (factor levels). `title` is the mouse-over in the app's selectors.
- **Snapshot** `input/snapshot/`: changed only by `update_snapshot()` ([R/update_snapshot.R](R/update_snapshot.R)). It holds:
  - the Zotero CSVs, OpenAlex works and DOI checks of IPBES.LiteratureReport:
    - `source = "local"` (default): copied from `output/` of the working copy set in the config (run `tar_make()` there first, or the data is old);
    - `source = "github"`: from the release asset `snapshot_data.zip` (a zip of `zotero_groups/`, `zotero_works/`, `doi_check/` of its `output/`; that data is not in its git);
  - the TTL files of `IPBES-Data/IPBES_LOD` (without `Archive/`), via the GitHub API;
  - `funders.csv`: the country of every funder of the works, looked up in OpenAlex (`lookup_funders()`, ~3 min; the works give only id and name).
  - `rev = c(report = , lod = )` pins a release, tag, branch or commit per repository. `report` needs `source = "github"`, and a commit or tag must have a release.
  - The new snapshot is built in `input/snapshot.new/` and replaces the old one only when complete.
  - The data files are git-ignored. `snapshot.json` (sources, commits, versions, counts, MD5 per file) is in git, and `check_snapshot()` stops the pipeline when the files don't match it.
- **Report:** `render_report()` renders `input/supplement.qmd` into `input/index.html` (self-contained) and moves it to `output/reports/index.html`. The qmd reads the results with `targets::tar_read()` and sources `R/`.

## Data notes

- **Zotero:** column names via `make.names()` (`Item.Type`, `Publication.Year`). All columns are strings; empty is `""`. `doi` is the valid lower-case DOI, or OpenAlex's DOI where the report repo's DOI check found one. Child items (`annotation`, `note`, `attachment`: empty PDF highlights, 1161 of them in TCA) are dropped when reading. Fields are messy: `Language` in many spellings (`language_code()` in [R/met_bib_language.R](R/met_bib_language.R)), `Author` sometimes "X et al.".
- **R from Claude's shell:** prefix `LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8`, otherwise renv writes octal escapes into `renv.lock` (invalid JSON, breaks the Posit deploy).
- **OpenAlex works:** one row per work and group. `authorships`, `funders`, `keywords` and `sdgs` are list columns; `domain`/`field`/`subfield`/`topic` are the primary topic. The parquet files have 55 columns; `read_works_all()` reads only those the metrics use.
- **Maps:** `country_map()` ([R/render_report.R](R/render_report.R)) draws countries (ISO alpha-2) with the outlines of the package `maps` (no `sf`: keeps the Posit deploy free of GDAL). Heatmaps of the top labels across assessments: `top_heatmap()`.
- **LOD** ([R/read_lod.R](R/read_lod.R)): rdflib.
  - Read all triples with one SPARQL query and select in R: SPARQL joins or filters in redland take minutes per file.
  - The `ipbes:` prefix is `http://ontology.ipbes.net/report` without a trailing slash, so predicates look like `…/reportSubChapter`.
  - References link to Zotero items via `owl:sameAs <http://zotero.org/groups/<id>/items/<key>>` (PPA writes `//items/`), and to every subchapter that cites them. The LOD does not record how often a reference is cited within one subchapter.
  - Persons have the roles `cl`, `la`, `ca`, `fl`, `re` and `cs`.
  - Person identifiers differ between assessments (`Arneth_Almut`, `arneth_almut`, `Jane_Memmott`), and PPA and SCM have no name fields: match people with `expert_name()` and `expert_id()` ([R/met_use_experts.R](R/met_use_experts.R)).
  - The assessment of a LOD file is the start of its file name (`AFA_v01.ttl`, `lod_group()`).

## Planned

- Baselines: OpenAlex `works_count` per journal, institution and funder; `group_by` for OA status and work types, restricted to the same years.
- Funders: baseline (`works_count` per funder); top institutions.
- Chapters from Zotero tags. The formats differ per group (`Chapter 3`, `A_GA_Ch3`), so they need regex rules per group in the config.
- ILK metrics. The ILK library is group 2344322, tagged `A_<assessment>`.
- Study sites.
- LLM classifiers: one interface in `R/classify.R`, model chosen later. Output for review goes to `output/review/`, the gold standard to `input/gold/`.
- Indigenous territories, by country or continent first.

## Conventions

- renv uses the same repositories as IPBES.LiteratureReport: p3m CRAN, and the openalexpro and rkrug r-universes.
- Version in [VERSION](VERSION), changes in [CHANGELOG.md](CHANGELOG.md).
- Private GitHub repo `rkrug/Literature-use-in-IPBES`. Work on `dev`, merge to `main`.
- `gh` is blocked on this machine; use the GitHub API with the git credential token.
