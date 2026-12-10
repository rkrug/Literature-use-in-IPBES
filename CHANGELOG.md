# Changelog

## 0.2.3

- New metric most cited authors (`met_bib_cited_authors`, OpenAlex authors of the references): the 100 most cited authors per assessment, with their roles in IPBES assessments (LOD; matched by first and last name), shown as the top 20 bars with, left in the same rows, a matrix of the assessments (columns, in order of time) giving the author's roles there (abbreviations, coloured by the highest role; the citing assessment's column shaded) and a filter of the roles shown; table `own_authors` with the share of references that have an author of the citing assessment, and of any assessment.
- The LOD checks tab is again in the local app only (not deployed).
- App: legend entries of figures with several mapped aesthetics read "CLA · ECA" instead of plotly's "(CLA,ECA,1)".
- Citations in the assessment: counted by subchapters or by chapters (subchapters are divided to different depths in different assessments, chapters compare better); new views of the 20 most cited references of the selected assessments, and of their OpenAlex citations by how often the assessment cites them; `items` gains `author`, `chapters` and `cited_by_count`, `summary` gains `mean_chapters` and `several_chapters`.

## 0.2.2

- The Nature Futures Framework (NFF) is no longer counted in All Assessments (`in_total: false`), as it is not an assessment.
- The Info tab of the app and the Data section of the report name the groups left out of All Assessments at the top.
- New metric authors of the assessments (`met_use_experts`, from the LOD): co-chairs, CLAs, LAs, CAs, fellows and review editors of the assessments counted in All Assessments, as roles per assessment, overlap of the people between assessments (Euler/UpSet), or a Sankey of the people in more than one assessment, from their role in one to their role in the next, in order of time; check boxes select the roles shown. People are matched by name, as the LOD identifiers differ between assessments; PPA and SCM have no name fields (name from the identifier).
- App: a plot function can return a plotly figure (used as it is, without `ggplotly()`): the Sankey, whose nodes can be moved and whose links are highlighted on mouse over.
- Internal tab "LOD checks" in the local app (target `lod_checks`, `check_lod()`): inconsistencies of the LOD per assessment (identifier formats, role labels, chapter formats, missing roles and names, `//items/` links, references not in Zotero, Zotero items not in the LOD, subchapters ending with a dot). Cells to fix or check are red. Not in the report, and not deployed.
- The overlap figure takes the unit it counts (`unit`), for its labels.
- UpSet chart (overlap of references and of people): the total of each assessment next to its name, as the bars count only the references (people) in exactly the marked assessments.
- `read_lod()`: keeps the Zotero link as written (`zotero`); its documentation said `country` is an ISO code, it is the country name.

## 0.2.1

- Data overview: new column `duplicates` (Zotero items whose DOI is also in another item of the library; for All Assessments the items not counted because their DOI is already counted), and the definition explains that single assessments count every Zotero item while All Assessments counts each DOI once.

## 0.2.0

- Snapshot of IPBES.LiteratureReport v0.8.0. openalexPro 0.20.0 (0.14.1 is no longer on r-universe); `RemoteSubdir` removed from openalexStandard in `renv.lock`, as Posit Connect Cloud applies it to the r-universe package and fails.
- App redeployed to Posit Connect Cloud as a new, public app (Publisher config `Literature use in IPBES-LBUE`).
- App: the sidebar shows the version (`VERSION`, now deployed with the app) and when the results were computed.
- Overlap of references: new table `references`, one row per reference (author, year, title, DOI or Zotero key), with the number of assessments citing it and their names, most widely cited first; in the app limited to the references cited in the selected assessments.
- Fix: reading the OpenAlex works failed with snapshot v0.8.0 (new field `contributor_roles` in `authorships` in some groups); only the fields the metrics use are kept.

- Author countries: as a map (new default) or bars, and for all or only the corresponding authors.
- New metrics: funders (top funders; funder countries as a map), funded works (one, several or no funder), institution types (education, facility, government, ...), topics (OpenAlex primary topic as domain, field, subfield or topic; heatmap of the 30 largest across the assessments), keywords (heatmap of the 30 largest), field-weighted citation impact (boxplot, world average marked).
- `update_snapshot()` looks up the country of the funders in OpenAlex (`funders.csv` in the snapshot); `rev` accepts `"latest"`.
- New dependency: `maps` (country outlines).

- Top-20 charts (countries, journals, document types, language): names shortened to 40 characters (full name on mouse-over); in the app, the labels of the second panel are at its right, as plotly squeezed side-by-side panels with long labels.

- Overlap of references: choice of Euler diagram or UpSet chart (Euler only for 2 to 5 groups), and order of the groups by size (references only in that group).

- New metric overlap of references (by DOI) between the selected assessments, All Assessments included: area-proportional Euler diagram (eulerr) for two to five, UpSet chart for more; table of the pairwise overlap.

- The assessments are defined by the snapshot: `update_snapshot()` adds new ones to the configuration and removes those no longer in the data (`snapshot$exclude` for test libraries); `year` (approval) and `title` per group; groups sorted by year everywhere; titles shown on mouse over in the app.

- App: interactive figures (plotly) with values on mouse over; SDG selector (check boxes left of the figure): unselected SDGs are shown together as "other SDGs", sorting by the selected SDGs.

- New metric Sustainable Development Goals (OpenAlex): share of each SDG per assessment, counting only the first (highest score) or all SDGs of a work; sortable by the share with an SDG or of SDG 14 and 15.

- "All IPBES" is renamed "All Assessments". In the charts with one bar per assessment, its bar is framed.

- App: open access, items without DOI and citations in the assessment take any number of assessments (check boxes); selected assessments without data (e.g. without LOD) are named under the figure. Their figures can be sorted (option `sort` of the plot functions: none, or by the length of a coloured part of the bars).
- Info tab in the app and Data section of the report: per assessment the Zotero references, references in the LOD and found in OpenAlex, references with DOI, with an explanation of the three sources (`data_overview()`, target `overview`).
- `update_snapshot()` reports its progress.
- Zotero and OpenAlex as sources: journals and theses are now calculated from both; new metrics from both: publication years, document types, authors per reference, language; new metric citation counts (references per assessment from both, citations received from OpenAlex). In the app, each of the two sides has its own source (Zotero or OpenAlex).
- Zotero child items (annotations, notes, attachments) are no longer counted as references (1193 annotations, mostly TCA).
- In "All Assessments", Zotero items with the same DOI count once in the new and changed metrics.
- The report shows All Assessments in the figures (one panel per source), and long summary tables only for All Assessments (all in the CSV).
- Posit Connect Cloud: deployment configuration in `.posit/` (uploads `R/` and the results from the targets store).
- Shiny app (`app.R`): one tab per metric with figure, tables and definition; one assessment, or two side by side (the same one twice is shown twice). The plot functions take `groups`; author countries and journals also `order`: each panel its own top 20, or the same 20 in both, sorted combined, as left or as right.
- `update_snapshot()`: `source = "github"` downloads the data of IPBES.LiteratureReport from its release asset `snapshot_data.zip`; `rev` fixes the release, tag, branch or commit of IPBES.LiteratureReport and of the IPBES LOD. The new snapshot replaces the old one only when complete.

## 0.1.0

- Project set up: snapshot of Zotero, OpenAlex and IPBES LOD data (`update_snapshot()`), targets pipeline, Supplementary Material with one section per metric.
- Metrics: author countries, journals, open access, theses, items without DOI and grey literature, citations per reference in the LOD.
