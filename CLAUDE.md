# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this repo is

Analysis for a paper on how IPBES assessments use literature. A `targets` pipeline ([_targets.R](_targets.R)) computes metrics per assessment (Zotero group) plus "All IPBES" and renders the Supplementary Material (Quarto, HTML only) to `output/reports/` (to be published as GitHub Pages). Not a package: `_targets.R` sources every `R/*.R`.

**Main rule: every metric must be easy to review by people.** One metric = one file `R/met_<area>_<name>.R` (areas: `bib`, `ilk`, `content`, `use`) with a roxygen block written for readers (it is shown in the report by `metric_doc()`), one target (named without `met_`), one report section, and its tables as CSV in `output/reports/data/`. A metric takes `data` (list: `groups`, `zotero`, `works`, `lod`) and returns a list of tibbles with `summary` and `items` (the rows behind the summary); `plot_<metric>(result)` in the same file draws the figure. List it under `metrics` in [input/config.yaml](input/config.yaml). Use `with_all()` ([R/read_data.R](R/read_data.R)) for the "All IPBES" rows and say in the roxygen block whether duplicates across assessments count once.

## Layout

- `input/`: [config.yaml](input/config.yaml), the snapshot, gold standards (`gold/`), report sources (`supplement.qmd`, `_metric.qmd`).
- `output/`: everything produced; only `output/reports/` is in git.
- Snapshot `input/snapshot/` (Zotero CSVs + OpenAlex works copied from `../IPBES.LiteratureReport/output`, LOD TTL files from `IPBES-Data/IPBES_LOD`): changed only by `update_snapshot()` ([R/update_snapshot.R](R/update_snapshot.R)), called by hand. Data files are git-ignored; `snapshot.json` (sources, commits, versions, MD5 per file) is in git and `check_snapshot()` stops the pipeline when files don't match.

## Data notes

- Zotero columns via `make.names()` (`Item.Type`, `Publication.Year`); all strings, empty = `""`. `doi` = valid lower-case DOI (OpenAlex's DOI where the report repo's DOI check found one).
- OpenAlex works: one row per work and group; `authorships`, `funders` are list columns.
- LOD ([R/read_lod.R](R/read_lod.R), rdflib + SPARQL): the `ipbes:` prefix is `http://ontology.ipbes.net/report` without trailing slash (predicates like `…/reportSubChapter`). References link to Zotero items via `owl:sameAs` (group id + key) and to every subchapter citing them; persons have roles `cl`, `la`, `ca`, `fl`, `re`, `cs`.

## Planned (see the plan in the first commit message / issues)

Baselines (OpenAlex `works_count` per journal/institution/funder, `group_by` for OA and types), funders, institutions, chapters from Zotero tags, ILK metrics, SDG/topics/keywords, study sites, LLM classifiers (model chosen later; output for review in `output/review/`, gold standard in `input/gold/`), Indigenous territories (by country or continent first).

## Conventions

R packages via renv (same repositories as IPBES.LiteratureReport: p3m CRAN, openalexpro and rkrug r-universe). Version in [VERSION](VERSION), changes in [CHANGELOG.md](CHANGELOG.md). Private GitHub repo `rkrug/Literature-use-in-IPBES`.
