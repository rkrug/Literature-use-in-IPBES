# Literature use in IPBES

Analysis of the literature cited in the IPBES assessments, for a paper. A
`targets` pipeline calculates one metric per assessment (Zotero group), plus
"All Assessments", and renders the Supplementary Material to `output/reports/`.

## Run

```r
renv::restore()        # once, in a new working copy
targets::tar_make()    # run the pipeline
targets::tar_visnetwork()
```

The report is `output/reports/index.html`. The tables behind each metric are
in `output/reports/data/` as CSV.

The same results as a Shiny app, with one tab per metric and a choice of one
assessment, or two side by side, each from Zotero or OpenAlex where the metric
has both (after `tar_make()`):

```r
shiny::runApp()
```

## Data

All metrics use one snapshot in `input/snapshot/`:

- the Zotero CSV export and the OpenAlex works of each group, copied from
  `output/` of [IPBES.LiteratureReport](https://github.com/IPBES-Data/IPBES.LiteratureReport);
- the IPBES Linked Open Data (TTL) from
  [IPBES-Data/IPBES_LOD](https://github.com/IPBES-Data/IPBES_LOD).

The snapshot is only changed by calling `update_snapshot()` (in
`R/update_snapshot.R`), never by the pipeline:

```r
for (f in list.files("R", "[.]R$", full.names = TRUE)) source(f)
update_snapshot()      # then targets::tar_make()
```

By default the Zotero and OpenAlex data are copied from a local working copy
of IPBES.LiteratureReport (run its `tar_make()` first). With
`source = "github"` they are downloaded from the release asset
`snapshot_data.zip` of IPBES.LiteratureReport instead. `rev` fixes the
revision (release, tag, branch or commit) of each repository:

```r
update_snapshot(source = "github", rev = c(report = "v0.6.0", lod = "v1.0"))
```

Without `rev`, the latest release of IPBES.LiteratureReport and the current
commit of the LOD are used.

The data files are not in git (about 330 MB). `input/snapshot/snapshot.json`
is: it records the sources, commits, versions, counts and an MD5 checksum per
file, and the pipeline stops if the files don't match it.

## Metrics

One function per metric in `R/met_<area>_<name>.R`, listed under `metrics` in
`input/config.yaml`. The roxygen block of each function is its published
definition (shown in the report). Each returns a list of tables with at least
`summary` (one row per group, or group and category) and `items` (the rows the
summary is calculated from); an optional `plot_<metric>()` in the same file
draws its figure.
