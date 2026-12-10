# Pipeline of the analysis "Literature use in IPBES". Run with targets::tar_make().
#
# Input: input/config.yaml and the snapshot in input/snapshot/ (made by
# update_snapshot(), by hand). Output: the Supplementary Material in
# output/reports/ (index.html, data/ with the rows behind each metric).

library(targets)

for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

# One target per metric, named like the function without "met_"
metric_names <- yaml::read_yaml("input/config.yaml")$metrics
metric_targets <- lapply(metric_names, function(m) {
  tar_target_raw(sub("^met_", "", m), call(m, quote(data)))
})

list(
  tar_target(config_file, "input/config.yaml", format = "file"),
  tar_target(config, yaml::read_yaml(config_file)),
  tar_target(groups, read_groups(config)),

  # the snapshot: every file is tracked; stops if it doesn't match snapshot.json
  tar_target(
    snapshot_files,
    list.files("input/snapshot", recursive = TRUE, full.names = TRUE),
    format = "file",
    cue = tar_cue("always")
  ),
  tar_target(snapshot, check_snapshot("input/snapshot/snapshot.json", snapshot_files)),

  tar_target(zotero, {
    snapshot
    read_zotero_all(groups)
  }),
  tar_target(works, {
    snapshot
    read_works_all(groups)
  }),
  tar_target(lod, read_lod(grep("\\.ttl$", snapshot_files, value = TRUE))),
  tar_target(funders, {
    snapshot
    read_funders()
  }),

  tar_target(data, list(groups = groups, zotero = zotero, works = works, lod = lod, funders = funders)),

  metric_targets,
  tar_target_raw(
    "metrics",
    as.call(c(quote(list), stats::setNames(lapply(sub("^met_", "", metric_names), as.symbol), metric_names)))
  ),

  # the Info tab of the app and the Data section of the report (target name
  # differs from the function: a target named like a function it calls would
  # depend on itself)
  tar_target(overview, data_overview(data, snapshot)),

  # internal: inconsistencies in the LOD, a tab of the local app only (not
  # deployed, not in the report)
  tar_target(lod_checks, check_lod(data)),

  tar_target(metric_code, file.path("R", c(paste0(metric_names, ".R"), "data_overview.R")), format = "file"),
  tar_target(report_files, c("input/supplement.qmd", "input/_metric.qmd"), format = "file"),
  tar_target(
    report,
    render_report(metrics, snapshot, overview, metric_code, report_files),
    format = "file"
  )
)
