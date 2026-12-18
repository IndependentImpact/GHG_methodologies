# A small package with the three ways a workflow is written in practice: a
# chain of named results, equations inside mutate(), and do.call().
local_demo_package <- function(env = parent.frame()) {
  skip_if_not_installed("pkgload")
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "R"))
  writeLines(c("Package: wfdemo", "Version: 0.0.1", "Title: Demo", "Description: Demo.",
               "License: MIT"), file.path(dir, "DESCRIPTION"))
  writeLines(c(
    "export(calculate_baseline, calculate_project, calculate_reductions,",
    "       calculate_total, calculate_unused, aggregate_periods,",
    "       estimate_reductions, estimate_by_period, estimate_indirect)"
  ), file.path(dir, "NAMESPACE"))
  writeLines(c(
    "helper <- function(x) x",
    "calculate_baseline <- function(data, factor = 2) {",
    "  data$baseline <- helper(data$activity * factor); data[c('site', 'baseline')]",
    "}",
    "calculate_project <- function(data, factor = 1) {",
    "  data$project <- data$activity * factor; data[c('site', 'project')]",
    "}",
    "calculate_reductions <- function(baseline, project) {",
    "  out <- merge(baseline, project, by = 'site')",
    "  out$reductions <- out$baseline - out$project; out",
    "}",
    "calculate_total <- function(a, b) a - b",
    "calculate_unused <- function(x) x",
    "aggregate_periods <- function(data) {",
    "  transform(data, total = calculate_total(activity, losses))",
    "}",
    "estimate_reductions <- function(data, baseline_factor = 2) {",
    "  baseline <- calculate_baseline(data, factor = baseline_factor)",
    "  project <- calculate_project(data)",
    "  calculate_reductions(baseline = baseline, project = project)",
    "}",
    "estimate_by_period <- function(data) {",
    "  aggregated <- aggregate_periods(data)",
    "  data.frame(grand_total = sum(aggregated$total))",
    "}",
    "estimate_indirect <- function(data) {",
    "  baseline <- do.call(calculate_baseline, c(list(data = data), list()))",
    "  calculate_reductions(baseline, calculate_project(data))",
    "}"
  ), file.path(dir, "R", "code.R"))
  pkgload::load_all(dir, quiet = TRUE, export_all = FALSE)
  withr::defer(pkgload::unload("wfdemo"), envir = env)
  data.frame(site = c("a", "b", "c"), activity = c(10, 20, 30), losses = c(1, 2, 3))
}

links <- function(graph) {
  label <- stats::setNames(graph$nodes$label, graph$nodes$id)
  paste(label[graph$edges$from], label[graph$edges$to], sep = " > ")
}

test_that("a chain of named results is read from the code", {
  local_demo_package()
  graph <- .workflow_graph(
    .static_analysis_of("wfdemo", "estimate_reductions")$state$nodes,
    .static_analysis_of("wfdemo", "estimate_reductions")$state$edges, "wfdemo"
  )
  expect_setequal(
    graph$nodes$label[graph$nodes$kind == "function"],
    c("calculate_baseline", "calculate_project", "calculate_reductions")
  )
  expect_true(all(c(
    "data > calculate_baseline", "baseline_factor > calculate_baseline",
    "calculate_baseline > baseline", "baseline > calculate_reductions",
    "project > calculate_reductions", "calculate_reductions > result"
  ) %in% links(graph)))
  expect_equal(graph$edges$label[links(graph) == "baseline_factor > calculate_baseline"], "factor")
  expect_equal(graph$nodes$kind[graph$nodes$label == "baseline_factor"], "parameter")
  expect_false("helper" %in% graph$nodes$label)
})

test_that("equations inside another function's mutate() are found and named", {
  local_demo_package()
  analysis <- .static_analysis_of("wfdemo", "estimate_by_period")
  graph <- .workflow_graph(analysis$state$nodes, analysis$state$edges, "wfdemo")
  expect_true(all(c(
    "activity > calculate_total", "losses > calculate_total",
    "calculate_total > total", "total > result"
  ) %in% links(graph)))
  expect_equal(unique(graph$nodes$group[graph$nodes$label == "calculate_total"]), "aggregate_periods")
  expect_length(analysis$state$unnamed, 0L)
})

test_that("the lint reports what the code hides", {
  local_demo_package()
  analysis <- .static_analysis_of("wfdemo", "estimate_indirect")
  expect_equal(analysis$state$indirect, "calculate_baseline")
  expect_equal(unname(sub("^out:(.*)#[0-9]+$", "\\1", analysis$state$unnamed)), "calculate_project")

  lint <- cdm_workflow_lint("wfdemo")
  expect_named(lint, c("package", "issue", "detail"))
  expect_true("calculate_unused" %in% lint$detail[lint$issue == "Equation not reached from the estimator"])
})

test_that("a run is recorded and linked through the columns it produces", {
  data <- local_demo_package()
  graph <- cdm_workflow_trace(wfdemo::estimate_reductions(data, baseline_factor = 3), "wfdemo")
  expect_setequal(
    graph$nodes$label[graph$nodes$kind == "function"],
    c("calculate_baseline", "calculate_project", "calculate_reductions")
  )
  expect_true(all(c(
    "data > calculate_baseline", "factor = 3 > calculate_baseline",
    "calculate_baseline > baseline", "baseline > calculate_reductions",
    "project > calculate_reductions", "calculate_reductions > reductions"
  ) %in% links(graph)))
  expect_false("site > calculate_reductions" %in% links(graph))
  # Tracing is removed afterwards.
  expect_false(inherits(get("calculate_baseline", asNamespace("wfdemo")), "functionWithTrace"))
})

test_that("vector results are named by the column they end up in", {
  data <- local_demo_package()
  graph <- cdm_workflow_trace(wfdemo::estimate_by_period(data), "wfdemo")
  expect_true(all(c(
    "data > calculate_total", "calculate_total > total", "total > grand_total"
  ) %in% links(graph)))
})

test_that("a graph is drawn and exported", {
  data <- local_demo_package()
  graph <- cdm_workflow_trace(wfdemo::estimate_reductions(data), "wfdemo")

  ttl <- cdm_workflow_ttl(graph)
  expect_true(any(grepl("a p-plan:Plan, prov:Plan", ttl, fixed = TRUE)))
  expect_equal(sum(grepl("a p-plan:Step", ttl, fixed = TRUE)), 3L)
  expect_true(any(grepl("p-plan:isOutputVarOf <http://independentimpact.org/methodology/wfdemo/workflow/step/calculate-baseline", ttl, fixed = TRUE)))
  bare <- cdm_workflow_ttl(graph, plan = FALSE)
  expect_false(any(grepl("Plan", bare, fixed = TRUE)))
  expect_equal(sum(grepl("a p-plan:Step", bare, fixed = TRUE)), 3L)
  skip_if_not_installed("rdflib")
  file <- withr::local_tempfile(fileext = ".ttl")
  cdm_workflow_ttl(graph, file)
  expect_gt(length(rdflib::rdf_parse(file, format = "turtle")), 20L)

  skip_if_not_installed("visNetwork")
  widget <- cdm_workflow_widget(graph)
  expect_s3_class(widget, "visNetwork")
  expect_equal(nrow(widget$x$nodes), nrow(graph$nodes))
  expect_equal(nrow(widget$x$edges), nrow(graph$edges))

  viewer <- stats::setNames(widget$x$nodes$viewer, graph$nodes$kind)
  expect_true(all(grepl("<table", viewer[names(viewer) == "dataset"], fixed = TRUE)))

  static <- cdm_workflow_static("wfdemo")
  expect_false(any(nzchar(cdm_workflow_widget(static)$x$nodes$viewer[static$nodes$kind != "function"])))
  input <- static$nodes$label[static$nodes$kind == "dataset"][[1L]]
  shown <- cdm_workflow_widget(static, data = stats::setNames(list(list(days_col = "days")), input))
  expect_match(shown$x$nodes$viewer[static$nodes$label == input], "days_col", fixed = TRUE)
})
