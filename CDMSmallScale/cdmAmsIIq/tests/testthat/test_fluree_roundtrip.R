# A factor is stored as text and a whole-number calendar field as an integer,
# so the comparison ignores those type changes and the column order.
expect_same_data <- function(from_ledger, written) {
  written <- as.data.frame(written)
  written[] <- lapply(written, function(x) if (is.factor(x)) as.character(x) else x)
  expect_equal(as.data.frame(from_ledger)[names(written)], written,
               tolerance = 1e-12, ignore_attr = TRUE)
}

test_that("every simulated column is in the variable registry", {
  simulated <- suppressWarnings(simulate_ams_iiq_inputs())
  columns <- unique(unlist(lapply(Filter(is.data.frame, simulated), names)))
  expect_true(all(setdiff(columns, character()) %in% variable_registry_ams_iiq()$r_name))
})

test_that("monitoring data read from Fluree matches what was written", {
  url <- Sys.getenv("CDM_FLUREE_URL")
  skip_if(!nzchar(url), "CDM_FLUREE_URL is not set")
  skip_if_not_installed("novaRush")
  ledger <- sprintf("amsiiq-test/%s-%d", format(Sys.time(), "%Y%m%d%H%M%S"), sample.int(1e6, 1))
  fluree <- suppressWarnings(novaRush::FlureeInstance$new(
    novaRush::setConfig(baseUrl = url, ledger = ledger, create = TRUE)
  )$connect())

  simulated <- suppressWarnings(simulate_ams_iiq_inputs())
  registry <- variable_registry_ams_iiq()
  activity <- "http://example.org/activity/demo-1"
  tables <- Filter(is.data.frame, simulated)
  from_ledger <- list()
  for (table in names(tables)) {
    cdmSemantic::cdm_write_monitoring_data(tables[[table]], registry, activity, fluree, period_col = NULL, table = table)
    from_ledger[[table]] <- cdmSemantic::cdm_read_monitoring_data(activity, registry, fluree, table = table)
    expect_same_data(from_ledger[[table]], tables[[table]])
  }

  expect_equal(
    estimate_emission_reductions_ams_iiq(
      baseline_data = from_ledger$baseline_data,
      project_data = from_ledger$project_data,
      leakage_data = from_ledger$leakage_data,
      group_cols = "building_id"
    ),
    estimate_emission_reductions_ams_iiq(
      baseline_data = simulated$baseline_data,
      project_data = simulated$project_data,
      leakage_data = simulated$leakage_data,
      group_cols = "building_id"
    ),
    tolerance = 1e-12
  )
})
