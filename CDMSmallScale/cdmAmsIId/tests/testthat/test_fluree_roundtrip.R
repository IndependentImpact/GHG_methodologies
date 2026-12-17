# A factor is stored as text and a whole-number calendar field as an integer,
# so the comparison ignores those type changes and the column order.
expect_same_data <- function(from_ledger, written) {
  written <- as.data.frame(written)
  written[] <- lapply(written, function(x) if (is.factor(x)) as.character(x) else x)
  expect_equal(as.data.frame(from_ledger)[names(written)], written,
               tolerance = 1e-12, ignore_attr = TRUE)
}

test_that("every simulated column is in the variable registry", {
  simulated <- suppressWarnings(simulate_ams_iid_dataset())
  columns <- unique(unlist(lapply(list(data = simulated), names)))
  expect_true(all(setdiff(columns, character()) %in% variable_registry_ams_iid()$r_name))
})

test_that("monitoring data read from Fluree matches what was written", {
  url <- Sys.getenv("CDM_FLUREE_URL")
  skip_if(!nzchar(url), "CDM_FLUREE_URL is not set")
  skip_if_not_installed("novaRush")
  ledger <- sprintf("amsiid-test/%s-%d", format(Sys.time(), "%Y%m%d%H%M%S"), sample.int(1e6, 1))
  fluree <- suppressWarnings(novaRush::FlureeInstance$new(
    novaRush::setConfig(baseUrl = url, ledger = ledger, create = TRUE)
  )$connect())

  simulated <- suppressWarnings(simulate_ams_iid_dataset())
  registry <- variable_registry_ams_iid()
  activity <- "http://example.org/activity/demo-1"
  cdmSemantic::cdm_write_monitoring_data(simulated, registry, activity, fluree, period_col = NULL)
  from_ledger <- cdmSemantic::cdm_read_monitoring_data(activity, registry, fluree)
  expect_same_data(from_ledger, simulated)

  expect_equal(
    estimate_emission_reductions_ams_iid(
      baseline_data = from_ledger,
      project_data = from_ledger,
      leakage_data = from_ledger,
      group_cols = "facility_id",
      project_args = list(electricity_col = "electricity_emissions_tco2e"),
      leakage_args = list(leakage_col = "leakage_emissions_tco2e")
    ),
    estimate_emission_reductions_ams_iid(
      baseline_data = simulated,
      project_data = simulated,
      leakage_data = simulated,
      group_cols = "facility_id",
      project_args = list(electricity_col = "electricity_emissions_tco2e"),
      leakage_args = list(leakage_col = "leakage_emissions_tco2e")
    ),
    tolerance = 1e-12
  )
})
