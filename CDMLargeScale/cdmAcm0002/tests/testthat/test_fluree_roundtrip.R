test_that("every simulated column is in the variable registry", {
  data <- simulate_acm0002_dataset(2, seed = 1)
  expect_setequal(
    setdiff(names(data), variable_registry_acm0002()$r_name), "period"
  )
})

test_that("emission reductions from Fluree match the direct calculation", {
  url <- Sys.getenv("CDM_FLUREE_URL")
  skip_if(!nzchar(url), "CDM_FLUREE_URL is not set")
  skip_if_not_installed("novaRush")
  ledger <- sprintf("acm0002-test/%s-%d", format(Sys.time(), "%Y%m%d%H%M%S"), sample.int(1e6, 1))
  fluree <- suppressWarnings(novaRush::FlureeInstance$new(
    novaRush::setConfig(baseUrl = url, ledger = ledger, create = TRUE)
  )$connect())

  simulated <- simulate_acm0002_dataset(6, seed = 2024)
  registry <- variable_registry_acm0002()
  activity <- "http://example.org/activity/solar-1"
  cdmSemantic::cdm_write_monitoring_data(simulated, registry, activity, fluree)
  monitoring <- cdmSemantic::cdm_read_monitoring_data(activity, registry, fluree)

  expect_equal(monitoring, simulated, tolerance = 1e-12)
  expect_equal(
    estimate_emission_reductions_acm0002(monitoring),
    estimate_emission_reductions_acm0002(simulated),
    tolerance = 1e-12
  )
})
