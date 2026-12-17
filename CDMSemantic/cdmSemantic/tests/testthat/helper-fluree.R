# Integration tests run only when CDM_FLUREE_URL names a Fluree server
# (tools/fluree_demo.sh start prints the value to use).
local_demo_fluree <- function() {
  url <- Sys.getenv("CDM_FLUREE_URL")
  testthat::skip_if(!nzchar(url), "CDM_FLUREE_URL is not set")
  suppressWarnings(testthat::skip_if_not_installed("novaRush"))
  ledger <- sprintf("cdm-test/%s-%d", format(Sys.time(), "%Y%m%d%H%M%S"), sample.int(1e6, 1))
  suppressWarnings(novaRush::FlureeInstance$new(
    novaRush::setConfig(baseUrl = url, ledger = ledger, create = TRUE)
  )$connect())
}
