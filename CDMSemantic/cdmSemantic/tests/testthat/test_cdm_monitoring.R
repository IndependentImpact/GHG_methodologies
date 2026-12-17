demo_registry <- data.frame(
  r_name = c("generation_mwh", "emission_factor", "never_measured"),
  ontology_iri = paste0("http://independentimpact.org/methodology/Demo/",
                        c("GenerationMwh", "EmissionFactor", "NeverMeasured")),
  stringsAsFactors = FALSE
)
demo_data <- data.frame(
  period = c("P1", "P1", "P2"),
  generation_mwh = c(10.5, 11, 12),
  emission_factor = c(0.8, 0.8, NA),
  stringsAsFactors = FALSE
)
demo_activity <- "http://example.org/activity/1"

test_that("transaction has one record per row under the registry IRIs", {
  tx <- cdm_monitoring_transaction(demo_data, demo_registry, demo_activity)
  records <- tx[["@graph"]]
  expect_length(records, 3L)
  expect_equal(records[[1]][["@id"]], "http://example.org/activity/1/monitoring/000000001")
  expect_equal(records[[2]][["http://independentimpact.org/cdm/monitoringPeriod"]], "P1")
  expect_equal(
    as.numeric(records[[1]][["http://independentimpact.org/methodology/Demo/GenerationMwh"]][["@value"]]),
    10.5
  )
  exact <- data.frame(period = "P1", generation_mwh = 33.971003812345678)
  lexical <- cdm_monitoring_transaction(exact, demo_registry, demo_activity)[["@graph"]][[1]][[
    "http://independentimpact.org/methodology/Demo/GenerationMwh"]][["@value"]]
  expect_identical(as.numeric(lexical), exact$generation_mwh)
  expect_null(records[[3]][["http://independentimpact.org/methodology/Demo/EmissionFactor"]])
})

test_that("transaction refuses columns the registry does not map", {
  bad <- cbind(demo_data, mystery = 1)
  expect_error(cdm_monitoring_transaction(bad, demo_registry, demo_activity), "mystery")
  expect_error(cdm_monitoring_transaction(demo_data, demo_registry, "not an iri"), "IRI")
  expect_error(
    cdm_monitoring_transaction(demo_data[0, ], demo_registry, demo_activity), "at least one row"
  )
  text <- transform(demo_data, generation_mwh = as.character(generation_mwh))
  expect_error(cdm_monitoring_transaction(text, demo_registry, demo_activity), "numeric")
})

test_that("transaction refuses values and registries it cannot represent", {
  infinite <- transform(demo_data, generation_mwh = c(1, Inf, 3))
  expect_error(cdm_monitoring_transaction(infinite, demo_registry, demo_activity), "finite")
  no_period <- transform(demo_data, period = c("P1", NA, "P2"))
  expect_error(cdm_monitoring_transaction(no_period, demo_registry, demo_activity), "missing")
  twice <- rbind(demo_registry, demo_registry[1, ])
  expect_error(cdm_monitoring_transaction(demo_data, twice, demo_activity), "duplicates")
  expect_error(cdm_monitoring_query(demo_registry[0, ], demo_activity), "no variables")
})

test_that("query names the activity and every registry variable", {
  q <- cdm_monitoring_query(demo_registry, demo_activity)
  expect_match(q, "<http://example.org/activity/1>", fixed = TRUE)
  expect_match(q, "OPTIONAL { ?record <http://independentimpact.org/methodology/Demo/NeverMeasured> ?v3 }", fixed = TRUE)
  expect_error(cdm_monitoring_query(demo_registry, "http://x/> } DROP"), "IRI")
})

test_that("read reshapes SPARQL results from either JSON form", {
  rows <- list(
    list(record = list(value = "r1"), period = list(value = "P1"),
         v1 = list(value = "1.05E1"), v2 = list(value = "0.8")),
    list(record = list(value = "r2"), period = list(value = "P2"),
         v1 = list(value = "12"))
  )
  from_list <- cdm_read_monitoring_data(
    demo_activity, demo_registry, function(q) list(results = list(bindings = rows))
  )
  expect_named(from_list, c("period", "generation_mwh", "emission_factor"))
  expect_equal(from_list$generation_mwh, c(10.5, 12))
  expect_equal(from_list$emission_factor, c(0.8, NA))

  simplified <- data.frame(row = 1:2)
  simplified$record <- data.frame(value = c("r1", "r2"))
  simplified$period <- data.frame(value = c("P1", "P2"))
  simplified$v1 <- data.frame(value = c("1.05E1", "12"))
  simplified$row <- NULL
  from_df <- cdm_read_monitoring_data(
    demo_activity, demo_registry, function(q) list(results = list(bindings = simplified))
  )
  expect_equal(from_df$generation_mwh, c(10.5, 12))

  expect_error(
    cdm_read_monitoring_data(demo_activity, demo_registry,
                             function(q) list(results = list(bindings = c(rows, rows[1])))),
    "written twice"
  )
  expect_error(
    cdm_read_monitoring_data(demo_activity, demo_registry,
                             function(q) list(results = list(bindings = list()))),
    "No monitoring records"
  )
})

test_that("monitoring data survives a round trip through Fluree", {
  fluree <- local_demo_fluree()
  cdm_write_monitoring_data(demo_data, demo_registry, demo_activity, fluree)
  back <- cdm_read_monitoring_data(demo_activity, demo_registry, fluree)
  expect_equal(as.data.frame(back), demo_data)
  expect_error(
    cdm_read_monitoring_data("http://example.org/activity/other", demo_registry, fluree),
    "No monitoring records"
  )
  revised <- transform(demo_data, generation_mwh = generation_mwh + 1)
  cdm_write_monitoring_data(revised, demo_registry, demo_activity, fluree)
  expect_error(
    cdm_read_monitoring_data(demo_activity, demo_registry, fluree), "written twice"
  )
})

test_that("project triples are fetched from Fluree", {
  fluree <- local_demo_fluree()
  cdm_write_monitoring_data(demo_data, demo_registry, demo_activity, fluree)
  triples <- cdm_resolve_triples("http://example.org/activity/1/monitoring/000000001", fluree)
  expect_named(triples, c("subject", "predicate", "object", "datatype"))
  value <- triples[triples$predicate == demo_registry$ontology_iri[[1]], ]
  expect_equal(as.numeric(value$object), 10.5)
  expect_match(value$datatype, "double")
})

typed_registry <- data.frame(
  r_name = c("site_id", "monitoring_date", "year", "verified", "generation_mwh"),
  ontology_iri = paste0(
    "http://independentimpact.org/methodology/Demo/",
    c("SiteId", "MonitoringDate", "Year", "Verified", "GenerationMwh")
  ),
  datatype = c("string", "date", "integer", "boolean", "double")
)
typed_data <- data.frame(
  site_id = c("A", "B"),
  monitoring_date = as.Date(c("2025-01-31", "2025-02-28")),
  year = c(2025L, 2025L),
  verified = c(TRUE, FALSE),
  generation_mwh = c(1 / 3, 12)
)

test_that("typed columns are written with their XSD datatype", {
  tx <- cdm_monitoring_transaction(typed_data, typed_registry, demo_activity,
                                   period_col = NULL, table = "baseline")
  node <- tx[["@graph"]][[2]]
  expect_equal(node[["@id"]], paste0(demo_activity, "/monitoring/baseline/000000002"))
  expect_equal(node[["http://independentimpact.org/cdm/monitoringTable"]], "baseline")
  expect_null(node[["http://independentimpact.org/cdm/monitoringPeriod"]])
  base <- "http://independentimpact.org/methodology/Demo/"
  xsd <- "http://www.w3.org/2001/XMLSchema#"
  expect_equal(node[[paste0(base, "MonitoringDate")]],
               list(`@value` = "2025-02-28", `@type` = paste0(xsd, "date")))
  expect_equal(node[[paste0(base, "Year")]][["@value"]], "2025")
  expect_equal(node[[paste0(base, "Verified")]],
               list(`@value` = "false", `@type` = paste0(xsd, "boolean")))
  expect_equal(node[[paste0(base, "SiteId")]][["@type"]], paste0(xsd, "string"))
})

test_that("a column that does not fit its registry datatype is refused", {
  wrong <- transform(typed_data, year = c(2025.5, 2025))
  expect_error(
    cdm_monitoring_transaction(wrong, typed_registry, demo_activity, period_col = NULL),
    "year.*integer"
  )
  unknown <- transform(typed_registry, datatype = "complex")
  expect_error(
    cdm_monitoring_transaction(typed_data, unknown, demo_activity, period_col = NULL),
    "datatype"
  )
  expect_error(cdm_monitoring_query(typed_registry, demo_activity, table = "a b"), "table")
})

test_that("typed tables of one activity round-trip through a live Fluree", {
  fluree <- local_demo_fluree()
  project <- transform(typed_data, generation_mwh = c(2 / 3, 5))
  cdm_write_monitoring_data(typed_data, typed_registry, demo_activity, fluree,
                            period_col = NULL, table = "baseline")
  cdm_write_monitoring_data(project, typed_registry, demo_activity, fluree,
                            period_col = NULL, table = "project")
  baseline_back <- cdm_read_monitoring_data(demo_activity, typed_registry, fluree,
                                            table = "baseline")
  project_back <- cdm_read_monitoring_data(demo_activity, typed_registry, fluree,
                                           table = "project")
  expect_equal(as.data.frame(baseline_back), typed_data, tolerance = 1e-12)
  expect_equal(as.data.frame(project_back), project, tolerance = 1e-12)
  expect_error(
    cdm_read_monitoring_data(demo_activity, typed_registry, fluree, table = "leakage"),
    "leakage"
  )
})
