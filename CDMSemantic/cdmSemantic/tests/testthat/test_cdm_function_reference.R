test_that("the reference lists every exported function with its signature and title", {
  reference <- cdm_function_reference("cdmSemantic", html = FALSE)
  expect_named(reference, c("Function", "Signature", "Purpose"))
  exported <- getNamespaceExports("cdmSemantic")
  expect_setequal(reference$Function, exported)
  row <- reference[reference$Function == "cdm_monitoring_query", ]
  expect_equal(row$Signature, "(registry, activity_iri, table = NULL)")
  expect_equal(row$Purpose, "SPARQL query that extracts an activity's monitoring data")
  expect_false(anyNA(reference$Purpose))
})

test_that("signatures show defaults as written", {
  expect_equal(.signature(function() NULL), "()")
  expect_equal(.signature(function(x, ...) NULL), "(x, ...)")
  expect_equal(
    .signature(function(data, cols = c("year", "month"), flag = TRUE, n = NULL) NULL),
    "(data, cols = c(\"year\", \"month\"), flag = TRUE, n = NULL)"
  )
})

test_that("functions are ordered as a methodology is worked through", {
  names <- c("simulate_x", "variable_registry_x", "estimate_x", "calculate_b",
             "check_a", "aggregate_x", "calculate_a")
  expect_equal(
    names[.reference_order(names)],
    c("check_a", "calculate_a", "calculate_b", "aggregate_x", "estimate_x",
      "simulate_x", "variable_registry_x")
  )
})

test_that("a display equation on the help page is appended to the purpose", {
  rd <- tools::parse_Rd(textConnection(c(
    "\\name{f}", "\\alias{f}", "\\title{Baseline emissions}",
    "\\description{Computes them.", "\\deqn{BE_y = \\sum_i E_{i,y} \\times EF}", "}"
  )))
  expect_equal(.rd_equation(rd), "BE_y = \\sum_i E_{i,y} \\times EF")
  expect_equal(.rd_text(.rd_tag(rd, "\\title")), "Baseline emissions")
  plain <- tools::parse_Rd(textConnection(c("\\name{g}", "\\alias{g}", "\\title{No equation}")))
  expect_true(is.na(.rd_equation(plain)))
})

test_that("the HTML form sets names and signatures as code", {
  reference <- cdm_function_reference("cdmSemantic")
  plain <- cdm_function_reference("cdmSemantic", html = FALSE)
  expect_equal(reference$Function, paste0("<code>", plain$Function, "</code>"))
  row <- reference[plain$Function == "cdm_monitoring_transaction", ]
  expect_equal(
    row$Signature,
    "<code>(data, registry, activity_iri, period_col = &quot;period&quot;, table = NULL)</code>"
  )
  expect_equal(.html_escape("a < b & c > d"), "a &lt; b &amp; c &gt; d")
})
