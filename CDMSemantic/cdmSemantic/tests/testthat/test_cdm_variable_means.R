test_that("variables are summarised per group with units and plain numbers", {
  data <- tibble::tibble(
    site_id = c("A", "A", "B", "B"),
    period = c(1L, 2L, 1L, 2L),
    flow = c(4000, 5230.5, 10, 20),
    share = c(0.00012, 0.00014, 0.5, 0.7),
    label = c("x", "y", "x", "y")
  )
  registry <- tibble::tibble(
    r_name = c("flow", "share"),
    unit_qudt = c(NA, "http://qudt.org/vocab/unit/FRACTION")
  )
  out <- cdm_variable_means(data, registry, by = "site_id")
  expect_equal(names(out), c("Variable", "Unit", "A", "B"))
  expect_equal(out$Variable, c("flow", "share"))
  expect_equal(out$Unit, c("", "fraction"))
  expect_equal(out$A, c("4,615", "0.00013"))
  expect_equal(out$B, c("15", "0.6"))
})

test_that("a unit without a symbol is shown by its code", {
  expect_equal(
    cdmSemantic:::.unit_symbol(c("http://qudt.org/vocab/unit/MegaW-HR", "http://qudt.org/vocab/unit/BAR", NA)),
    c("MWh", "BAR", "")
  )
})
