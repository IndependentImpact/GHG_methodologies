.CDM_NS            <- "http://independentimpact.org/cdm/"
.CDM_RECORD_CLASS  <- paste0(.CDM_NS, "MonitoringRecord")
.CDM_OF_ACTIVITY   <- paste0(.CDM_NS, "ofActivity")
.CDM_PERIOD        <- paste0(.CDM_NS, "monitoringPeriod")
.CDM_TABLE         <- paste0(.CDM_NS, "monitoringTable")
.XSD_NS            <- "http://www.w3.org/2001/XMLSchema#"
.CDM_DATATYPES     <- c("double", "integer", "string", "date", "boolean")

.check_iri <- function(iri, arg) {
  if (!is.character(iri) || length(iri) != 1L || is.na(iri) ||
      !grepl("^[A-Za-z][A-Za-z0-9+.-]*:[^<>\"{}|^`\\\\[:space:]]+$", iri)) {
    stop("`", arg, "` must be a single absolute IRI.", call. = FALSE)
  }
  invisible(iri)
}

.check_registry <- function(registry) {
  missing_cols <- setdiff(c("r_name", "ontology_iri"), names(registry))
  if (!is.data.frame(registry) || length(missing_cols)) {
    stop("`registry` must be a variable registry with columns `r_name` and ",
         "`ontology_iri`.", call. = FALSE)
  }
  if (nrow(registry) == 0L) {
    stop("`registry` has no variables.", call. = FALSE)
  }
  if (anyNA(registry$r_name) || anyDuplicated(registry$r_name) ||
      anyDuplicated(registry$ontology_iri)) {
    stop("`registry` must give each variable one `r_name` and one ",
         "`ontology_iri`, with no duplicates.", call. = FALSE)
  }
  for (iri in registry$ontology_iri) .check_iri(iri, "registry$ontology_iri")
  if (!all(.registry_datatypes(registry) %in% .CDM_DATATYPES)) {
    stop("`registry$datatype` must be one of: ",
         paste(.CDM_DATATYPES, collapse = ", "), ".", call. = FALSE)
  }
  invisible(registry)
}

# A registry without a `datatype` column describes measured values only.
.registry_datatypes <- function(registry) {
  if ("datatype" %in% names(registry)) as.character(registry$datatype) else rep("double", nrow(registry))
}

.check_table <- function(table) {
  if (!is.null(table) &&
      (!is.character(table) || length(table) != 1L || !grepl("^[A-Za-z0-9_-]+$", table))) {
    stop("`table` must be NULL or a single name of letters, digits, `_` and `-`.",
         call. = FALSE)
  }
  invisible(table)
}

# Lexical forms are written rather than JSON numbers: JSON serialisers round
# numbers (jsonlite keeps four decimals by default) and the ledger would then
# hold a value that differs from the one measured.
.to_lexical <- function(x, datatype, col) {
  ok <- switch(
    datatype,
    double  = is.numeric(x) && !any(is.nan(x) | is.infinite(x)),
    integer = is.numeric(x) && all(is.na(x) | (is.finite(x) & x == round(x))),
    string  = is.character(x) || is.factor(x),
    date    = inherits(x, "Date"),
    boolean = is.logical(x)
  )
  if (!ok) {
    stop("Column `", col, "` does not hold ",
         if (datatype == "double") "finite numeric" else datatype,
         " values, as its registry entry requires.", call. = FALSE)
  }
  lexical <- switch(
    datatype,
    double  = sprintf("%.17g", x),
    integer = sprintf("%.0f", x),
    string  = as.character(x),
    date    = format(x, "%Y-%m-%d"),
    boolean = ifelse(x, "true", "false")
  )
  lexical[is.na(x)] <- NA_character_
  lexical
}

.from_lexical <- function(lexical, datatype) {
  switch(
    datatype,
    double  = as.numeric(lexical),
    integer = as.integer(lexical),
    string  = lexical,
    date    = as.Date(lexical),
    boolean = lexical == "true"
  )
}

# Runs a SPARQL SELECT and returns the parsed SPARQL JSON results. A function
# is accepted beside a novaRush FlureeInstance because on the II platform the
# ledger is reachable only through the query gateway, which novaRush does not
# speak; the caller supplies the transport.
.run_sparql <- function(fluree_conn, query) {
  if (is.function(fluree_conn)) fluree_conn(query) else fluree_conn$sparql(query)$send()
}

# SPARQL JSON bindings arrive as a list of rows or, when the JSON was
# simplified, as a data frame of nested columns. Unbound variables are absent.
.binding_field <- function(result, var, field = "value") {
  bindings <- result$results$bindings
  if (is.data.frame(bindings)) {
    col <- bindings[[var]][[field]]
    if (is.null(col)) return(rep(NA_character_, nrow(bindings)))
    return(as.character(col))
  }
  vapply(bindings, function(row) {
    value <- row[[var]][[field]]
    if (is.null(value)) NA_character_ else as.character(value)
  }, character(1L))
}

#' Build a Fluree transaction from monitoring data
#'
#' Turns a tidy monitoring data frame into a JSON-LD transaction. Each row
#' becomes one `cdm:MonitoringRecord` node attached to the activity by
#' `cdm:ofActivity`, with each value under the ontology IRI the variable
#' registry gives its column. Records are numbered in row order under the
#' activity IRI.
#'
#' A registry may carry a `datatype` column naming how each variable is
#' stored: `"double"` (the default when the column is absent), `"integer"`,
#' `"string"`, `"date"` or `"boolean"`. Identifier columns such as a site id
#' or a monitoring date are registry variables like any other.
#'
#' @param data Data frame of monitoring observations, one row per record.
#' @param registry Variable registry: a data frame with columns `r_name` and
#'   `ontology_iri`, and optionally `datatype`, as returned by a package's
#'   `variable_registry_*()`.
#' @param activity_iri IRI of the project activity the records belong to.
#' @param period_col Name of the column holding the monitoring period label,
#'   written under `cdm:monitoringPeriod`, or `NULL` when the data has no such
#'   label or carries its period in registry variables.
#' @param table Name of the table the records belong to, for activities whose
#'   monitoring data comes as several tables (for example `"baseline"` and
#'   `"project"`), or `NULL` for a single table.
#'
#' @return A list with one element, `@graph`, ready for
#'   `FlureeInstance$insert()`.
#' @seealso [cdm_write_monitoring_data()], [cdm_read_monitoring_data()]
#' @examples
#' registry <- data.frame(
#'   r_name = "generation_mwh",
#'   ontology_iri = "http://independentimpact.org/methodology/Demo/GenerationMwh"
#' )
#' data <- data.frame(period = c("P1", "P2"), generation_mwh = c(10, 12))
#' cdm_monitoring_transaction(data, registry, "http://example.org/activity/1")
#' @export
cdm_monitoring_transaction <- function(data, registry, activity_iri,
                                       period_col = "period", table = NULL) {
  .check_iri(activity_iri, "activity_iri")
  .check_registry(registry)
  .check_table(table)
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("`data` must be a data frame with at least one row.", call. = FALSE)
  }
  if (!is.null(period_col)) {
    if (!period_col %in% names(data)) {
      stop("`data` has no `", period_col, "` column.", call. = FALSE)
    }
    if (anyNA(data[[period_col]])) {
      stop("`", period_col, "` has missing values.", call. = FALSE)
    }
  }
  value_cols <- setdiff(names(data), period_col)
  unmapped <- setdiff(value_cols, registry$r_name)
  if (length(unmapped)) {
    stop("Columns with no entry in the variable registry: ",
         paste(unmapped, collapse = ", "), call. = FALSE)
  }
  at <- match(value_cols, registry$r_name)
  iris <- stats::setNames(registry$ontology_iri[at], value_cols)
  datatypes <- stats::setNames(.registry_datatypes(registry)[at], value_cols)
  lexical <- lapply(stats::setNames(value_cols, value_cols), function(col) {
    .to_lexical(data[[col]], datatypes[[col]], col)
  })
  id_format <- paste0(
    activity_iri, "/monitoring/", if (!is.null(table)) paste0(table, "/"), "%09d"
  )

  records <- lapply(seq_len(nrow(data)), function(i) {
    node <- list(`@id` = sprintf(id_format, i), `@type` = .CDM_RECORD_CLASS)
    node[[.CDM_OF_ACTIVITY]] <- list(`@id` = activity_iri)
    if (!is.null(table)) node[[.CDM_TABLE]] <- table
    if (!is.null(period_col)) node[[.CDM_PERIOD]] <- as.character(data[[period_col]][[i]])
    for (col in value_cols) {
      value <- lexical[[col]][[i]]
      if (!is.na(value)) {
        node[[iris[[col]]]] <- list(
          `@value` = value, `@type` = paste0(.XSD_NS, datatypes[[col]])
        )
      }
    }
    node
  })
  list(`@graph` = records)
}

#' Write monitoring data to a Fluree ledger
#'
#' Inserts the transaction built by [cdm_monitoring_transaction()]. This is a
#' demonstration and test helper: on the Independent Impact platform monitoring
#' data reaches the ledger through the platform's publication path, not by a
#' direct insert.
#'
#' Write an activity's data once. Records are numbered from one on every call,
#' so a second write with different values adds them to the existing records
#' instead of replacing them, and [cdm_read_monitoring_data()] then refuses the
#' activity.
#'
#' @inheritParams cdm_monitoring_transaction
#' @param fluree_conn A connected `FlureeInstance` (novaRush).
#'
#' @return The Fluree transaction receipt, invisibly.
#' @seealso [cdm_read_monitoring_data()]
#' @examples
#' \dontrun{
#' fluree <- novaRush::FlureeInstance$new(
#'   novaRush::setConfig(baseUrl = "http://127.0.0.1:8095",
#'                       ledger = "cdm/demo", create = TRUE)
#' )$connect()
#' cdm_write_monitoring_data(data, registry, "http://example.org/activity/1", fluree)
#' }
#' @export
cdm_write_monitoring_data <- function(data, registry, activity_iri, fluree_conn,
                                      period_col = "period", table = NULL) {
  tx <- cdm_monitoring_transaction(data, registry, activity_iri, period_col, table)
  invisible(fluree_conn$insert(tx)$send())
}

#' SPARQL query that extracts an activity's monitoring data
#'
#' Builds the SELECT query that returns one row per monitoring record of an
#' activity, with one variable per registry entry. This is the query a
#' monitoring plan would carry: it yields the columns the methodology's
#' `calculate_*()` functions expect.
#'
#' @inheritParams cdm_monitoring_transaction
#'
#' @return A single SPARQL string. Registry row `i` is bound to `?v<i>`.
#' @seealso [cdm_read_monitoring_data()]
#' @examples
#' registry <- data.frame(
#'   r_name = "generation_mwh",
#'   ontology_iri = "http://independentimpact.org/methodology/Demo/GenerationMwh"
#' )
#' cat(cdm_monitoring_query(registry, "http://example.org/activity/1"))
#' @export
cdm_monitoring_query <- function(registry, activity_iri, table = NULL) {
  .check_iri(activity_iri, "activity_iri")
  .check_registry(registry)
  .check_table(table)
  vars <- paste0("?v", seq_len(nrow(registry)))
  optionals <- sprintf("  OPTIONAL { ?record <%s> %s }", registry$ontology_iri, vars)
  paste0(
    "SELECT ?record ?period ", paste(vars, collapse = " "), "\n",
    "WHERE {\n",
    sprintf("  ?record a <%s> ;\n", .CDM_RECORD_CLASS),
    if (!is.null(table)) sprintf("          <%s> \"%s\" ;\n", .CDM_TABLE, table),
    sprintf("          <%s> <%s> .\n", .CDM_OF_ACTIVITY, activity_iri),
    sprintf("  OPTIONAL { ?record <%s> ?period }\n", .CDM_PERIOD),
    paste(optionals, collapse = "\n"), "\n",
    "}\nORDER BY ?record"
  )
}

#' Read an activity's monitoring data from a Fluree ledger
#'
#' Runs [cdm_monitoring_query()] and reshapes the result into the tidy frame
#' the methodology functions take: a `period` column when the records carry a
#' period label, and one column per registry variable that has at least one
#' value on the ledger, named by the registry's `r_name`.
#'
#' @inheritParams cdm_monitoring_query
#' @param fluree_conn A connected `FlureeInstance` (novaRush), or a function
#'   that takes a SPARQL string and returns the parsed SPARQL JSON results.
#'   The function form is for ledgers reached through another transport, such
#'   as the Independent Impact query gateway.
#' @param period_col Name to give the period column.
#'
#' @return A tibble with one row per monitoring record, in record order, with
#'   its variables in registry order. The period comes back as character.
#'   Each variable comes back in the type its registry `datatype` names:
#'   double (the default), integer, character, `Date` or logical. A factor
#'   written as `"string"` therefore returns as character.
#' @seealso [cdm_write_monitoring_data()]
#' @examples
#' \dontrun{
#' monitoring <- cdm_read_monitoring_data(
#'   "http://example.org/activity/1", registry, fluree
#' )
#' }
#' @export
cdm_read_monitoring_data <- function(activity_iri, registry, fluree_conn,
                                     period_col = "period", table = NULL) {
  result <- .run_sparql(fluree_conn, cdm_monitoring_query(registry, activity_iri, table))
  if (length(result$results$bindings) == 0L ||
      (is.data.frame(result$results$bindings) && nrow(result$results$bindings) == 0L)) {
    stop("No monitoring records found for <", activity_iri, ">",
         if (!is.null(table)) paste0(" in table `", table, "`"), ".", call. = FALSE)
  }
  if (anyDuplicated(.binding_field(result, "record"))) {
    stop("A monitoring record of <", activity_iri, "> holds more than one ",
         "value for a variable. Was the activity's data written twice?",
         call. = FALSE)
  }
  out <- list()
  period <- .binding_field(result, "period")
  if (!all(is.na(period))) out[[period_col]] <- period
  datatypes <- .registry_datatypes(registry)
  for (i in seq_len(nrow(registry))) {
    lexical <- .binding_field(result, paste0("v", i))
    if (!all(is.na(lexical))) {
      out[[registry$r_name[[i]]]] <- .from_lexical(lexical, datatypes[[i]])
    }
  }
  tibble::as_tibble(out)
}

#' Read a methodology package's variable registry
#'
#' Reads the registry a methodology package keeps in
#' `inst/registry/variable-registry.csv`. The registry is the contract between
#' a monitoring plan and the package: it maps each column of the monitoring
#' data to an ontology IRI.
#'
#' @param package Name of an installed methodology package.
#'
#' @return A tibble with one row per variable and columns `r_name` (the
#'   column name the package's functions use), `ontology_iri`, `role`,
#'   `unit_qudt`, `datatype` (see [cdm_monitoring_transaction()]) and `status`
#'   (`"derived"` for an entry generated from the column name and not yet
#'   reviewed against the methodology). Identifier and calendar columns have
#'   no role and no unit.
#' @seealso [cdm_write_monitoring_data()], [cdm_read_monitoring_data()]
#' @examples
#' \dontrun{
#' cdm_variable_registry("cdmAcm0002")
#' }
#' @export
cdm_variable_registry <- function(package) {
  path <- system.file("registry", "variable-registry.csv", package = package)
  # A package loaded from source with pkgload (devtools::test, pkgdown) still
  # has its installed files under inst/.
  if (!nzchar(path)) {
    path <- system.file("inst", "registry", "variable-registry.csv", package = package)
  }
  if (!nzchar(path)) {
    stop("Package `", package, "` has no variable registry.", call. = FALSE)
  }
  registry <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "")
  .check_registry(registry)
  tibble::as_tibble(registry)
}

# Symbols for the QUDT units the registries use; a unit not listed is shown
# by the last part of its IRI.
.unit_symbols <- c(
  FRACTION = "fraction", PERCENT = "%", DAY = "d", HR = "h", YR = "a",
  TONNE = "t", KiloGM = "kg", KiloM = "km", L = "L", M3 = "m\u00b3",
  "MegaW-HR" = "MWh", "KiloW-HR" = "kWh", MegaJ = "MJ", GigaJ = "GJ", TeraJ = "TJ",
  TonneCO2e = "tCO\u2082e",
  TonneCO2ePerMegawattHour = "tCO\u2082e/MWh",
  TonneCO2ePerGigajoule = "tCO\u2082e/GJ",
  TonneCO2ePerTerajoule = "tCO\u2082e/TJ"
)

.unit_symbol <- function(unit) {
  code <- sub("^.*[/#:]", "", unit)
  known <- code %in% names(.unit_symbols)
  code[known] <- unname(.unit_symbols[code[known]])
  code[is.na(unit)] <- ""
  code
}

#' Mean of each monitored variable per group
#'
#' Summarises a monitoring table for display: one row per numeric variable,
#' with its unit from the variable registry and its mean in each group. The
#' means are rounded to four significant digits and written out in full, so
#' that a table of variables of very different sizes stays readable.
#'
#' @param data A monitoring table.
#' @param registry The package's variable registry, as returned by
#'   [cdm_variable_registry()].
#' @param by Name of the column that identifies the groups, such as the site.
#' @param drop Numeric columns that are not variables, such as the period
#'   index.
#'
#' @return A tibble with the columns `Variable` and `Unit` and one character
#'   column of formatted means per group. `Unit` is empty where the registry
#'   records no unit.
#' @examples
#' \dontrun{
#' simulated <- cdmAmsIIIh::simulate_ams_iiih_dataset()
#' cdm_variable_means(simulated$baseline, cdmAmsIIIh::variable_registry_ams_iiih(), by = "site_id")
#' }
#' @export
cdm_variable_means <- function(data, registry, by, drop = "period") {
  variables <- setdiff(names(data)[vapply(data, is.numeric, logical(1L))], c(by, drop))
  groups <- unique(as.character(data[[by]]))
  out <- tibble::tibble(
    Variable = variables,
    Unit = .unit_symbol(registry$unit_qudt[match(variables, registry$r_name)])
  )
  for (group in groups) {
    rows <- as.character(data[[by]]) == group
    means <- vapply(variables, function(variable) mean(data[[variable]][rows], na.rm = TRUE), numeric(1L))
    out[[group]] <- trimws(formatC(signif(unname(means), 4L), digits = 4L, format = "fg", big.mark = ","))
  }
  out
}
