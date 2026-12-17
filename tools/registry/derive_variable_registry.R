#!/usr/bin/env Rscript

# Derives a package's variable registry from the columns of its simulated
# monitoring data and writes it to inst/registry/variable-registry.csv.
#
#   Rscript tools/registry/derive_variable_registry.R [package-dir ...]
#
# Without arguments every methodology package is processed. Rows already in a
# package's registry are kept as they are, so reviewed entries survive a
# re-run; only columns the registry does not yet cover are added, with status
# "derived". A derived row is a proposal: the IRI is the column name in camel
# case under the methodology's namespace, and the role and unit are guessed
# from the name. A unit that cannot be guessed is left empty.

METHODOLOGY_NS <- "http://independentimpact.org/methodology/"
QUDT <- "http://qudt.org/vocab/unit/"
CDM <- "http://independentimpact.org/cdm/"

# Record keys and calendar fields: they identify a record rather than measure
# anything, so they get no role and no unit.
DIMENSIONS <- c("period", "monitoring_period", "year", "month", "day", "observation")

# First matching pattern wins.
UNITS <- c(
  "(_ef|emission_factor).*per_mwh$|_t_per_mwh$" = paste0(CDM, "TonneCO2ePerMegawattHour"),
  "(_ef|emission_factor).*per_tj$|_t_per_tj$"   = paste0(CDM, "TonneCO2ePerTerajoule"),
  "(_ef|emission_factor).*per_kwh$"             = paste0(CDM, "TonneCO2ePerKilowattHour"),
  "_tco2e?$|emissions$"                         = paste0(CDM, "TonneCO2e"),
  "_mwh$"                                       = paste0(QUDT, "MegaW-HR"),
  "_kwh$"                                       = paste0(QUDT, "KiloW-HR"),
  "_tj$"                                        = paste0(QUDT, "TeraJ"),
  "_gj$"                                        = paste0(QUDT, "GigaJ"),
  "_mj$"                                        = paste0(QUDT, "MegaJ"),
  "_tonnes$"                                    = paste0(QUDT, "TONNE"),
  "_kg$"                                        = paste0(QUDT, "KiloGM"),
  "_m3$"                                        = paste0(QUDT, "M3"),
  "_hours$"                                     = paste0(QUDT, "HR"),
  "_days$|^days_"                               = paste0(QUDT, "DAY"),
  "fraction|efficiency|_share$|_rate$"          = paste0(QUDT, "FRACTION")
)

guess_unit <- function(name) {
  for (pattern in names(UNITS)) if (grepl(pattern, name)) return(UNITS[[pattern]])
  NA_character_
}

guess_role <- function(name) {
  if (grepl("(^|_)ef($|_)|emission_factor|_ncv|calorific|gwp|density", name)) {
    paste0(METHODOLOGY_NS, "EmissionFactor")
  } else {
    paste0(METHODOLOGY_NS, "MeasuredInput")
  }
}

datatype_of <- function(x) {
  if (inherits(x, "Date")) "date"
  else if (is.logical(x)) "boolean"
  else if (is.integer(x)) "integer"
  else if (is.numeric(x)) "double"
  else "string"
}

camel <- function(name) {
  parts <- strsplit(name, "_", fixed = TRUE)[[1]]
  paste0(toupper(substring(parts, 1, 1)), substring(parts, 2), collapse = "")
}

simulated_tables <- function(pkg_dir) {
  suppressMessages(pkgload::load_all(pkg_dir, quiet = TRUE, export_all = FALSE))
  pkg <- basename(pkg_dir)
  simulate <- grep("^simulate_", getNamespaceExports(pkg), value = TRUE)
  if (length(simulate) != 1L) stop(pkg, ": expected one simulate_*() function.", call. = FALSE)
  simulated <- suppressWarnings(getExportedValue(pkg, simulate)())
  if (is.data.frame(simulated)) list(data = simulated) else Filter(is.data.frame, simulated)
}

derive_registry <- function(pkg_dir) {
  pkg <- basename(pkg_dir)
  tables <- simulated_tables(pkg_dir)
  path <- file.path(pkg_dir, "inst", "registry", "variable-registry.csv")
  columns <- c("r_name", "ontology_iri", "role", "unit_qudt", "datatype", "status")
  existing <- if (file.exists(path)) {
    utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "")[columns]
  } else {
    stats::setNames(data.frame(matrix(character(), 0, length(columns))), columns)
  }
  base <- paste0(METHODOLOGY_NS, sub("^cdm", "", pkg), "/")
  rows <- list()
  for (table in tables) {
    for (name in setdiff(names(table), c(existing$r_name, names(rows)))) {
      # A text `period` column is the record's period label
      # (cdm:monitoringPeriod), not a registry variable.
      if (name == "period" && !is.numeric(table[[name]])) next
      datatype <- datatype_of(table[[name]])
      measured <- datatype == "double" && !name %in% DIMENSIONS
      # Calendar fields are whole numbers even when simulated as doubles.
      if (name %in% DIMENSIONS && is.numeric(table[[name]]) &&
          all(table[[name]] == round(table[[name]]))) datatype <- "integer"
      rows[[name]] <- data.frame(
        r_name = name,
        ontology_iri = paste0(base, camel(name)),
        role = if (measured) guess_role(name) else NA_character_,
        unit_qudt = if (measured) guess_unit(name) else NA_character_,
        datatype = datatype,
        status = "derived"
      )
    }
  }
  registry <- rbind(existing, do.call(rbind, rows))
  if (anyDuplicated(registry$ontology_iri)) stop(pkg, ": duplicate IRIs derived.", call. = FALSE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(registry, path, row.names = FALSE, na = "")
  message(sprintf("%s: %d variables (%d derived now, %d without a unit)", pkg, nrow(registry),
                  length(rows), sum(is.na(registry$unit_qudt) & !is.na(registry$role))))
  invisible(registry)
}

args <- commandArgs(trailingOnly = TRUE)
pkg_dirs <- if (length(args)) args else {
  setdiff(dirname(Sys.glob("CDM*/*/DESCRIPTION")), "CDMSemantic/cdmSemantic")
}
for (pkg_dir in pkg_dirs) derive_registry(pkg_dir)
