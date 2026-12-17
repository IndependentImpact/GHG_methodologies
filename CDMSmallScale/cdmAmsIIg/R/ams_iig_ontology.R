#' Load AMS-II.G technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iig_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iig-technology-shapes.ttl",
                package = "cdmAmsIIg", mustWork = TRUE)
  )
}


#' Load AMS-II.G baseline fuel type applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iig_baseline_fuel_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iig-baseline-fuel-shapes.ttl",
                package = "cdmAmsIIg", mustWork = TRUE)
  )
}

#' Variable registry for AMS-II.G
#'
#' Maps each column of the monitoring data the package's functions take to
#' the ontology IRI under which that variable is recorded, with its role,
#' unit and datatype. This is the machine-readable contract between a
#' monitoring plan and the methodology functions. The registry is kept in
#' `inst/registry/variable-registry.csv`; entries with status `"derived"`
#' were generated from the column name and are not yet reviewed against the
#' methodology.
#'
#' @return A [tibble::tibble()] with columns `r_name`, `ontology_iri`, `role`,
#'   `unit_qudt`, `datatype` and `status`.
#' @seealso [cdmSemantic::cdm_variable_registry()],
#'   [cdmSemantic::cdm_read_monitoring_data()]
#' @examples
#' variable_registry_ams_iig()
#' @export
variable_registry_ams_iig <- function() {
  cdmSemantic::cdm_variable_registry("cdmAmsIIg")
}
