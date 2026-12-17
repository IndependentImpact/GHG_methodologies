#' Load AMS-II.F technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iif_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iif-technology-shapes.ttl",
                package = "cdmAmsIIf", mustWork = TRUE)
  )
}

#' Load AMS-II.F facility type applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iif_facility_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iif-facility-shapes.ttl",
                package = "cdmAmsIIf", mustWork = TRUE)
  )
}

#' Variable registry for AMS-II.F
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
#' variable_registry_ams_iif()
#' @export
variable_registry_ams_iif <- function() {
  cdmSemantic::cdm_variable_registry("cdmAmsIIf")
}
