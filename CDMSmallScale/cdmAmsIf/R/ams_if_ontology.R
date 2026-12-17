#' Load AMS-I.F technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_if_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-if-technology-shapes.ttl",
                package = "cdmAmsIf", mustWork = TRUE)
  )
}

#' Load AMS-I.F grid connection applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_if_grid_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-if-grid-shapes.ttl",
                package = "cdmAmsIf", mustWork = TRUE)
  )
}


#' Variable registry for AMS-I.F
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
#' variable_registry_ams_if()
#' @export
variable_registry_ams_if <- function() {
  cdmSemantic::cdm_variable_registry("cdmAmsIf")
}
