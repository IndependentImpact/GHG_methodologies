#' Load AMS-III.D technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iiid_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iiid-technology-shapes.ttl",
                package = "cdmAmsIIId", mustWork = TRUE)
  )
}

#' Load AMS-III.D waste type applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iiid_waste_type_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iiid-waste-type-shapes.ttl",
                package = "cdmAmsIIId", mustWork = TRUE)
  )
}

#' Variable registry for AMS-III.D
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
#' variable_registry_ams_iiid()
#' @export
variable_registry_ams_iiid <- function() {
  cdmSemantic::cdm_variable_registry("cdmAmsIIId")
}
