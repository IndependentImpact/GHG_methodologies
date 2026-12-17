#' Load AMS-III.H technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iiih_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iiih-technology-shapes.ttl",
                package = "cdmAmsIIIh", mustWork = TRUE)
  )
}

#' Load AMS-III.H waste type applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iiih_waste_type_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iiih-waste-type-shapes.ttl",
                package = "cdmAmsIIIh", mustWork = TRUE)
  )
}

#' Variable registry for AMS-III.H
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
#' variable_registry_ams_iiih()
#' @export
variable_registry_ams_iiih <- function() {
  cdmSemantic::cdm_variable_registry("cdmAmsIIIh")
}
