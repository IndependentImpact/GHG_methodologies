#' Load AMS-III.F technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iiif_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iiif-technology-shapes.ttl",
                package = "cdmAmsIIIf", mustWork = TRUE)
  )
}

#' Load AMS-III.F waste type applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_ams_iiif_waste_type_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "ams-iiif-waste-type-shapes.ttl",
                package = "cdmAmsIIIf", mustWork = TRUE)
  )
}

#' Variable registry for AMS-III.F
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
#' variable_registry_ams_iiif()
#' @export
variable_registry_ams_iiif <- function() {
  cdmSemantic::cdm_variable_registry("cdmAmsIIIf")
}
