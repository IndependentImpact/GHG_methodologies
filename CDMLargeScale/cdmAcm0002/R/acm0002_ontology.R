#' Variable registry for ACM0002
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
#' variable_registry_acm0002()
#' @export
variable_registry_acm0002 <- function() {
  cdmSemantic::cdm_variable_registry("cdmAcm0002")
}

#' Load ACM0002 technology applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_acm0002_technology_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "acm0002-technology-shapes.ttl",
                package = "cdmAcm0002", mustWork = TRUE)
  )
}

#' Load ACM0002 grid connection applicability shape
#' @return A `sh_shape_graph` as returned by [shaclR::read_shacl()].
#' @export
read_acm0002_grid_shapes <- function() {
  shaclR::read_shacl(
    system.file("shacl", "acm0002-grid-shapes.ttl",
                package = "cdmAcm0002", mustWork = TRUE)
  )
}
