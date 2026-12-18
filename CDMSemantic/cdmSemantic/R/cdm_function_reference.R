# A package loaded from source with pkgload keeps its Rd files under man/;
# an installed package keeps them in its help database.
.package_rd <- function(package) {
  path <- find.package(package)
  if (dir.exists(file.path(path, "man"))) tools::Rd_db(dir = path) else tools::Rd_db(package)
}

.rd_tag <- function(rd, tag) {
  Filter(function(element) identical(attr(element, "Rd_tag"), tag), rd)
}

.rd_text <- function(element) {
  trimws(gsub("\\s+", " ", paste(unlist(element), collapse = "")))
}

# The first display equation of a help page, wherever it sits.
.rd_equation <- function(rd) {
  for (element in rd) {
    if (identical(attr(element, "Rd_tag"), "\\deqn")) return(.rd_text(element[[1]]))
    if (is.list(element)) {
      found <- .rd_equation(element)
      if (!is.na(found)) return(found)
    }
  }
  NA_character_
}

.html_escape <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  # As entities, quotes survive renderers that would otherwise curl them.
  text <- gsub("\"", "&quot;", text, fixed = TRUE)
  gsub("'", "&#39;", text, fixed = TRUE)
}

.signature <- function(fn) {
  args <- formals(fn)
  if (is.null(args)) return("()")
  defaults <- vapply(args, function(default) {
    if (is.symbol(default) && !nzchar(as.character(default))) return("")
    paste0(" = ", paste(deparse(default, width.cutoff = 500L), collapse = " "))
  }, character(1L))
  paste0("(", paste0(names(args), defaults, collapse = ", "), ")")
}

# Functions in the order a methodology is worked through: applicability,
# equations, aggregation, the estimator, simulation, then everything else.
.reference_order <- function(names) {
  prefixes <- c("check_", "calculate_", "aggregate_", "estimate_", "simulate_")
  group <- vapply(names, function(name) {
    at <- which(startsWith(name, prefixes))
    if (length(at)) at[[1L]] else length(prefixes) + 1L
  }, integer(1L))
  order(group, names)
}

#' Function reference of a methodology package
#'
#' Builds the function reference table of a package from the package itself:
#' every exported function, its signature as defined, and its purpose as the
#' title of its help page. The table therefore cannot drift from the code or
#' its documentation the way a table written out by hand does.
#'
#' @param package Name of an installed or loaded package.
#' @param html If `TRUE` (the default), the table is marked up for an HTML
#'   table rendered without escaping, such as
#'   `knitr::kable(format = "html", escape = FALSE)`: function names and
#'   signatures are set as code, and the first display equation of a
#'   function's help page (a `\deqn{}` in its Roxygen block) is appended to its
#'   purpose as inline LaTeX on a new line. If `FALSE`, every column is plain
#'   text and equations are left out.
#'
#' @return A tibble with one row per exported function and the columns
#'   `Function`, `Signature` and `Purpose`. Applicability checks come first,
#'   then equations, aggregation, the estimator and simulation, then any other
#'   function. A function without a help page has an `NA` purpose.
#' @examples
#' cdm_function_reference("cdmSemantic")
#' @export
cdm_function_reference <- function(package, html = TRUE) {
  namespace <- asNamespace(package)
  exports <- getNamespaceExports(namespace)
  exports <- exports[vapply(exports, function(name) {
    is.function(get(name, envir = namespace))
  }, logical(1L))]
  exports <- exports[.reference_order(exports)]

  pages <- .package_rd(package)
  aliases <- lapply(pages, function(rd) vapply(.rd_tag(rd, "\\alias"), .rd_text, character(1L)))

  purpose <- vapply(exports, function(name) {
    at <- which(vapply(aliases, function(page) name %in% page, logical(1L)))
    if (!length(at)) return(NA_character_)
    # A function may also appear on a page that documents several functions
    # together; its own page says what it does, and only a page about one
    # function can say which equation is its own.
    own <- at[vapply(pages[at], function(rd) identical(.rd_text(.rd_tag(rd, "\\name")), name), logical(1L))]
    rd <- pages[[c(own, at)[[1L]]]]
    title <- .rd_text(.rd_tag(rd, "\\title"))
    single <- length(own) > 0L || length(aliases[[at[[1L]]]]) == 1L
    equation <- if (html && single) .rd_equation(rd) else NA_character_
    if (html) title <- .html_escape(title)
    if (is.na(equation)) title else paste0(title, "<br>\\(", equation, "\\)")
  }, character(1L))

  signature <- unname(vapply(
    exports, function(name) .signature(get(name, envir = namespace)), character(1L)
  ))
  # Set as code so that an HTML renderer leaves the quotes and underscores of
  # names and default values as written.
  as_code <- function(text) if (html) paste0("<code>", .html_escape(text), "</code>") else text
  tibble::tibble(
    Function = as_code(exports),
    Signature = as_code(signature),
    Purpose = unname(purpose)
  )
}
