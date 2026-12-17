#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  if (!requireNamespace("here", quietly = TRUE)) {
    stop("The 'here' package is required. Install it with install.packages('here').", call. = FALSE)
  }
  if (!requireNamespace("fs", quietly = TRUE)) {
    stop("The 'fs' package is required. Install it with install.packages('fs').", call. = FALSE)
  }
  if (!requireNamespace("pkgdown", quietly = TRUE)) {
    stop("The 'pkgdown' package is required. Install it with install.packages('pkgdown').", call. = FALSE)
  }
  if (!requireNamespace("glue", quietly = TRUE)) {
    stop("The 'glue' package is required. Install it with install.packages('glue').", call. = FALSE)
  }
  if (!requireNamespace("cli", quietly = TRUE)) {
    stop("The 'cli' package is required. Install it with install.packages('cli').", call. = FALSE)
  }
})

source(fs::path("tools", "list_packages.R"))

args <- commandArgs(trailingOnly = TRUE)
pkg_arg <- NULL
for (i in seq_along(args)) {
  if (args[[i]] %in% c("--pkg", "-p")) {
    if ((i + 1) <= length(args)) {
      pkg_arg <- args[[i + 1]]
    }
  }
  if (startsWith(args[[i]], "--pkg=")) {
    pkg_arg <- sub("^--pkg=", "", args[[i]])
  }
}

out_arg <- NULL
for (i in seq_along(args)) {
  if (args[[i]] %in% c("--out", "-o") && (i + 1) <= length(args)) {
    out_arg <- args[[i + 1]]
  }
  if (startsWith(args[[i]], "--out=")) {
    out_arg <- sub("^--out=", "", args[[i]])
  }
}

if (is.null(pkg_arg) || nzchar(pkg_arg) == FALSE) {
  stop("--pkg argument is required (relative path to package directory).", call. = FALSE)
}

root <- here::here()
pkg_dir <- fs::path(root, pkg_arg)
if (!fs::dir_exists(pkg_dir)) {
  stop(glue::glue("Package directory '{pkg_arg}' does not exist."), call. = FALSE)
}

pkg_name <- read.dcf(fs::path(pkg_dir, "DESCRIPTION"), "Package")[1, 1]
cli::cli_inform("Building pkgdown site for {pkg_name} ({pkg_arg})")

local_site_dir <- if (is.null(out_arg)) {
  fs::path(tempdir(), glue::glue("pkgdown-site-{pkg_name}"))
} else {
  fs::path_abs(out_arg)
}
if (fs::dir_exists(local_site_dir)) {
  fs::dir_delete(local_site_dir)
}
fs::dir_create(local_site_dir)

pkgdown::build_site(
  pkg = pkg_dir,
  preview = FALSE,
  install = TRUE,
  override = list(
    destination = local_site_dir,
    # Every page links back to the landing page that lists all packages, two
    # levels above each site (sites/<package>/).
    navbar = list(
      structure = list(
        left = c("all_packages", "intro", "reference", "articles", "tutorials", "news")
      ),
      components = list(
        all_packages = list(text = "All packages", href = "../../index.html")
      )
    )
  )
)

# Publishing is the workflow's job, not this script's: the sites of all
# packages are collected and committed to gh-pages together, because one
# upload per package from parallel jobs overwrites the others.
cli::cli_inform("Built pkgdown site for {pkg_name} in {local_site_dir}")
