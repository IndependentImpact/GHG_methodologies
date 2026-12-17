#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  if (!requireNamespace("here", quietly = TRUE)) {
    stop("The 'here' package is required. Install it with install.packages('here').", call. = FALSE)
  }
  if (!requireNamespace("fs", quietly = TRUE)) {
    stop("The 'fs' package is required. Install it with install.packages('fs').", call. = FALSE)
  }
  if (!requireNamespace("purrr", quietly = TRUE)) {
    stop("The 'purrr' package is required. Install it with install.packages('purrr').", call. = FALSE)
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
  if (!requireNamespace("pkgbuild", quietly = TRUE)) {
    stop("The 'pkgbuild' package is required. Install it with install.packages('pkgbuild').", call. = FALSE)
  }
  if (!requireNamespace("withr", quietly = TRUE)) {
    stop("The 'withr' package is required. Install it with install.packages('withr').", call. = FALSE)
  }
  if (!requireNamespace("gert", quietly = TRUE)) {
    stop("The 'gert' package is required. Install it with install.packages('gert').", call. = FALSE)
  }
})

source(fs::path("tools", "list_packages.R"))

root <- here::here()
pkg_dirs <- list_repo_packages(root)

if (length(pkg_dirs) == 0) {
  cli::cli_abort("No packages were discovered in the repository.")
}

pkg_info <- purrr::map(pkg_dirs, function(pkg_dir) {
  abs_pkg_dir <- fs::path(root, pkg_dir)
  pkg_name <- read.dcf(fs::path(abs_pkg_dir, "DESCRIPTION"), "Package")[1, 1]

  list(
    name = pkg_name,
    dir = pkg_dir,
    abs_dir = abs_pkg_dir
  )
})

source(fs::path("tools", "pkgdown", "build_index.R"))

update_pkgdown_index <- function(root, pkg_info) {
  cli::cli_inform("Updating pkgdown index page")

  worktree_dir <- fs::path(tempdir(), "gh-pages-index")

  if (fs::dir_exists(worktree_dir)) {
    fs::dir_delete(worktree_dir)
  }

  worktree_created <- FALSE

  cleanup_worktree <- function() {
    if (worktree_created) {
      try(
        withr::with_dir(
          root,
          system2(
            "git",
            c("worktree", "remove", "--force", worktree_dir),
            stdout = FALSE,
            stderr = FALSE
          )
        ),
        silent = TRUE
      )
    }

    if (fs::dir_exists(worktree_dir)) {
      try(fs::dir_delete(worktree_dir), silent = TRUE)
    }
  }

  on.exit(cleanup_worktree(), add = TRUE)

  add_result <- tryCatch(
    withr::with_dir(
      root,
      system2(
        "git",
        c("worktree", "add", worktree_dir, "gh-pages"),
        stdout = TRUE,
        stderr = TRUE
      )
    ),
    error = function(err) {
      cli::cli_warn("Skipping index update because the 'gh-pages' worktree could not be created: {err$message}")
      return(NULL)
    }
  )

  if (is.null(add_result)) {
    return(invisible(NULL))
  }

  status_code <- attr(add_result, "status")

  if (!is.null(status_code) && status_code != 0) {
    cli::cli_warn(
      "Skipping index update because the 'gh-pages' worktree could not be created: {paste(add_result, collapse = '\n')}"
    )
    return(invisible(NULL))
  }

  worktree_created <- TRUE

  index_html <- build_index_html(root, purrr::map_chr(pkg_info, "dir"))
  index_path <- fs::path(worktree_dir, "index.html")
  writeLines(index_html, index_path)

  if (nrow(gert::git_status(repo = worktree_dir)) == 0) {
    cli::cli_inform("Index page already up to date")
    return(invisible(NULL))
  }

  gert::git_add(repo = worktree_dir, files = "index.html")

  committed <- tryCatch(
    {
      gert::git_commit(repo = worktree_dir, message = "Update pkgdown index")
      TRUE
    },
    error = function(err) {
      cli::cli_warn("Unable to commit index update: {err$message}")
      FALSE
    }
  )

  if (!committed) {
    return(invisible(NULL))
  }

  remotes <- tryCatch(
    gert::git_remote_list(repo = worktree_dir),
    error = function(err) {
      cli::cli_warn("Unable to list git remotes for pushing: {err$message}")
      return(data.frame())
    }
  )

  if (nrow(remotes) == 0) {
    cli::cli_inform("No git remotes configured; skipping push of index update")
    return(invisible(NULL))
  }

  tryCatch(
    gert::git_push(repo = worktree_dir),
    error = function(err) {
      cli::cli_warn("Failed to push index update: {err$message}")
    }
  )
}

purrr::walk(pkg_info, function(info) {
  abs_pkg_dir <- info$abs_dir
  pkg_dir <- info$dir
  pkg_name <- info$name
  cli::cli_inform("Building source package for {pkg_name} ({pkg_dir})")

  pkg_tarball <- pkgbuild::build(
    path = abs_pkg_dir,
    dest_path = tempdir(),
    quiet = TRUE
  )

  temp_lib <- fs::path(tempdir(), glue::glue("lib-{pkg_name}"))

  if (fs::dir_exists(temp_lib)) {
    fs::dir_delete(temp_lib)
  }
  fs::dir_create(temp_lib)

  utils::install.packages(
    pkg_tarball,
    repos = NULL,
    type = "source",
    lib = temp_lib,
    quiet = TRUE
  )

  cli::cli_inform("Building pkgdown site for {pkg_name} ({pkg_dir})")

  local_site_dir <- fs::path(tempdir(), glue::glue("pkgdown-site-{pkg_name}"))

  if (fs::dir_exists(local_site_dir)) {
    fs::dir_delete(local_site_dir)
  }
  fs::dir_create(local_site_dir)

  withr::with_libpaths(temp_lib, action = "prefix", {
    pkgdown::build_site(
      pkg = abs_pkg_dir,
      override = list(destination = local_site_dir),
      preview = FALSE
    )

    pkgdown::deploy_to_branch(
      pkg = abs_pkg_dir,
      branch = "gh-pages",
      subdir = fs::path("sites", pkg_name),
      clean = FALSE,
      commit_message = glue::glue("Build pkgdown for {pkg_name}")
    )
  })

  if (fs::dir_exists(temp_lib)) {
    fs::dir_delete(temp_lib)
  }

  if (fs::file_exists(pkg_tarball)) {
    fs::file_delete(pkg_tarball)
  }
})

update_pkgdown_index(root, pkg_info)

cli::cli_inform("All pkgdown sites built and deployed.")
