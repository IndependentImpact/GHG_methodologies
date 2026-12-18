#!/usr/bin/env Rscript

# Builds the landing page that links to every package's pkgdown site.
#
#   Rscript tools/pkgdown/build_index.R --out index.html [--sites sites]
#
# With --sites, only packages that have a folder there are listed, so the page
# never links to a site that was not published. Base R only: the publish job
# of the pkgdown workflow runs this without installing any package.

index_escape_html <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  text <- gsub("\"", "&quot;", text, fixed = TRUE)
  gsub("'", "&#39;", text, fixed = TRUE)
}

index_first_match <- function(pattern, candidates) {
  for (candidate in candidates) {
    if (is.na(candidate)) next
    found <- regmatches(candidate, regexpr(pattern, candidate, perl = TRUE))
    if (length(found)) return(found)
  }
  NA_character_
}

index_entry <- function(root, pkg_dir) {
  fields <- read.dcf(
    file.path(root, pkg_dir, "DESCRIPTION"),
    fields = c("Package", "Title", "Description")
  )
  name <- fields[1, "Package"]
  title <- gsub("\\s+", " ", fields[1, "Title"])
  description <- gsub("\\s+", " ", fields[1, "Description"])

  scale <- if (grepl("CDMLargeScale", pkg_dir, fixed = TRUE)) {
    "large-scale"
  } else if (grepl("CDMSmallScale", pkg_dir, fixed = TRUE)) {
    "small-scale"
  } else {
    "other"
  }

  code <- index_first_match("ACM[0-9]{4}|AMS-[IVX]+\\.[A-Z]+", c(title, description))
  label <- gsub("\"", "", index_first_match("\"[^\"]+\"", description), fixed = TRUE)

  summary <- if (scale == "other" || is.na(code)) {
    paste0(index_escape_html(sub("\\.$", "", title)), ".")
  } else {
    methodology <- if (is.na(label)) code else paste(code, sub("\\.$", "", label))
    sprintf(
      "Implements the CDM %s methodology <strong>%s.</strong>",
      scale, index_escape_html(methodology)
    )
  }

  list(scale = scale, name = name, dir = pkg_dir, code = code, summary = summary)
}

build_index_html <- function(root, pkg_dirs, now = Sys.time()) {
  entries <- lapply(pkg_dirs, function(pkg_dir) index_entry(root, pkg_dir))
  entries <- entries[order(tolower(vapply(entries, `[[`, "", "name")))]

  section_titles <- c(
    "large-scale" = "Large-scale methodologies (ACM)",
    "small-scale" = "Small-scale methodologies (AMS)",
    "other" = "Shared packages"
  )

  sections <- unlist(lapply(names(section_titles), function(section) {
    in_section <- Filter(function(entry) entry$scale == section, entries)
    if (length(in_section) == 0) return(NULL)
    items <- unlist(lapply(in_section, function(entry) {
      c(
        "<li>",
        "  <div class=\"package-header\">",
        sprintf("    <a href=\"sites/%1$s/\">%1$s</a>", index_escape_html(entry$name)),
        if (!is.na(entry$code)) {
          sprintf("    <span class=\"package-code\">%s</span>", index_escape_html(entry$code))
        },
        "  </div>",
        sprintf("  <p class=\"package-summary\">%s</p>", entry$summary),
        sprintf("  <span class=\"package-path\">%s</span>", index_escape_html(entry$dir)),
        "</li>"
      )
    }))
    c(
      "    <section>",
      sprintf("      <h2>%s</h2>", section_titles[[section]]),
      "      <ul>",
      items,
      "      </ul>",
      "    </section>"
    )
  }))

  c(
    "<!DOCTYPE html>",
    "<html lang=\"en\">",
    "<head>",
    "  <meta charset=\"utf-8\" />",
    "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\" />",
    "  <title>GHG Methodologies pkgdown sites</title>",
    "  <style>",
    "    body { font-family: system-ui, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif; margin: 0; padding: 2rem; background: #f7f7f7; color: #222; }",
    "    main { max-width: 1024px; margin: 0 auto; background: white; padding: 2.5rem; border-radius: 12px; box-shadow: 0 10px 30px rgba(0, 0, 0, 0.08); }",
    "    h1 { font-size: 2.25rem; margin-bottom: 0.5rem; }",
    "    h2 { margin-top: 2.5rem; font-size: 1.5rem; border-bottom: 1px solid #e5e5e5; padding-bottom: 0.5rem; }",
    "    p.meta { color: #555; margin-top: 0; }",
    "    section:first-of-type h2 { margin-top: 2rem; }",
    "    ul { list-style: none; padding: 0; margin: 1.5rem 0 0; display: grid; grid-template-columns: repeat(auto-fill, minmax(300px, 1fr)); gap: 1.25rem; }",
    "    li { background: #fafafa; border: 1px solid #e5e5e5; border-radius: 10px; padding: 1.1rem 1.35rem; transition: transform 0.2s ease, box-shadow 0.2s ease; display: flex; flex-direction: column; gap: 0.75rem; }",
    "    li:hover { transform: translateY(-3px); box-shadow: 0 12px 20px rgba(0, 0, 0, 0.08); }",
    "    .package-header { display: flex; align-items: center; justify-content: space-between; gap: 0.75rem; }",
    "    a { color: #005a9c; font-weight: 600; text-decoration: none; font-size: 1.1rem; flex-grow: 1; }",
    "    a:hover, a:focus { text-decoration: underline; }",
    "    .package-code { display: inline-block; font-size: 0.85rem; font-weight: 600; color: #1a1a1a; background: #e3ecf7; border: 1px solid #c6d8f0; border-radius: 999px; padding: 0.2rem 0.6rem; letter-spacing: 0.03em; }",
    "    .package-summary { margin: 0; color: #333; line-height: 1.45; }",
    "    .package-path { display: inline-block; font-family: 'Fira Code', 'Source Code Pro', monospace; font-size: 0.85rem; color: #555; background: #eef2f7; padding: 0.2rem 0.55rem; border-radius: 6px; align-self: flex-start; }",
    "  </style>",
    "</head>",
    "<body>",
    "  <main>",
    "    <h1>GHG Methodology package documentation</h1>",
    sprintf(
      "    <p class=\"meta\">Last updated %s. Links point to each package's pkgdown site on GitHub Pages.</p>",
      format(now, "%Y-%m-%d %H:%M:%S %Z")
    ),
    sections,
    "    <p class=\"meta\">&copy; Nova Institute NPC. Licensed under <a href=\"https://creativecommons.org/licenses/by-nc-nd/4.0/\">CC BY-NC-ND 4.0</a>.</p>",
    "  </main>",
    "</body>",
    "</html>"
  )
}

index_package_dirs <- function(root) {
  descriptions <- list.files(root, pattern = "^DESCRIPTION$", recursive = TRUE)
  sort(dirname(descriptions[dirname(descriptions) != "."]))
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  option <- function(flag) {
    at <- match(flag, args)
    if (is.na(at) || at == length(args)) NULL else args[[at + 1]]
  }
  out <- option("--out")
  if (is.null(out)) stop("--out is required (path of the index.html to write).", call. = FALSE)
  root <- if (is.null(option("--root"))) "." else option("--root")
  pkg_dirs <- index_package_dirs(root)
  sites <- option("--sites")
  if (!is.null(sites)) {
    pkg_dirs <- pkg_dirs[vapply(pkg_dirs, function(pkg_dir) {
      name <- read.dcf(file.path(root, pkg_dir, "DESCRIPTION"), fields = "Package")[1, 1]
      dir.exists(file.path(sites, name))
    }, logical(1))]
  }
  if (length(pkg_dirs) == 0) stop("No packages to list.", call. = FALSE)
  writeLines(build_index_html(root, pkg_dirs), out)
  message("Wrote ", out, " listing ", length(pkg_dirs), " package(s)")
}
