# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this repo is

A collection of R packages that implement UNFCCC CDM (Clean Development Mechanism) GHG methodologies. Packages for the Paris Agreement Crediting Mechanism (Article 6.4) methodologies and tools are to be built here too, on the same template (decided 18 December 2026; none exists yet, the first planned are `a64Amt007` and `a64Amm003`). The standard they serve is in the private `ii-pacm-standard` repository. Each methodology is its own installable R package. All packages follow a strict shared template documented in `PACKAGE_DEVELOPMENT_TEMPLATE.md`.

## Package layout

```
CDMSmallScale/   # AMS-* packages (e.g. cdmAmsIa, cdmAmsIIIh)
CDMLargeScale/   # ACM* packages (e.g. cdmAcm0002)
CDMSemantic/     # cdmSemantic: shared helpers for the semantic applicability layer
tools/           # Shared automation scripts
```

Every package follows the standard R package layout with exactly four source file types under `R/`:
- `*_equations.R` — one function per numbered equation in the methodology
- `*_applicability.R` — helpers that evaluate quantitative applicability conditions
- `*_meta.R` — orchestrator functions that compose the equation-level functions
- `*_simulation.R` — `simulate_*()` functions using `DeclareDesign`

Most packages also have `*_ontology.R` (SHACL shape loaders and `variable_registry_*()`). Sixteen packages have a hand-maintained `NAMESPACE` that `devtools::document()` skips: add exports there by hand.

## Common commands

Run tests for a single package (from repo root):
```bash
Rscript -e "testthat::test_local('CDMSmallScale/cdmAmsIa')"
```

Run all large-scale package tests:
```bash
Rscript CDMLargeScale/run_tests.R
```

Document a package (regenerate man/ and NAMESPACE):
```bash
Rscript -e "devtools::document('CDMSmallScale/cdmAmsIa')"
```

Check a package (equivalent to `R CMD check --as-cran`):
```bash
Rscript -e "devtools::check('CDMSmallScale/cdmAmsIa')"
```

Build pkgdown site locally for all packages:
```bash
Rscript tools/pkgdown/preview_all_pkgdown.R
```

Scaffold/refresh `_pkgdown.yml` for all packages (requires `PKGDOWN_GITHUB_ORG` env var):
```bash
PKGDOWN_GITHUB_ORG=IndependentImpact Rscript tools/pkgdown/scaffold_pkgdown_yml.R
```

Trigger manual pkgdown rebuild via GitHub Actions:
```bash
gh workflow run pkgdown-matrix --ref main
```

## Mandatory conventions (from `PACKAGE_DEVELOPMENT_TEMPLATE.md`)

- **Every numbered equation** in the methodology source document maps to a dedicated R function.
- All functions accept tibbles and return tidyverse-compatible structures; must be vectorised and stateless.
- Full Roxygen2 docs required: `@param`, `@return`, `@examples`, `@seealso`. Run `devtools::document()` before committing.
- Every package exposes at least one `simulate_*()` function via `DeclareDesign` (in `Suggests`).
- Tests live in `tests/testthat/` and must cover equation functions (with numerical tolerances), applicability helpers with valid and invalid inputs, and simulation output shape/statistics.
- Vignettes never print a tibble raw: the setup chunk's `knit_print` method shows short data frames as plain `kable` tables and long ones (over 10 rows) as `DT` interactive tables (template §7).
- Each package needs a vignette at `vignettes/<package>-methodology.Rmd` with a fixed seven-section structure (see template §7).
- The vignette's Function Reference and Workflow Overview are generated from the package (`cdmSemantic::cdm_function_reference()`, `cdmSemantic::cdm_workflow_static()`), never written by hand. The workflow graph is read from the estimator's code, so the estimator must reach every equation function and name each intermediate result (`cdmSemantic::cdm_workflow_lint()` reports gaps).
- Package names: lowercase, no hyphens, `cdm` prefix, camelCase (e.g. `cdmAmsIa`, `cdmAcm0002`).
- Default author email for `DESCRIPTION`: `independentimpact.org` domain.
- Licence: CC BY-NC-ND 4.0, (c) Nova Institute NPC. Every `DESCRIPTION` has `License: CC BY-NC-ND 4.0` and `Copyright: Nova Institute NPC`; the text is in the root `LICENSE` only. Versions published before 18 December 2026 (up to `v0.2.0`) stay under Apache-2.0/MIT.

## Key cross-cutting files

| File | Purpose |
|---|---|
| `PACKAGE_DEVELOPMENT_TEMPLATE.md` | Authoritative spec for all packages — read this first |
| `VARIABLE_REGISTRY.md` | Shared symbol/variable definitions per methodology — keep consistent |
| `PROGRESS_TRACKING.md` | Status table for all methodology packages |
| `tools/registry/derive_variable_registry.R` | Proposes variable-registry rows (`inst/registry/variable-registry.csv`) from a package's simulated columns; never overwrites existing rows |
| `tools/fluree_demo.sh` | Starts/stops a local Fluree server for the Fluree vignettes and round-trip tests (`CDM_FLUREE_URL`) |
| `tools/list_packages.R` | Discovers all packages in repo; used by the local pkgdown scripts (CI applies the same rule in shell) |
| `tools/pkgdown/build_index.R` | Generates the landing page that links to every package site; run by the CI publish job |
| `tools/pkgdown/_pkgdown-template.yml` | Template for generating each package's pkgdown config |

## CI

GitHub Actions (`.github/workflows/pkgdown-matrix.yml`) runs `tools/pkgdown/build_single_pkgdown.R` for every package via a dynamic matrix of every directory holding a `DESCRIPTION`. Each package's site is built in its own job and uploaded as an artifact; a single `publish` job then commits all of them to `gh-pages` together, with a regenerated landing page, (one push per package from parallel jobs would overwrite the others). Pull requests build and assemble the sites without publishing; a push to `main`, a published release, or a manual run from `main` publishes them to `gh-pages` at `https://<org>.github.io/GHG_methodologies/sites/<package>/`.

Dependencies that are not on CRAN are named in the workflow's `extra-packages`: `cdmSemantic` (this repo), `shaclR` (GitHub, `NovaInstitute/shapeR`) and `novaRush` (GitHub, `NovaInstitute/novaRush`). `semanticModelR`, which `novaRush` suggests, is ignored there because it is a private repository CI cannot read. Every methodology package's job starts a throwaway Fluree server (`tools/fluree_demo.sh`) so that its Fluree vignette shows results. A new non-CRAN dependency must be added to the workflow or the build fails.

Publish a release (which rebuilds and deploys the sites):
```bash
gh release create v0.2.0 --target main --generate-notes
```
