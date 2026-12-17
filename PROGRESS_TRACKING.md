# Methodology Development Progress Tracker

This document tracks the progress of each methodology package in the repository. Update the table below as development advances.

| Methodology Number | Development Started? | Current Status | Semantic Layer |
|--------------------|----------------------|----------------|----------------|
| AMS-I.A | Yes | Completed | Integrated (no semantic test) |
| AMS-I.B | Yes | Completed | Integrated |
| AMS-I.C | Yes | Completed | Integrated |
| AMS-I.D | Yes | Completed | Integrated |
| AMS-I.E | Yes | Completed | Integrated |
| AMS-I.F | Yes | Completed | Integrated |
| AMS-I.J | Yes | Completed | Integrated |
| AMS-II.C | Yes | Completed | Shapes only |
| AMS-II.D | Yes | Completed | Shapes only |
| AMS-II.E | Yes | Completed | Shapes only |
| AMS-II.F | Yes | Completed | Shapes only |
| AMS-II.G | Yes | Completed | Shapes only |
| AMS-II.H | Yes | Completed | Shapes only |
| AMS-II.Q | Yes | Completed | Shapes only |
| AMS-III.A | Yes | Completed | Shapes only |
| AMS-III.D | Yes | Completed | Shapes only |
| AMS-III.E | Yes | Completed | Shapes only |
| AMS-III.F | Yes | Completed | Shapes only |
| AMS-III.G | Yes | Completed | Shapes only |
| AMS-III.H | Yes | Completed | Shapes only |
| AMS-III.AJ | Yes | Completed | Shapes only |
| ACM0002 | Yes | Completed | Integrated |
| ACM0001 | Yes | Completed | Shapes only |
| ACM0012 | Yes | Completed | Shapes only |
| ACM0006 | Yes | Completed | Shapes only |
| ACM0008 | Yes | Completed | Shapes only |
| ACM0010 | Yes | Completed | Shapes only |
| ACM0018 | Yes | Completed | Shapes only |
| ACM0019 | Yes | Completed | Shapes only |
| ACM0009 | Yes | Completed | Shapes only |
| ACM0013 | Yes | Completed | Shapes only |

## Status Legend
- **Not Started** – No development work has begun.
- **In Progress** – Development work is actively underway.
- **Under Review** – Awaiting review or QA.
- **Completed** – Development and review are finished.
- **On Hold** – Development is paused pending external factors.

## Semantic Layer Legend
- **Not Started** – No SHACL shapes or ontology file.
- **Shapes only** – `inst/shacl/` shapes, `*_ontology.R` variable registry and semantic `check_applicability_*()` functions exist, but the meta-function has no `validate_applicability` flag.
- **Integrated** – As above, and the meta-function runs the semantic checks when `validate_applicability = TRUE`.

"Shapes only" is an accepted end state: the flag is not being rolled out further (decided 2026-12-17). See `SEMANTIC_EXPANSION.md` §11.

Add rows for new methodologies as they are initiated.
