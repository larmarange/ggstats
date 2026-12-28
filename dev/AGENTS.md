# AGENTS.md

Instructions for AI coding agents working on the **ggstats** R package.

## Git workflow

- **Do not commit directly.** All commits must be reviewed by a human
  before being made.
- Prepare changes in the working tree and let the user review and commit
  them.
- Do not push, create tags, or modify git history.

## Project notes

- R package extending `ggplot2` (\>= 4.0.0); see `DESCRIPTION`.
- Documentation is generated with roxygen2
  (`Config/roxygen2/version: 8.1.0`); run `devtools::document()` after
  changing roxygen comments, and commit regenerated `man/` files only as
  part of the human-reviewed changeset.
- Tests use testthat (edition 3) with vdiffr snapshots; run
  `devtools::test()` before proposing changes.
- Keep files listed in `.Rbuildignore` out of the package build.
