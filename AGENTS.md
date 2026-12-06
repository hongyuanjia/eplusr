# AGENTS.md

## Generated Package Files (`NAMESPACE` and `man/*.Rd`)

- Never manually edit `NAMESPACE` or any `man/*.Rd` file.
- Update exports, imports, and documentation only through roxygen2 comments in `R/`, then run `devtools::document()` to regenerate `NAMESPACE` and `man/*.Rd`.
