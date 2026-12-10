# auditllm

This is a skeleton R package created as a starting point for auditable LLM interactions in regulated (e.g., pharma/GxP) settings.

## Package structure

- `R/audit_session.R` — core functions (`audit_session`, `chat`, `approve`, `export_report`, `export_json`)
- `vignettes/getting-started.Rmd` — introductory vignette
- `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `README.md`

## Next steps for development

1. Replace the mock response in `chat()` with real calls to `ellmer`, `LLMR`, or local models.
2. Improve environment snapshot (integrate `renv` when available).
3. Add proper roxygen documentation and run `devtools::document()`.
4. Expand tests.
5. Add more robust approval and risk workflows.

## Installing and testing locally

```r
# From the package directory
devtools::load_all()
# or
install.packages(".", repos = NULL, type = "source")
```
