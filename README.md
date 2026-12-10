# auditllm

**Audit trails and provenance for LLM interactions in R**, designed for regulated environments (e.g. pharmaceutical GxP).

## Purpose

`auditllm` adds the missing traceability layer that most LLM client packages lack:

- Full provenance logging (model, prompts, parameters, responses, environment)
- Explicit human approval gates with code hashes
- Audit-ready Markdown and JSON exports
- Optional live integration via a pre-configured chat object (ellmer, etc.)

It is complementary to packages such as `clinChat` (conversational interfaces) and does not replace them.

## Installation

```r
# From the source tarball or after cloning
# install.packages("path/to/auditllm_0.1.0.tar.gz", repos = NULL, type = "source")

# Or during development
# remotes::install_github("shekharchalwadigrepo-hub/auditllm")
```

## Quick start

```r
library(auditllm)

# Basic session (mock responses)
sess <- audit_session(
  provider = "ellmer",
  model = "claude-3-5-sonnet",
  risk_tier = "supporting",
  project = "ADAM-derivation-QC"
)

res <- chat(
  sess,
  prompt = "Review this derivation for common issues.",
  code = "advs <- advs %>% mutate(aval = if_else(is.na(aval), 0, aval))"
)

approve(
  res$session,
  code = res$suggested_code %||% "no code",
  reviewer = "analyst@company.com",
  comment = "Reviewed against SAP section 6.2"
)

export_report(res$session)
export_json(res$session)
```

### Live calls (optional)

```r
# If you already have an ellmer chat object
# library(ellmer)
# chat_obj <- chat_openai(model = "gpt-4o-mini")  # or chat_claude(), etc.
# sess <- audit_session(..., chat_obj = chat_obj)
# Then chat() will attempt a live call and still log everything.
```

## Examples

See the vignettes for complete walkthroughs:

- `vignette("getting-started", package = "auditllm")`
- `vignette("full-examples", package = "auditllm")` — covers exploratory, supporting, critical, clinChat integration, multi-turn, and both report types.

## Status

Version 0.2.0 — functional logging, approval, and export paths with live-client support when a chat object is supplied. Suitable as a starting point for production use or further extension.

## License

MIT
