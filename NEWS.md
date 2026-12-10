# auditllm 0.1.0

## Initial release

- Structured audit sessions for LLM interactions
- Full provenance logging (model, prompts, parameters, responses, environment)
- Human approval gates with code hashes
- Standard and pharma-oriented Markdown reports
- JSON export
- Optional live integration via chat objects (ellmer / clinChat)
- Convenience helper `audit_from_clinchat()`
- Comprehensive vignettes covering all main scenarios

## Changes

- Added `audit_from_clinchat()` convenience wrapper for clinChat / ellmer chat objects.
- Added `export_pharma_report()` with GxP-oriented sections (context of use, model config, human oversight, declaration).
- Suggested dependency on `clinChat`.
- Additional tests.

# auditllm 0.2.0

## Changes

- Added support for supplying a pre-configured chat object (`chat_obj`) for live calls.
- Improved environment snapshot with optional `renv` integration and key package versions.
- Better error handling and fallback to structured mock responses.
- Added `print.audit_session()` method.
- Stronger input validation in `approve()`.
- Expanded documentation and examples.
- Additional unit tests.
