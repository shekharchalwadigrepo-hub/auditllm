#' Create an audit session for LLM interactions
#'
#' Starts a new logged session that records model metadata, environment
#' snapshot, and subsequent interactions for audit purposes in regulated
#' environments.
#'
#' @param provider Character. LLM provider or client package name (e.g. "ellmer").
#' @param model Character. Model name or identifier.
#' @param risk_tier Character. One of "exploratory", "supporting", "critical".
#'   Default is "exploratory".
#' @param project Character or NULL. Optional project or study identifier.
#' @param user Character. User identifier. Defaults to `Sys.getenv("USER")`.
#' @param temperature Numeric. Generation temperature (logged for provenance).
#' @param seed Integer or NULL. Optional random seed (logged).
#' @param base_dir Character. Root directory for session artifacts.
#'   Defaults to "auditllm".
#' @param chat_obj Optional. A pre-configured chat object (e.g. from ellmer)
#'   that will be used for subsequent calls. Stored by reference.
#'
#' @return An object of class `audit_session`.
#' @importFrom rlang %||%
#' @importFrom stats setNames
#' @export
#' @examples
#' \dontrun{
#' sess <- audit_session(
#'   provider = "ellmer",
#'   model = "claude-3-5-sonnet",
#'   risk_tier = "supporting",
#'   project = "ADAM-QC"
#' )
#' }
audit_session <- function(
  provider,
  model,
  risk_tier = c("exploratory", "supporting", "critical"),
  project = NULL,
  user = Sys.getenv("USER", unset = "unknown"),
  temperature = 0.7,
  seed = NULL,
  base_dir = "auditllm",
  chat_obj = NULL
) {
  risk_tier <- match.arg(risk_tier)

  session_id <- paste0(
    format(Sys.time(), "%Y-%m-%d-%H-%M-%S"),
    "-",
    substr(digest::digest(paste(provider, model, Sys.time(), user), algo = "xxhash64"), 1, 8)
  )

  session_dir <- file.path(base_dir, "sessions", session_id)
  dir.create(session_dir, recursive = TRUE, showWarnings = FALSE)

  metadata <- list(
    session_id = session_id,
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    provider = provider,
    model = model,
    risk_tier = risk_tier,
    project = project,
    user = user,
    temperature = temperature,
    seed = seed,
    r_version = R.version.string,
    session_dir = normalizePath(session_dir, mustWork = FALSE),
    has_chat_obj = !is.null(chat_obj)
  )

  metadata$environment <- capture_environment()

  jsonlite::write_json(
    metadata,
    file.path(session_dir, "metadata.json"),
    pretty = TRUE,
    auto_unbox = TRUE
  )

  structure(
    list(
      metadata = metadata,
      messages = list(),
      approvals = list(),
      session_dir = session_dir,
      chat_obj = chat_obj
    ),
    class = "audit_session"
  )
}

#' Capture a lightweight environment snapshot for provenance
#'
#' @return A list with R version, platform, and package information.
#' @keywords internal
capture_environment <- function() {
  env <- list(
    r_version = R.version.string,
    platform = R.version$platform,
    os = Sys.info()[["sysname"]],
    captured_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  if (requireNamespace("renv", quietly = TRUE)) {
    try({
      status <- renv::status()
      env$renv_active <- !is.null(status)
      if (file.exists("renv.lock")) {
        env$renv_lock_hash <- digest::digest(file = "renv.lock", algo = "sha256")
      }
    }, silent = TRUE)
  }

  # Always include a sample of key packages
  key_pkgs <- c("ellmer", "renv", "jsonlite", "cli", "dplyr", "targets")
  installed <- utils::installed.packages()
  present <- intersect(key_pkgs, rownames(installed))
  if (length(present) > 0) {
    env$key_packages <- stats::setNames(
      installed[present, "Version"],
      present
    )
  }

  env
}

#' Record a chat interaction within an audit session
#'
#' If a `chat_obj` was supplied to [audit_session()], this function will
#' attempt to call it. Otherwise it records a structured mock response
#' (useful for testing and demonstration).
#'
#' @param session An `audit_session` object.
#' @param prompt Character. The user prompt.
#' @param code Character or NULL. Optional code context to include in the prompt.
#' @param system_prompt Character or NULL. Optional system prompt (logged only).
#'
#' @return A list with elements `reply`, `suggested_code`, and `session`.
#' @export
chat <- function(session, prompt, code = NULL, system_prompt = NULL) {
  if (!inherits(session, "audit_session")) {
    cli::cli_abort("{.arg session} must be an {.cls audit_session} object")
  }

  full_prompt <- prompt
  if (!is.null(code)) {
    full_prompt <- paste0(prompt, "\n\n```r\n", code, "\n```")
  }

  message_record <- list(
    role = "user",
    content = full_prompt,
    code_context = code,
    system_prompt = system_prompt,
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  reply_text <- NULL
  suggested_code <- NULL
  client_used <- "mock"
  error_msg <- NULL

  # Attempt real call if chat object was provided
  if (!is.null(session$chat_obj)) {
    tryCatch({
      # Generic call: most chat objects (ellmer, etc.) support $chat()
      if (is.function(session$chat_obj$chat)) {
        raw <- session$chat_obj$chat(full_prompt)
        reply_text <- if (is.character(raw)) raw else as.character(raw)
        client_used <- paste0(session$metadata$provider, "-live")
      }
    }, error = function(e) {
      error_msg <<- e$message
      cli::cli_alert_warning("Live chat call failed: {e$message}. Falling back to mock.")
    })
  }

  if (is.null(reply_text)) {
    reply_text <- glue::glue(
      "[MOCK] Response from {session$metadata$model} via {session$metadata$provider}.\n",
      "Prompt length: {nchar(full_prompt)} characters.\n",
      if (!is.null(error_msg)) paste0("Previous error: ", error_msg, "\n") else "",
      "This is a recorded mock for audit demonstration. ",
      "Supply a chat_obj to audit_session() for live calls."
    )
    if (!is.null(code)) {
      suggested_code <- paste0(
        "# AI-suggested code (mock)\n",
        "# Original hash: ", digest::digest(code, algo = "xxhash64"), "\n",
        code
      )
    }
  }

  reply_record <- list(
    role = "assistant",
    content = reply_text,
    suggested_code = suggested_code,
    client_used = client_used,
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  session$messages <- c(session$messages, list(message_record), list(reply_record))

  jsonlite::write_json(
    session$messages,
    file.path(session$session_dir, "messages.json"),
    pretty = TRUE,
    auto_unbox = TRUE
  )

  list(
    reply = reply_text,
    suggested_code = suggested_code,
    session = session
  )
}

#' Record explicit human approval of AI-suggested code
#'
#' @param session An `audit_session` object.
#' @param code Character. The code being approved.
#' @param reviewer Character. Identifier of the approving person.
#' @param comment Character or NULL. Optional review comment.
#'
#' @return Logical `TRUE` if the approval was recorded.
#' @export
approve <- function(session, code, reviewer, comment = NULL) {
  if (!inherits(session, "audit_session")) {
    cli::cli_abort("{.arg session} must be an {.cls audit_session} object")
  }
  if (missing(code) || !is.character(code) || length(code) != 1) {
    cli::cli_abort("{.arg code} must be a single character string")
  }

  approval <- list(
    code_hash = digest::digest(code, algo = "sha256"),
    code_preview = substr(code, 1, 200),
    reviewer = reviewer,
    comment = comment,
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )

  session$approvals <- c(session$approvals, list(approval))

  jsonlite::write_json(
    session$approvals,
    file.path(session$session_dir, "approvals.json"),
    pretty = TRUE,
    auto_unbox = TRUE
  )

  cli::cli_alert_success("Approval recorded for reviewer {.val {reviewer}}")
  TRUE
}

#' Export a human-readable audit report
#'
#' @param session An `audit_session` object.
#' @param file Character or NULL. Output path. Defaults to a file inside the session directory.
#'
#' @return Invisibly, the path to the written report.
#' @export
export_report <- function(session, file = NULL) {
  if (!inherits(session, "audit_session")) {
    cli::cli_abort("{.arg session} must be an {.cls audit_session} object")
  }

  if (is.null(file)) {
    file <- file.path(session$session_dir, "audit_report.md")
  }

  md <- c(
    "---",
    "title: LLM Audit Report",
    glue::glue("session_id: {session$metadata$session_id}"),
    "---",
    "",
    "# LLM Audit Report",
    "",
    glue::glue("**Session ID:** `{session$metadata$session_id}`"),
    glue::glue("**Created:** {session$metadata$created_at}"),
    glue::glue("**Provider / Model:** {session$metadata$provider} / {session$metadata$model}"),
    glue::glue("**Risk tier:** {session$metadata$risk_tier}"),
    glue::glue("**User:** {session$metadata$user}"),
    glue::glue("**Project:** {rlang::`%||%`(session$metadata$project, 'N/A')}"),
    glue::glue("**Temperature:** {session$metadata$temperature}"),
    if (!is.null(session$metadata$seed)) glue::glue("**Seed:** {session$metadata$seed}") else NULL,
    "",
    "## Environment",
    "",
    glue::glue("- R version: {session$metadata$r_version}"),
    glue::glue("- Platform: {session$metadata$environment$platform}"),
    ""
  )

  if (!is.null(session$metadata$environment$key_packages)) {
    md <- c(md, "### Key packages", "")
    for (nm in names(session$metadata$environment$key_packages)) {
      md <- c(md, glue::glue("- {nm}: {session$metadata$environment$key_packages[[nm]]}"))
    }
    md <- c(md, "")
  }

  md <- c(md, "## Messages", "")
  for (msg in session$messages) {
    md <- c(
      md,
      glue::glue("### {msg$role} ({msg$timestamp})"),
      "",
      "```",
      msg$content,
      "```",
      ""
    )
    if (!is.null(msg$suggested_code)) {
      md <- c(md, "**Suggested code:**", "", "```r", msg$suggested_code, "```", "")
    }
  }

  if (length(session$approvals) > 0) {
    md <- c(md, "## Approvals", "")
    for (appr in session$approvals) {
      md <- c(
        md,
        glue::glue("- **Reviewer:** {appr$reviewer} ({appr$timestamp})"),
        glue::glue("  - Comment: {rlang::`%||%`(appr$comment, 'None')}"),
        glue::glue("  - Code SHA-256: `{appr$code_hash}`"),
        ""
      )
    }
  }

  writeLines(md, file)
  cli::cli_alert_success("Report written to {.path {file}}")
  invisible(file)
}

#' Export the full session as JSON
#'
#' @param session An `audit_session` object.
#' @param file Character or NULL. Output path.
#'
#' @return Invisibly, the path to the JSON file.
#' @export
export_json <- function(session, file = NULL) {
  if (!inherits(session, "audit_session")) {
    cli::cli_abort("{.arg session} must be an {.cls audit_session} object")
  }

  if (is.null(file)) {
    file <- file.path(session$session_dir, "full_session.json")
  }

  # Do not serialize the live chat object
  payload <- list(
    metadata = session$metadata,
    messages = session$messages,
    approvals = session$approvals
  )

  jsonlite::write_json(payload, file, pretty = TRUE, auto_unbox = TRUE)
  cli::cli_alert_success("JSON written to {.path {file}}")
  invisible(file)
}

#' Print method for audit_session objects
#'
#' @param x An `audit_session` object.
#' @param ... Ignored.
#' @export
print.audit_session <- function(x, ...) {
  cli::cli_h1("audit_session")
  cli::cli_li("ID: {.val {x$metadata$session_id}}")
  cli::cli_li("Provider: {x$metadata$provider} / {x$metadata$model}")
  cli::cli_li("Risk: {x$metadata$risk_tier}")
  cli::cli_li("Messages: {length(x$messages)}")
  cli::cli_li("Approvals: {length(x$approvals)}")
  cli::cli_li("Directory: {.path {x$session_dir}}")
  invisible(x)
}

#' Create an audit session from a clinChat chat object
#'
#' Convenience wrapper that starts an `audit_session` using an existing
#' clinChat (or ellmer) chat object. Useful when you want audit logging
#' around exploratory clinical data chats.
#'
#' @param chat_obj A chat object created by `clinChat::create_clinical_chat()`
#'   or a compatible ellmer chat.
#' @param project Character or NULL. Optional project identifier.
#' @param risk_tier Character. Risk tier for the session.
#' @param ... Additional arguments passed to [audit_session()].
#'
#' @return An `audit_session` object ready for use with [chat()].
#' @export
#' @examples
#' \dontrun{
#' # library(clinChat)
#' # chat <- create_clinical_chat(trial_data)
#' # sess <- audit_from_clinchat(chat, project = "EXPLORATORY-001")
#' }
audit_from_clinchat <- function(
  chat_obj,
  project = NULL,
  risk_tier = "exploratory",
  ...
) {
  if (is.null(chat_obj)) {
    cli::cli_abort("{.arg chat_obj} must not be NULL")
  }

  # Best-effort extraction of model info
  model_name <- "clinChat-chat"
  provider <- "clinChat/ellmer"
  if (!is.null(chat_obj$model)) {
    model_name <- as.character(chat_obj$model)
  }

  audit_session(
    provider = provider,
    model = model_name,
    risk_tier = risk_tier,
    project = project,
    chat_obj = chat_obj,
    ...
  )
}

#' Export a pharma-oriented audit report
#'
#' Generates a Markdown report with sections commonly expected in
#' GxP / clinical programming reviews (context of use, risk, human oversight).
#'
#' @param session An `audit_session` object.
#' @param file Character or NULL. Output path.
#' @param study_id Character or NULL. Optional study identifier to include.
#' @param sap_reference Character or NULL. Optional SAP section reference.
#'
#' @return Invisibly, the path to the report.
#' @export
export_pharma_report <- function(
  session,
  file = NULL,
  study_id = NULL,
  sap_reference = NULL
) {
  if (!inherits(session, "audit_session")) {
    cli::cli_abort("{.arg session} must be an {.cls audit_session} object")
  }

  if (is.null(file)) {
    file <- file.path(session$session_dir, "pharma_audit_report.md")
  }

  md <- c(
    "---",
    "title: Pharma LLM Audit Report",
    glue::glue("session_id: {session$metadata$session_id}"),
    "---",
    "",
    "# Pharma / GxP LLM Interaction Audit Report",
    "",
    "## 1. Context of Use",
    "",
    glue::glue("- **Session ID:** `{session$metadata$session_id}`"),
    glue::glue("- **Project:** {rlang::`%||%`(session$metadata$project, 'N/A')}"),
    if (!is.null(study_id)) glue::glue("- **Study ID:** {study_id}") else NULL,
    glue::glue("- **Risk tier:** {session$metadata$risk_tier}"),
    glue::glue("- **User:** {session$metadata$user}"),
    glue::glue("- **Created:** {session$metadata$created_at}"),
    if (!is.null(sap_reference)) glue::glue("- **SAP reference:** {sap_reference}") else NULL,
    "",
    "## 2. Model and Configuration",
    "",
    glue::glue("- **Provider:** {session$metadata$provider}"),
    glue::glue("- **Model:** {session$metadata$model}"),
    glue::glue("- **Temperature:** {session$metadata$temperature}"),
    if (!is.null(session$metadata$seed)) glue::glue("- **Seed:** {session$metadata$seed}") else "- **Seed:** not set",
    "",
    "## 3. Environment Snapshot",
    "",
    glue::glue("- R version: {session$metadata$r_version}"),
    glue::glue("- Platform: {session$metadata$environment$platform %||% 'unknown'}"),
    ""
  )

  if (!is.null(session$metadata$environment$key_packages)) {
    md <- c(md, "Key packages:", "")
    for (nm in names(session$metadata$environment$key_packages)) {
      md <- c(md, glue::glue("- {nm} {session$metadata$environment$key_packages[[nm]]}"))
    }
    md <- c(md, "")
  }

  md <- c(
    md,
    "## 4. Interaction Log",
    "",
    "All prompts and responses are recorded below for traceability.",
    ""
  )

  for (i in seq_along(session$messages)) {
    msg <- session$messages[[i]]
    md <- c(
      md,
      glue::glue("### Message {i}: {msg$role} ({msg$timestamp})"),
      "",
      "```",
      msg$content,
      "```",
      ""
    )
  }

  md <- c(md, "## 5. Human Oversight / Approvals", "")
  if (length(session$approvals) == 0) {
    md <- c(md, "_No explicit approvals recorded._", "")
  } else {
    for (appr in session$approvals) {
      md <- c(
        md,
        glue::glue("- **Reviewer:** {appr$reviewer} ({appr$timestamp})"),
        glue::glue("  - Comment: {rlang::`%||%`(appr$comment, 'None')}"),
        glue::glue("  - Code SHA-256: `{appr$code_hash}`"),
        ""
      )
    }
  }

  md <- c(
    md,
    "## 6. Declaration",
    "",
    "This report was generated by the `auditllm` package to support review of AI-assisted work.",
    "The human reviewer remains accountable for any code or conclusions derived from the interaction.",
    "",
    glue::glue("Generated: {format(Sys.time(), '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC')}")
  )

  writeLines(md, file)
  cli::cli_alert_success("Pharma report written to {.path {file}}")
  invisible(file)
}
