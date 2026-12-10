test_that("audit_session creates directory, metadata, and print method", {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  sess <- audit_session(
    provider = "mock",
    model = "test-model",
    risk_tier = "supporting",
    project = "unit-test",
    base_dir = tmp
  )

  expect_s3_class(sess, "audit_session")
  expect_true(dir.exists(sess$session_dir))
  expect_true(file.exists(file.path(sess$session_dir, "metadata.json")))
  expect_equal(sess$metadata$risk_tier, "supporting")
  expect_equal(sess$metadata$project, "unit-test")

  # print should not error
  expect_output(print(sess), "audit_session")
})

test_that("chat records messages and approve works", {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  sess <- audit_session(provider = "mock", model = "m", base_dir = tmp)
  res <- chat(sess, prompt = "Hello world", code = "x <- 1")

  expect_true(is.list(res))
  expect_gte(length(res$session$messages), 2)
  expect_equal(tail(res$session$messages, 1)[[1]]$role, "assistant")

  ok <- approve(
    res$session,
    code = "x <- 1",
    reviewer = "tester",
    comment = "looks fine"
  )
  expect_true(ok)
  expect_true(file.exists(file.path(res$session$session_dir, "approvals.json")))
  expect_equal(length(res$session$approvals), 1)
  expect_true(nchar(res$session$approvals[[1]]$code_hash) > 10)
})

test_that("export_report and export_json produce expected content", {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  sess <- audit_session(
    provider = "mock",
    model = "test-model",
    project = "export-test",
    base_dir = tmp
  )
  res <- chat(sess, "Test", code = "y <- 2")
  approve(res$session, "y <- 2", "tester")

  report_path <- export_report(res$session)
  json_path <- export_json(res$session)

  expect_true(file.exists(report_path))
  expect_true(file.exists(json_path))

  lines <- readLines(report_path)
  expect_true(any(grepl("export-test", lines)))
  expect_true(any(grepl("Approvals", lines)))
  expect_true(any(grepl("SHA-256", lines)))
})

test_that("invalid risk_tier is rejected", {
  expect_error(
    audit_session(provider = "x", model = "y", risk_tier = "invalid"),
    "arg"
  )
})

test_that("audit_from_clinchat creates a session with chat_obj", {
  fake_chat <- list(model = "test-model", chat = function(x) "fake reply")
  class(fake_chat) <- "fake_chat"

  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  sess <- audit_from_clinchat(
    fake_chat,
    project = "clinchat-test",
    base_dir = tmp
  )

  expect_s3_class(sess, "audit_session")
  expect_equal(sess$metadata$project, "clinchat-test")
  expect_true(sess$metadata$has_chat_obj)
  expect_identical(sess$chat_obj, fake_chat)
})

test_that("export_pharma_report writes expected sections", {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  sess <- audit_session(
    provider = "mock",
    model = "m",
    project = "pharma-test",
    base_dir = tmp
  )
  res <- chat(sess, "Check derivation")
  approve(res$session, "x <- 1", "reviewer", "ok")

  path <- export_pharma_report(
    res$session,
    study_id = "STUDY-001",
    sap_reference = "Section 6.2"
  )

  expect_true(file.exists(path))
  lines <- readLines(path)
  expect_true(any(grepl("Context of Use", lines)))
  expect_true(any(grepl("STUDY-001", lines)))
  expect_true(any(grepl("Section 6.2", lines)))
  expect_true(any(grepl("Human Oversight", lines)))
  expect_true(any(grepl("Declaration", lines)))
})
