test_that("provider selection preserves the OpenAI API and Designer model refresh", {
  withr::local_envvar(c(OPENAI_API_KEY = "test", ANTHROPIC_API_KEY = "test"))
  testthat::local_mocked_bindings(
    models_openai = function() data.frame(id = "openai-test"),
    models_anthropic = function() data.frame(id = "claude-test"),
    .package = "ellmer"
  )
  expect_equal(availableModels(), "openai-test")
  expect_equal(availableModels("anthropic"), "claude-test")
  generator <- patientChat$new(NULL, "openai-test", TRUE)
  expect_equal(generator$availableModels(), "openai-test")
  expect_equal(basename(generator$json_schema_path), "cdm54schema-PET.json")
  expect_error(patientChatNaive("one", "missing"), "openai-test")
  expect_error(patientChat$new(model = "missing"), "openai-test")
  expect_error(patientChat$new(maxTokens = -1), "max_tokens")

  app <- patientDesigner(path = withr::local_tempdir(), includeChat = TRUE)
  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(chat_model = "openai-test", refresh_chat_models = 1)
    expect_match(chat_status(), "Loaded 1")
  })
})

test_that("OpenAI receives the output token limit and preserves service errors", {
  withr::local_envvar(c(OPENAI_API_KEY = "test"))
  testthat::local_mocked_bindings(
    models_openai = function() data.frame(id = "openai-test"),
    .package = "ellmer"
  )
  httr2::local_mocked_responses(function(req) {
    expect_equal(req$body$data$max_output_tokens, 2200)
    stop("Service unavailable")
  })
  generator <- patientChat$new(model = "openai-test", maxTokens = 2200L)
  expect_error(generator$prompt("One patient"), "Service unavailable")
  expect_null(generator$response)
})

test_that("credentials and empty catalogs give actionable errors", {
  withr::local_envvar(c(OPENAI_API_KEY = NA, ANTHROPIC_API_KEY = NA))
  expect_error(availableModels(), "OPENAI_API_KEY")
  expect_error(availableModels("anthropic"), "ANTHROPIC_API_KEY")
  expect_error(availableModels("unknown"), "provider")
  testthat::local_mocked_bindings(
    models_ollama = function(base_url) data.frame(id = character()),
    .package = "ellmer"
  )
  expect_error(patientChat$new(model = "missing", provider = "ollama"), "No models")
})

test_that("Claude responses are checked before saving or replacing a test set", {
  withr::local_envvar(c(ANTHROPIC_API_KEY = "test"))
  testthat::local_mocked_bindings(
    models_anthropic = function() data.frame(id = "claude-test"),
    .package = "ellmer"
  )
  path <- testthat::test_path("testCases", "patient_chat_ovarian_stages.json")
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  reason <- "end_turn"
  httr2::local_mocked_responses(function(req) {
    expect_true(endsWith(req$url, "/messages"))
    expect_equal(req$body$data$max_tokens, 8000)
    httr2::response_json(body = list(
      id = "msg_example", model = "claude-test", type = "message", role = "assistant",
      content = list(list(type = "text", text = text)), stop_reason = reason,
      usage = list(input_tokens = 20, cache_creation_input_tokens = 0,
                   cache_read_input_tokens = 0, output_tokens = 50)
    ))
  })

  tmp <- withr::local_tempdir()
  generator <- patientChat$new(provider = "anthropic", model = "claude-test", maxTokens = 8000)
  expect_equal(generator$availableModels(), "claude-test")
  generator$prompt("Five patients")
  generator$save("example", path = tmp)
  file <- file.path(tmp, "example.json")
  expect_equal(nrow(jsonlite::fromJSON(file)$person), 5L)
  before <- readLines(file)
  reason <- "max_tokens"
  # Newer ellmer versions also warn before returning truncated text.
  expect_error(suppressWarnings(generator$prompt("More patients")), "maxTokens")
  expect_error(generator$save("example", path = tmp), "valid test set")
  expect_identical(readLines(file), before)

  reason <- "end_turn"
  for (text in c("null", "[]", "{}", "{", '{"person":[]}')) {
    expect_error(generator$prompt("One patient"))
    expect_null(generator$response)
  }
  duplicate <- jsonlite::read_json(path)
  duplicate$person[[2]] <- duplicate$person[[1]]
  text <- jsonlite::toJSON(duplicate, auto_unbox = TRUE, null = "null")
  expect_error(generator$prompt("Two patients"), "unique")
})

test_that("Ollama uses the configured host and accepts a single fenced JSON block", {
  host <- "http://127.0.0.1:41234"
  withr::local_envvar(c(OLLAMA_BASE_URL = host, OPENAI_API_KEY = NA, ANTHROPIC_API_KEY = NA))
  path <- testthat::test_path("testCases", "patient_chat_ovarian_stages.json")
  text <- paste("```json", paste(readLines(path, warn = FALSE), collapse = "\n"), "```", sep = "\n")
  finish <- "stop"
  httr2::local_mocked_responses(function(req) {
    expect_true(startsWith(req$url, paste0(host, "/")))
    if (endsWith(req$url, "/api/tags")) {
      return(httr2::response_json(body = list(models = list(list(
        name = "demo:latest", modified_at = "2026-01-02T00:00:00Z", size = 1L
      )))))
    }
    if (endsWith(req$url, "/api/show")) {
      return(httr2::response_json(body = list(capabilities = list("completion"))))
    }
    expect_true(endsWith(req$url, "/chat/completions"))
    httr2::response_json(body = list(
      id = "chatcmpl_test", model = "demo",
      choices = list(list(index = 0, finish_reason = finish,
                          message = list(role = "assistant", content = text))),
      usage = list(prompt_tokens = 21, completion_tokens = 52)
    ))
  })
  expect_equal(availableModels("ollama"), "demo")
  expect_error(patientChat$new(provider = "ollama", model = "missing"), "demo")
  response <- patientChatNaive("Generate five patients", "demo", provider = "ollama")
  expect_length(response$person, 5L)
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  finish <- "length"
  expect_error(
    patientChatNaive("One patient", "demo", provider = "ollama"),
    "Incomplete|truncated"
  )
})
