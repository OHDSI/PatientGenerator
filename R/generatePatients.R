patient_json <- function(response) {
  jsonlite::toJSON(
    response, dataframe = "rows", pretty = TRUE,
    null = "null", na = "null", auto_unbox = TRUE
  )
}

parse_patient_json <- function(text) {
  # Only unwrap a single Markdown block enclosing the entire response.
  text <- sub(
    "^\\s*```(?:json)?\\s+([\\s\\S]*?)\\s*```\\s*$", "\\1",
    text, perl = TRUE, ignore.case = TRUE
  )
  jsonlite::parse_json(text)
}

generate_patients <- function(chat, prompt, provider, schema_path) {
  if (provider == "anthropic") {
    text <- chat$chat(prompt, echo = "none")
    if (identical(chat$last_turn()@json$stop_reason, "max_tokens")) {
      stop("Claude reached maxTokens. Increase maxTokens or request fewer patients.",
           call. = FALSE)
    }
    response <- parse_patient_json(text)
  } else {
    turns <- length(chat$get_turns())
    response <- tryCatch(
      chat$chat_structured(prompt, type = ellmer::type_from_schema(path = schema_path)),
      error = function(e) {
        # Some Ollama models fence JSON. ellmer fails while parsing that turn.
        if (provider != "ollama" || length(chat$get_turns()) <= turns) stop(e)
        choice <- chat$last_turn()@json$choices[[1]]
        text <- choice$message$content
        if (!identical(choice$finish_reason, "stop") ||
            !isTRUE(startsWith(trimws(text), "```"))) stop(e)
        parse_patient_json(text)
      }
    )
    result <- chat$last_turn()@json
    if (identical(result$status, "incomplete") ||
        identical(result$choices[[1]]$finish_reason, "length")) {
      stop("Incomplete response. Increase maxTokens or request fewer patients.",
           call. = FALSE)
    }
  }

  if (!is.list(response) || !length(response)) {
    stop("The model returned an empty or invalid test set.", call. = FALSE)
  }
  jsonvalidate::json_validate(
    patient_json(response), schema_path, engine = "ajv", error = TRUE
  )
  if ("person" %in% names(response)) {
    ids <- vapply(response$person, function(row) {
      if (is.null(row$person_id)) NA_real_ else row$person_id
    }, numeric(1))
    if (!length(ids) || anyNA(ids) || anyDuplicated(ids)) {
      stop("Each test set needs at least one person and unique, non-missing person IDs.",
           call. = FALSE)
    }
  }
  response
}
