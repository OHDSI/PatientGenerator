#' List models available to a chat provider
#'
#' @param provider One of `"openai"`, `"anthropic"` or `"ollama"`.
#' @details Set `OPENAI_API_KEY` or `ANTHROPIC_API_KEY` for the corresponding
#'   service. Ollama uses `OLLAMA_BASE_URL` (default `http://localhost:11434`).
#' @returns A character vector of model IDs.
#' @export
availableModels <- function(provider = "openai") {
  checkmate::assertChoice(provider, c("openai", "anthropic", "ollama"))
  if (provider == "ollama") {
    return(ellmer::models_ollama(
      base_url = Sys.getenv("OLLAMA_BASE_URL", "http://localhost:11434")
    )$id)
  }

  key <- switch(provider, openai = "OPENAI_API_KEY", anthropic = "ANTHROPIC_API_KEY")
  if (!nzchar(Sys.getenv(key))) {
    stop("Set ", key, " to use ", provider, ".", call. = FALSE)
  }
  switch(provider,
    openai = ellmer::models_openai()$id,
    anthropic = ellmer::models_anthropic()$id
  )
}

new_provider_chat <- function(provider, model, schema_path, max_tokens,
                              system_prompt = NULL, echo = "none") {
  checkmate::assertCount(max_tokens, positive = TRUE, null.ok = TRUE)
  checkmate::assertString(model, min.chars = 1)
  models <- availableModels(provider)
  if (!length(models)) {
    stop("No models available for ", provider, ".", call. = FALSE)
  }
  if (!model %in% models) {
    stop(
      model, " is unavailable for ", provider, ". Available models include ",
      paste(utils::head(models, 10), collapse = ", "), ".", call. = FALSE
    )
  }

  if (provider == "anthropic") {
    # The full CDM schemas exceed Claude's strict output limit on nullable fields.
    schema <- jsonlite::minify(paste(readLines(schema_path, warn = FALSE), collapse = "\n"))
    system_prompt <- paste(
      system_prompt,
      "Return only a complete JSON object matching the following JSON schema.",
      "Include all required properties and use empty arrays for unused tables.",
      schema, sep = "\n"
    )
    if (is.null(max_tokens)) max_tokens <- 16384L
  }

  switch(provider,
    openai = ellmer::chat_openai(
      model = model, system_prompt = system_prompt, echo = echo,
      api_args = if (is.null(max_tokens)) list() else list(max_output_tokens = max_tokens)
    ),
    anthropic = ellmer::chat_anthropic(
      model = model, system_prompt = system_prompt, echo = echo,
      params = ellmer::params(max_tokens = max_tokens)
    ),
    ollama = ellmer::chat_ollama(
      model = model, system_prompt = system_prompt, echo = echo,
      params = ellmer::params(max_tokens = max_tokens, temperature = 0)
    )
  )
}
