#' Generate a synthetic OMOP CDM test set from one prompt
#'
#' Use [patientChat] for follow-up prompts and saving a test set to disk.
#' See [availableModels()] for provider configuration.
#'
#' @param prompt A description of the synthetic patients to generate.
#' @param model Model ID from [availableModels()]. For Anthropic and Ollama,
#'   supply a model from the selected provider.
#' @param jsonSchemaPath Path to a JSON schema. Defaults to the complete
#'   OMOP CDM 5.4 schema without the Pregnancy Extension Table.
#' @param provider One of `"openai"`, `"anthropic"` or `"ollama"`.
#' @param maxTokens Positive integer limiting output per response. By
#'   default Claude uses 16,384 tokens and other providers use their defaults.
#' @returns The validated test set as a list.
#' @importFrom jsonlite fromJSON
#' @export
patientChatNaive <- function(prompt = "### Give me a sample of five patients",
                             model = "gpt-5.2",
                             jsonSchemaPath = NULL,
                             provider = "openai",
                             maxTokens = NULL) {

  # Check params ---------------------------------------------------------------
  checkmate::assertCharacter(prompt)
  if (!is.null(jsonSchemaPath)) {
    checkmate::assertCharacter(jsonSchemaPath)
    tryCatch({
      jsonlite::fromJSON(jsonSchemaPath)
    }, error = function(e) {
      stop("jsonSchemaPath doesn't lead to a JSON file")
    })
  } else {
    jsonSchemaPath <- system.file("jsonSchemas",
                                  "cdm54schema-complete.json",
                                  package = "PatientGenerator")
    checkmate::assertFileExists(jsonSchemaPath)
  }

  chat <- new_provider_chat(provider, model, jsonSchemaPath, maxTokens)
  generate_patients(chat, prompt, provider, jsonSchemaPath)
}
