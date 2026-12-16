#' Generate and refine synthetic OMOP CDM test sets
#'
#' Use `$prompt()` to create patients or change the current test set. Each
#' response must pass JSON schema validation before `$save()` can write it.
#' Check that the generated patients match the scenario you requested.
#'
#' @details Use [availableModels()] to check provider configuration and choose
#'   a model. OpenAI and Ollama use structured output. For Claude, the schema
#'   is included in the system prompt. All providers use local validation.
#' @returns A `patientChat` object that keeps the conversation and the latest
#'   validated response. A failed generation clears the response.
#' @import dplyr
#' @importFrom jsonlite fromJSON
#' @importFrom checkmate assertCharacter assertFileExists assertDirectoryExists
#' @importFrom tools file_path_sans_ext
#' @importFrom R6 R6Class
#' @importFrom cli cli_alert_success cli_progress_step
#' @export
#' @examples
#' \dontrun{
#' generator <- patientChat$new()
#' generator$prompt("Give me 5 patients")
#' generator$save("my_test")
#' }
patientChat <- R6::R6Class(
  classname = "patientChat",
  public = list(

    #' @field chat An ellmer chat instance
    chat = NULL,

    #' @field json_schema_path JSON schema to output structured results
    json_schema_path = NULL,

    #' @field response Latest validated test set, or `NULL`.
    response = NULL,

    #' @field codelist Optional data frame for looking up concept IDs.
    codelist = NULL,

    #' @description
    #' Start a conversation with a model.
    #' @param system_prompt Optional instructions for the model.
    #' @param model Model ID from [availableModels()]. For Anthropic and
    #'   Ollama, supply a model from the selected provider.
    #' @param PET Include the Pregnancy Extension Table in the default schema.
    #' @param jsonSchemaPath Optional path to a JSON schema that overrides `PET`.
    #' @param echo Console output mode passed to ellmer.
    #' @param codelist_data Optional data frame for looking up concept IDs.
    #' @param provider One of `"openai"`, `"anthropic"` or `"ollama"`.
    #' @param maxTokens Positive integer limiting output per response. By
    #'   default Claude uses 16,384 tokens and other providers use their defaults.
    #' @return A new `patientChat` object.
    initialize = function(
      system_prompt = NULL,
      model = "gpt-5.4",
      PET = FALSE,
      jsonSchemaPath = NULL,
      echo = c("none", "output", "all"),
      codelist_data = NULL,
      provider = "openai",
      maxTokens = NULL
    ) {

      # check JSON schema file -------------------------------
      private$.json_schema_check(
        jsonSchemaPath,
        PET
      )

      # System prompt ---------------------------------------
      if (is.null(system_prompt)) {
        system_prompt <- "You are an expert generator of synthetic patient data.
                          Your output must strictly adhere to the provided JSON schema.
                          All generated data, structure, tables, features and data types
                          must exclusively conform to the OMOP-CDM v5.4 standard.
                          Use unique person IDs and empty arrays for unused tables."
      }

      private$.provider <- provider
      self$chat <- new_provider_chat(
        provider, model, self$json_schema_path, maxTokens, system_prompt, echo
      )
      cli::cli_alert_success("{provider} chat created with {model}")

      # Codelist ---------------------------------------------
      if (!is.null(codelist_data)) {
        checkmate::assertDataFrame(codelist_data)
        if (all(c(
          "concept_id",
          "concept_name",
          "domain_id",
          "vocabulary_id",
          "standard_concept"
          ) %in% codelist_data |>
          names()
          )
          ) {
          self$codelist <- codelist_data
          self$chat$register_tool(
            private$.register_codelist_tool()
            )
          message("Codelist tool added")
        } else {
          stop(
            "Dataframe has missing columns: 'concept_id', 'concept_name', 'domain_id', 'vocabulary_id', 'standard_concept'"
            )
        }
      }
    },

    #' @description
    #' Generate or revise the test set.
    #' @param prompt A description of the synthetic patients or requested changes.
    #' @return The validated test set as a list, invisibly.
    prompt = function(prompt) {
      checkmate::assertCharacter(prompt)
      cli::cli_progress_step(
        msg = "Generating test patients",
        msg_done = "Test set created successfully",
        msg_failed = "Error or connection lost"
        )
      self$response <- NULL
      self$response <- generate_patients(
        self$chat, prompt, private$.provider, self$json_schema_path
      )
    },

    #' @description
    #' Encode the current test set as JSON.
    #' @return A JSON string.
    json_response = function() {
      if (is.null(self$response)) {
        stop("Generate a valid test set with $prompt() first.", call. = FALSE)
      }
      patient_json(self$response)
    },

    #' @description
    #' Returns the chat object
    output = function() {
      return(self$chat)
    },

    #' @description
    #' Retrieves and filters data from codelist_data
    #' @param concept_label Filters the concept_name in the codelist with details
    #' @param domain Filters the domain in the codelist with details.
    retrieveCodelist = function(
      concept_label = "Stage 1",
      domain = "Measurement"
    ) {
      checkmate::assertCharacter(concept_label)
      checkmate::assertCharacter(domain)
      domain_names <- self$codelist |>
        dplyr::pull(domain_id) |>
        unique()
      if (!domain %in% domain_names) {
        warning("domain not found in codelist")
      }
      result <- self$codelist %>%
        filter(stringr::str_detect(
          concept_name,
          stringr::regex(
            concept_label,
            ignore_case = TRUE
            )
          )
          ) |>
        dplyr::filter(domain_id == domain) |>
        jsonlite::toJSON(
          dataframe = "rows",
          auto_unbox = TRUE
          )
      return(result)
    },

    #' @description
    #' Saves the JSON test set to disk.
    #' @param name Name of the file
    #' @param path To save the file.
    #' If NULL, the package first tries `testthat::test_path("testCases")`,
    #' then checks `options(PatientGenerator.testSetDir = "...")`, and finally
    #' falls back to the package user data directory.
    save = function(
      name = "patient-chat-test",
      path = NULL
    ) {
      # Evaluate before opening the destination so a failed prompt cannot erase it.
      json <- self$json_response()
      if (is.null(path)) {
        path <- testSetDir(create = TRUE)
      } else {
        checkmate::assertCharacter(path)
        checkmate::assertDirectoryExists(path)
      }
      name <- tools::file_path_sans_ext(name)
      test_file_path <- file.path(
        path,
        paste0(
          name,
          ".json"
          )
        )
      write(json, file = test_file_path)
      cli::cli_alert_success("Test set saved to {.path {test_file_path} }")
    },

    #' @description List the models available from this chat's provider.
    #' @return A character vector of model IDs.
    availableModels = function() {
      availableModels(private$.provider)
    }
  ),

  private = list(
    .provider = NULL,

    .json_schema_check = function(jsonSchemaPath, PET) {
      checkmate::assertLogical(PET)
      if (is.null(jsonSchemaPath)) {
        if (isFALSE(PET)) {
          json_schema_path <- system.file(
            "jsonSchemas",
            "cdm54schema-complete.json",
            package = "PatientGenerator"
          )
          checkmate::assertFileExists(json_schema_path)
          self$json_schema_path <- json_schema_path
        } else {
          json_schema_path <- system.file(
            "jsonSchemas",
            "cdm54schema-PET.json",
            package = "PatientGenerator"
          )
          checkmate::assertFileExists(json_schema_path)
          self$json_schema_path <- json_schema_path
          }
        } else {
        checkmate::assertCharacter(jsonSchemaPath)
        checkmate::assertFileExists(jsonSchemaPath)
        is_json <- tryCatch({
          jsonlite::fromJSON(jsonSchemaPath)
          message("The file at 'jsonSchemaPath' can be parsed as JSON")
          self$json_schema_path <- jsonSchemaPath
        }, error = function(e) {
          stop("The file at 'jsonSchemaPath' cannot be parsed as JSON")
        })
      }
    },

    .register_codelist_tool = function() {
      retrieveCodelistTool <- ellmer::tool(
        fun = self$retrieveCodelist,
        description = "Retrieves data for concept_id search by concept_name and domain_id",
        name = "retrieveCodelist",
        arguments = list(
          concept_label = ellmer::type_string(
            description = "A regex to look up for a concept_name; the function uses stringr::regex to filter the concept_name"
            ),
          domain = ellmer::type_string(
            description = "One word typically a domain from the OMOP-CDM, currently only available now: 'Drug', 'Condition', 'Measurement', 'Observation', 'Procedure'"
            )
        )
      )
    }
  )
)
