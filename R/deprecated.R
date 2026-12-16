#' Deprecated PatientGenerator functions
#'
#' The Shiny editor, test set listing and concept search functions moved to
#' PatientDesigner in PatientGenerator 0.3.0. Install PatientDesigner and
#' replace `PatientGenerator::` with `PatientDesigner::` for these six functions.
#' For example, use `PatientDesigner::patientDesigner()` to launch the editor.
#'
#' These wrappers warn and forward calls to PatientDesigner. They preserve
#' the original arguments and defaults, including the `PatientGeneratorApp`
#' directory for published apps. The new launcher defaults to `PatientDesignerApp`.
#'
#' @param path Optional directory containing JSON test sets.
#' @param makePublishable Create and run a publishable Shiny application.
#' @param publishDir Directory for the publishable application.
#' @param overwritePublishDir Allow overwriting files in an existing directory.
#' @param launch.browser Open a browser when running the publishable application.
#' @param includeChat Include the chat-driven dataset generator tab.
#' @param visibleTables Event tables to show initially. `NULL` shows all tables.
#' @param baseUrl Base URL of the Hecate API.
#' @param timeoutMs Request timeout in milliseconds.
#' @param apiKey Optional Hecate API key.
#' @param query Search text.
#' @param vocabularyId,standardConcept,domainId,conceptClassId Optional concept filters.
#' @param limit Maximum number of search results.
#' @param client Hecate API client.
#' @param id Shiny module namespace ID.
#' @param buttonLabel Label for the concept search button.
#' @param onConceptSelected Optional callback receiving the selected concept ID.
#' @param placeholderText Placeholder for the search input.
#' @returns The result of the corresponding PatientDesigner function.
#' @name PatientGenerator-deprecated
#' @aliases conceptSearchModule
NULL

require_patient_designer <- function() {
  if (!requireNamespace("PatientDesigner", quietly = TRUE)) {
    stop(
      "Install the PatientDesigner package from https://github.com/mi-erasmusmc/PatientDesigner to use this function.",
      call. = FALSE
    )
  }
}

#' @rdname PatientGenerator-deprecated
#' @export
patientDesigner <- function(path = NULL,
                            makePublishable = FALSE,
                            publishDir = file.path(getwd(), "PatientGeneratorApp"),
                            overwritePublishDir = FALSE,
                            launch.browser = FALSE,
                            includeChat = FALSE,
                            visibleTables = NULL) {
  .Deprecated("PatientDesigner::patientDesigner", package = "PatientGenerator")
  require_patient_designer()
  PatientDesigner::patientDesigner(
    path = path,
    makePublishable = makePublishable,
    publishDir = publishDir,
    overwritePublishDir = overwritePublishDir,
    launch.browser = launch.browser,
    includeChat = includeChat,
    visibleTables = visibleTables
  )
}

#' @rdname PatientGenerator-deprecated
#' @export
getTestSets <- function(path = NULL) {
  .Deprecated("PatientDesigner::getTestSets", package = "PatientGenerator")
  require_patient_designer()
  PatientDesigner::getTestSets(path = path)
}

#' @rdname PatientGenerator-deprecated
#' @export
hecateClient <- function(baseUrl = NULL, timeoutMs = NULL, apiKey = NULL) {
  .Deprecated("PatientDesigner::hecateClient", package = "PatientGenerator")
  require_patient_designer()
  PatientDesigner::hecateClient(baseUrl = baseUrl, timeoutMs = timeoutMs, apiKey = apiKey)
}

#' @rdname PatientGenerator-deprecated
#' @export
hecateSearch <- function(
    query,
    vocabularyId = NULL,
    standardConcept = NULL,
    domainId = NULL,
    conceptClassId = NULL,
    limit = 20,
    client = hecateClient()) {
  .Deprecated("PatientDesigner::hecateSearch", package = "PatientGenerator")
  require_patient_designer()
  # Resolve the original default without calling a second deprecated wrapper.
  if (missing(client)) {
    client <- PatientDesigner::hecateClient()
  }
  PatientDesigner::hecateSearch(
    query = query,
    vocabularyId = vocabularyId,
    standardConcept = standardConcept,
    domainId = domainId,
    conceptClassId = conceptClassId,
    limit = limit,
    client = client
  )
}

#' @rdname PatientGenerator-deprecated
#' @export
conceptSearchUI <- function(id, buttonLabel = "Concept search") {
  .Deprecated("PatientDesigner::conceptSearchUI", package = "PatientGenerator")
  require_patient_designer()
  PatientDesigner::conceptSearchUI(id = id, buttonLabel = buttonLabel)
}

#' @rdname PatientGenerator-deprecated
#' @export
conceptSearchServer <- function(id, onConceptSelected = NULL, placeholderText = "") {
  .Deprecated("PatientDesigner::conceptSearchServer", package = "PatientGenerator")
  require_patient_designer()
  PatientDesigner::conceptSearchServer(
    id = id,
    onConceptSelected = onConceptSelected,
    placeholderText = placeholderText
  )
}
