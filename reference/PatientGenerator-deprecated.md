# Deprecated PatientGenerator functions

The Shiny editor, test set listing and concept search functions moved to
PatientDesigner in PatientGenerator 0.3.0. Install PatientDesigner and
replace `PatientGenerator::` with `PatientDesigner::` for these six
functions. For example, use
[`PatientDesigner::patientDesigner()`](https://rdrr.io/pkg/PatientDesigner/man/patientDesigner.html)
to launch the editor.

## Usage

``` r
patientDesigner(
  path = NULL,
  makePublishable = FALSE,
  publishDir = file.path(getwd(), "PatientGeneratorApp"),
  overwritePublishDir = FALSE,
  launch.browser = FALSE,
  includeChat = FALSE,
  visibleTables = NULL
)

getTestSets(path = NULL)

hecateClient(baseUrl = NULL, timeoutMs = NULL, apiKey = NULL)

hecateSearch(
  query,
  vocabularyId = NULL,
  standardConcept = NULL,
  domainId = NULL,
  conceptClassId = NULL,
  limit = 20,
  client = hecateClient()
)

conceptSearchUI(id, buttonLabel = "Concept search")

conceptSearchServer(id, onConceptSelected = NULL, placeholderText = "")
```

## Arguments

- path:

  Optional directory containing JSON test sets.

- makePublishable:

  Create and run a publishable Shiny application.

- publishDir:

  Directory for the publishable application.

- overwritePublishDir:

  Allow overwriting files in an existing directory.

- launch.browser:

  Open a browser when running the publishable application.

- includeChat:

  Include the chat-driven dataset generator tab.

- visibleTables:

  Event tables to show initially. `NULL` shows all tables.

- baseUrl:

  Base URL of the Hecate API.

- timeoutMs:

  Request timeout in milliseconds.

- apiKey:

  Optional Hecate API key.

- query:

  Search text.

- vocabularyId, standardConcept, domainId, conceptClassId:

  Optional concept filters.

- limit:

  Maximum number of search results.

- client:

  Hecate API client.

- id:

  Shiny module namespace ID.

- buttonLabel:

  Label for the concept search button.

- onConceptSelected:

  Optional callback receiving the selected concept ID.

- placeholderText:

  Placeholder for the search input.

## Value

The result of the corresponding PatientDesigner function.

## Details

These wrappers warn and forward calls to PatientDesigner. They preserve
the original arguments and defaults, including the `PatientGeneratorApp`
directory for published apps. The new launcher defaults to
`PatientDesignerApp`.
