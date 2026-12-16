# Generate and refine synthetic OMOP CDM test sets

Generate and refine synthetic OMOP CDM test sets

Generate and refine synthetic OMOP CDM test sets

## Value

A `patientChat` object that keeps the conversation and the latest
validated response. A failed generation clears the response.

## Details

Use `$prompt()` to create patients or change the current test set. Each
response must pass JSON schema validation before `$save()` can write it.
Check that the generated patients match the scenario you requested.

Use
[`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md)
to check provider configuration and choose a model. OpenAI and Ollama
use structured output. For Claude, the schema is included in the system
prompt. All providers use local validation.

## Public fields

- `chat`:

  An ellmer chat instance

- `json_schema_path`:

  JSON schema to output structured results

- `response`:

  Latest validated test set, or `NULL`.

- `codelist`:

  Optional data frame for looking up concept IDs.

## Methods

### Public methods

- [`patientChat$new()`](#method-patientChat-new)

- [`patientChat$prompt()`](#method-patientChat-prompt)

- [`patientChat$json_response()`](#method-patientChat-json_response)

- [`patientChat$output()`](#method-patientChat-output)

- [`patientChat$retrieveCodelist()`](#method-patientChat-retrieveCodelist)

- [`patientChat$save()`](#method-patientChat-save)

- [`patientChat$availableModels()`](#method-patientChat-availableModels)

- [`patientChat$clone()`](#method-patientChat-clone)

------------------------------------------------------------------------

### Method `new()`

Start a conversation with a model.

#### Usage

    patientChat$new(
      system_prompt = NULL,
      model = "gpt-5.4",
      PET = FALSE,
      jsonSchemaPath = NULL,
      echo = c("none", "output", "all"),
      codelist_data = NULL,
      provider = "openai",
      maxTokens = NULL
    )

#### Arguments

- `system_prompt`:

  Optional instructions for the model.

- `model`:

  Model ID from
  [`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md).
  For Anthropic and Ollama, supply a model from the selected provider.

- `PET`:

  Include the Pregnancy Extension Table in the default schema.

- `jsonSchemaPath`:

  Optional path to a JSON schema that overrides `PET`.

- `echo`:

  Console output mode passed to ellmer.

- `codelist_data`:

  Optional data frame for looking up concept IDs.

- `provider`:

  One of `"openai"`, `"anthropic"` or `"ollama"`.

- `maxTokens`:

  Positive integer limiting output per response. By default Claude uses
  16,384 tokens and other providers use their defaults.

#### Returns

A new `patientChat` object.

------------------------------------------------------------------------

### Method [`prompt()`](https://rdrr.io/r/utils/prompt.html)

Generate or revise the test set.

#### Usage

    patientChat$prompt(prompt)

#### Arguments

- `prompt`:

  A description of the synthetic patients or requested changes.

#### Returns

The validated test set as a list, invisibly.

------------------------------------------------------------------------

### Method `json_response()`

Encode the current test set as JSON.

#### Usage

    patientChat$json_response()

#### Returns

A JSON string.

------------------------------------------------------------------------

### Method `output()`

Returns the chat object

#### Usage

    patientChat$output()

------------------------------------------------------------------------

### Method `retrieveCodelist()`

Retrieves and filters data from codelist_data

#### Usage

    patientChat$retrieveCodelist(concept_label = "Stage 1", domain = "Measurement")

#### Arguments

- `concept_label`:

  Filters the concept_name in the codelist with details

- `domain`:

  Filters the domain in the codelist with details.

------------------------------------------------------------------------

### Method [`save()`](https://rdrr.io/r/base/save.html)

Saves the JSON test set to disk.

#### Usage

    patientChat$save(name = "patient-chat-test", path = NULL)

#### Arguments

- `name`:

  Name of the file

- `path`:

  To save the file. If NULL, the package first tries
  `testthat::test_path("testCases")`, then checks
  `options(PatientGenerator.testSetDir = "...")`, and finally falls back
  to the package user data directory.

------------------------------------------------------------------------

### Method [`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md)

List the models available from this chat's provider.

#### Usage

    patientChat$availableModels()

#### Returns

A character vector of model IDs.

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    patientChat$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
if (FALSE) { # \dontrun{
generator <- patientChat$new()
generator$prompt("Give me 5 patients")
generator$save("my_test")
} # }
```
