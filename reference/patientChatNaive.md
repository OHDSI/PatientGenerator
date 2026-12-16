# Generate a synthetic OMOP CDM test set from one prompt

Use
[patientChat](https://mi-erasmusmc.github.io/PatientGenerator/reference/patientChat.md)
for follow-up prompts and saving a test set to disk. See
[`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md)
for provider configuration.

## Usage

``` r
patientChatNaive(
  prompt = "### Give me a sample of five patients",
  model = "gpt-5.2",
  jsonSchemaPath = NULL,
  provider = "openai",
  maxTokens = NULL
)
```

## Arguments

- prompt:

  A description of the synthetic patients to generate.

- model:

  Model ID from
  [`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md).
  For Anthropic and Ollama, supply a model from the selected provider.

- jsonSchemaPath:

  Path to a JSON schema. Defaults to the complete OMOP CDM 5.4 schema
  without the Pregnancy Extension Table.

- provider:

  One of `"openai"`, `"anthropic"` or `"ollama"`.

- maxTokens:

  Positive integer limiting output per response. By default Claude uses
  16,384 tokens and other providers use their defaults.

## Value

The validated test set as a list.
