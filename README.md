
# PatientGenerator

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/PatientGenerator)](https://CRAN.R-project.org/package=PatientGenerator)
[![R CMD
check](https://github.com/OHDSI/PatientGenerator/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/OHDSI/PatientGenerator/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/OHDSI/PatientGenerator/graph/badge.svg)](https://app.codecov.io/gh/OHDSI/PatientGenerator)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

`PatientGenerator` facilitates the creation of synthetic test datasets
for the OMOP Common Data Model (CDM) using two complementary approaches:

- **`patientChat`**: Generates structured patient JSON files using Large
  Language Models (LLMs).
- **`patientDesigner`**: Provides a D3-based Shiny interface for
  reviewing and editing CDM test sets.

### Installation

``` r
# From CRAN
install.packages("PatientGenerator")

# install.packages("remotes")
remotes::install_github("OHDSI/PatientGenerator")
```

### Workflow Overview

1.  **Generate** an initial synthetic cohort using `patientChat`.
2.  **Save** JSON test sets to the local filesystem.
3.  **Refine** patients using `patientDesigner()`.
    - Utilize built-in concept search (powered by `hecateSearch`) during
      table editing.

### Synthetic Patient Generation with `patientChat`

Choose a provider and use `availableModels()` to find a model ID. For a
hosted service, set the corresponding key in your user environment with
`usethis::edit_r_environ()` and restart R.

| Provider | Configuration | List models |
|----|----|----|
| OpenAI (default) | `OPENAI_API_KEY` | `availableModels()` |
| Claude | `ANTHROPIC_API_KEY` | `availableModels("anthropic")` |
| Ollama | Start Ollama with a downloaded model. Set `OLLAMA_BASE_URL` if the server uses a different address from `http://localhost:11434`. | `availableModels("ollama")` |

Run one of these examples with a model available to you.

``` r
library(PatientGenerator)

# OpenAI
patientGenerator <- patientChat$new()

# Claude
patientGenerator <- patientChat$new(
  provider = "anthropic", model = "claude-sonnet-5-5"
)

# Local Ollama
patientGenerator <- patientChat$new(
  provider = "ollama", model = "medgemma:4b"
)
```

Use `PET = TRUE` to include the Pregnancy Extension Table. For a single
prompt, `patientChatNaive()` accepts the same `provider`, `model` and
`maxTokens` arguments.

OpenAI and Ollama use structured output. Claude receives the schema in
the system prompt. The package validates each response against the
schema locally. If a response is truncated, request fewer patients or
increase `maxTokens` within the model’s limit. The default for Claude is
16,384 output tokens.

Start with a small example on local models. Give explicit patient IDs
for follow-up prompts and check the resulting counts and dates before
using the data. Schema validation cannot verify that a model followed
every instruction.

### Generating Patients via Natural Language Prompts

Provide detailed prompts, including specific concept sets, for optimal
results.

``` r
patientGenerator$prompt(
  "Population (person table):
     - 10 adult patients
     - 5 female
     - 5 male
  
   Observation Period:
     - Start date between date of birth and 2025-12-31
  
   Condition Occurrence:
     - All patients must have Diabetes (condition_concept_id: 201826)
     - Start date between 2015-01-01 and 2020-12-31
  
   Drug Exposure:
     - All patients must have Semaglutide (drug_concept_id: 19079450)
     - Exposure within 30 days post-index date
  
   Measurement:
     - All patients must have Fasting glucose (measurement_concept_id: 3018251)
  
   Procedure Occurrence:
     - 50% of patients must have Amputation of toe (procedure_concept_id: 4159766)
  
   Output Requirements:
     - Populate only the tables specified in this prompt"
)
```

### Integration with `testthat` and `TestGenerator`

Save the generated dataset as a JSON file.

``` r
patientGenerator$save(name = "diabetes-patients")
```

Then, you can instantiate a CDM reference.

``` r
library(TestGenerator)

cdm <- TestGenerator::patientsCDM(
  testName = "diabetes-patients",
  cdmVersion = "5.4"
)

cdm$person |> 
  collect() |> 
  print()
```

    #> cdm$person |> collect() |> head(5)
    #>    person_id gender_concept_id year_of_birth person_source_value
    #>        <int>             <int>         <int>              <char>
    #> 1:         1              8532          1962                P001
    #> 2:         2              8532          1970                P002
    #> 3:         3              8532          1958                P003
    #> 4:         4              8532          1981                P004
    #> 5:         5              8532          1967                P005

### Iterative Refinement

The LLM can be instructed to modify the current test set within the same
`patientChat` instance.

``` r
patientGenerator$prompt("Remove all male patients")
```

    #> cdm$person |> collect() |> head(5)
    #>    person_id gender_concept_id year_of_birth person_source_value
    #>        <int>             <int>         <int>              <char>
    #> 1:         1              8532          1962                P001
    #> 2:         2              8532          1970                P002
    #> 3:         3              8532          1958                P003
    #> 4:         4              8532          1981                P004
    #> 5:         5              8532          1967                P005

### Testing a provider from a local checkout

To test generation, saving and reloading with one provider, run the
following from the package root. Replace the example values with your
chosen provider and model. This sends one request to generate synthetic
patients and may incur API charges.

``` r
withr::with_envvar(
  c(PATIENTGENERATOR_TEST_PROVIDER = "ollama",
    PATIENTGENERATOR_TEST_MODEL = "medgemma:4b"),
  testthat::test_local(filter = "^provider-live$")
)
```

### Visual Review and Editing with `patientDesigner()`

Launch the interactive editor to review and refine datasets:

``` r
PatientGenerator::patientDesigner()
```

The interface supports:

- Loading existing JSON test sets.
- Interactive CRUD operations (Create, Read, Update, Delete) on CDM
  tables.
- Visual timeline inspection and table previews.
- Exporting updated test sets to JSON.

### Concept Search with Hecate

`patientDesigner` integrates a concept search module powered by
`hecateSearch()`. This allows users to search for and insert valid OMOP
concept IDs directly into the CDM tables.

Configure Hecate globally via environment variables:

``` r
Sys.setenv(
  HECATE_BASE_URL = "https://your-hecate-server/api",
  HECATE_API_KEY = "your-api-key"
)
```

Or via package options:

``` r
options(PatientGenerator.hecate = list(
  base_url = "https://your-hecate-server/api",
  timeout_ms = 15000,
  api_key = "your-api-key"
))
```

### Further Documentation

- **Vignette**:
  `vignette("shiny-integration", package = "PatientGenerator")`
- **Reference**: Detailed API documentation and benchmarks are available
  on the GitHub Pages site.
