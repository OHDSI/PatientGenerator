# PatientGenerator

`PatientGenerator` generates synthetic test datasets for the OMOP Common
Data Model (CDM). Use `patientChat` to refine a dataset over several
prompts or
[`patientChatNaive()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/patientChatNaive.md)
to generate one from a single prompt.

### Installation

``` r

# From CRAN
install.packages("PatientGenerator")

# install.packages("remotes")
remotes::install_github("OHDSI/PatientGenerator")
```

### Migrating to PatientDesigner

The Shiny editor and vocabulary search moved to
[PatientDesigner](https://github.com/mi-erasmusmc/PatientDesigner).
Install it to use the editor or run scripts that call the old functions.

``` r

remotes::install_github("mi-erasmusmc/PatientDesigner")
PatientDesigner::patientDesigner()
```

Starting with PatientGenerator 0.3.0, replace `PatientGenerator::` with
`PatientDesigner::` for
[`patientDesigner()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/PatientGenerator-deprecated.md),
[`getTestSets()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/PatientGenerator-deprecated.md),
[`hecateClient()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/PatientGenerator-deprecated.md),
[`hecateSearch()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/PatientGenerator-deprecated.md),
[`conceptSearchUI()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/PatientGenerator-deprecated.md)
and
[`conceptSearchServer()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/PatientGenerator-deprecated.md).
The original calls issue a deprecation warning and forward to
PatientDesigner. For publishing, set
`publishDir = file.path(getwd(), "PatientGeneratorApp")` to keep the
previous directory when switching to the new launcher.

### Synthetic Patient Generation with `patientChat`

Choose a provider and use
[`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md)
to find a model ID. For a hosted service, set the corresponding key in
your user environment with `usethis::edit_r_environ()` and restart R.

| Provider | Configuration | List models |
|----|----|----|
| OpenAI (default) | `OPENAI_API_KEY` | [`availableModels()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/availableModels.md) |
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
prompt,
[`patientChatNaive()`](https://mi-erasmusmc.github.io/PatientGenerator/reference/patientChatNaive.md)
accepts the same `provider`, `model` and `maxTokens` arguments.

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

``` R
#> cdm$person |> collect() |> head(5)
#>   person_id gender_concept_id year_of_birth person_source_value
#> 1         1              8532          1970                P001
#> 2         2              8532          1982                P002
#> 3         3              8532          1965                P003
#> 4         4              8532          1976                P004
#> 5         5              8532          1990                P005
```

### Iterative Refinement

The LLM can be instructed to modify the current test set within the same
`patientChat` instance.

``` r

patientGenerator$prompt("Remove all male patients")
```

``` R
#> cdm$person |> collect() |> head(5)
#>   person_id gender_concept_id year_of_birth person_source_value
#> 1         1              8532          1970                P001
#> 2         2              8532          1982                P002
#> 3         3              8532          1965                P003
#> 4         4              8532          1976                P004
#> 5         5              8532          1990                P005
```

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
