test_that("a configured provider generates a reloadable pregnancy test set", {
  skip_on_cran()
  provider <- Sys.getenv("PATIENTGENERATOR_TEST_PROVIDER")
  model <- Sys.getenv("PATIENTGENERATOR_TEST_MODEL")
  skip_if(!nzchar(provider) || !nzchar(model), "No live provider and model selected")

  tmp <- withr::local_tempdir()
  generator <- patientChat$new(
    model = model, provider = provider, PET = TRUE, maxTokens = 2200L
  )
  generator$prompt(paste(
    "Generate exactly one synthetic OMOP CDM 5.4 female person, person_id 1,",
    "gender_concept_id 8532, born 1987-02-13, with exactly one observation period",
    "2010-01-01 to 2020-12-31, observation_period_id 1, period_type_concept_id 32817.",
    "Include one pregnancy record from 2015-01-01 to 2015-10-01.",
    "Use empty arrays for all other tables. Return only the JSON object. No Markdown."
  ))
  generator$save("example", path = tmp)
  cdm <- new_cdm()
  cdm$loadJsonTestSet(file.path(tmp, "example.json"))
  expect_equal(cdm$person$data()$person_id, 1)
  expect_equal(cdm$observation_period$data()$person_id, 1)
  expect_equal(cdm$pregnancy$data()$person_id, 1)
})
