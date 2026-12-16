test_that("patientDesigner exposes configurable path argument", {
  expect_true("path" %in% names(formals(patientDesigner)))
})

test_that("patientDesigner accepts optional default visible tables", {
  expect_null(formals(patientDesigner)$visibleTables)
  expect_no_error(
    patientDesigner(visibleTables = c("observation_period", "condition_occurrence"))
  )
  expect_error(
    patientDesigner(visibleTables = "not_a_table"),
    "unsupported table"
  )
})

test_that("patientDesigner provides a picker for all available Designer tables", {
  table_choices <- getFromNamespace(
    "designerTableChoices",
    "PatientGenerator"
  )()

  expect_setequal(
    unname(table_choices),
    supportedCdmTables()
  )
  expect_false("person" %in% unname(table_choices))
  expect_true("fact_relationship" %in% unname(table_choices))
})

test_that("patientDesigner loads and highlights the first test set", {
  test_set_dir <- tempfile("pg_cases_")
  dir.create(test_set_dir)
  path <- testthat::test_path("testCases", "1_person_1_observation_period.json")
  file.copy(path, file.path(test_set_dir, "first.json"))

  second <- jsonlite::fromJSON(path)
  second$person$year_of_birth <- 1985L
  second$observation_period$observation_period_start_date <- "2012-01-01"
  jsonlite::write_json(second, file.path(test_set_dir, "second.json"), na = "null")

  mock <- shiny::MockShinySession$new()
  fields <- new.env()
  mock$sendInputMessage <- function(inputId, message) {
    fields[[inputId]] <- message$value
  }

  app <- patientDesigner(path = test_set_dir)
  shiny::testServer(app$serverFuncSource(), session = mock, {
    session$flushReact()
    expect_identical(active_test_set(), "first.json")
    expect_match(
      output$sidebar_file_list$html,
      'class="[^"]*\\bactive\\b[^"]*"[^>]*id="link_first[.]json"'
    )
    expect_equal(cdm$person$data()$person_id, 1L)
    expect_equal(cdm$person$data()$year_of_birth, 1958L)
    expect_equal(
      cdm$observation_period$data()$observation_period_start_date,
      as.Date("2010-02-28")
    )

    # Both files use person 1 and observation period 1.
    session$setInputs(
      "person-person_id" = "1",
      "observation_period-observation_period_id" = "1"
    )
    expect_equal(fields$year_of_birth, "1958")
    expect_equal(fields$observation_period_start_date, "2010-02-28")

    session$setInputs(link_second.json = 1)
    expect_identical(active_test_set(), "second.json")
    expect_equal(fields$year_of_birth, "1985")
    expect_equal(fields$observation_period_start_date, "2012-01-01")
  })
})

test_that("patientDesigner recovers from a bad first file and preserves edits", {
  test_set_dir <- tempfile("pg_cases_")
  dir.create(test_set_dir)
  path <- testthat::test_path("testCases", "1_person_1_observation_period.json")
  file.copy(path, file.path(test_set_dir, "valid.json"))
  writeLines("{", file.path(test_set_dir, "malformed.json"))

  # Fail on the second table after reading a different person.
  partial <- jsonlite::fromJSON(path)
  partial$person$year_of_birth <- 1985L
  partial$observation_period$observation_period_start_date <- "invalid"
  jsonlite::write_json(partial, file.path(test_set_dir, "partial.json"), na = "null")

  mock <- shiny::MockShinySession$new()
  notification <- NULL
  mock$sendNotification <- function(type, message) {
    notification <<- message
  }

  app <- patientDesigner(path = test_set_dir)
  shiny::testServer(app$serverFuncSource(), session = mock, {
    session$flushReact()
    expect_false(session$isClosed())
    expect_null(active_test_set())
    expect_equal(notification$type, "error")
    expect_match(notification$html, "malformed.json", fixed = TRUE)

    session$setInputs(link_valid.json = 1)
    expect_identical(active_test_set(), "valid.json")
    cdm$person$update(person_id = 1L, year_of_birth = 1960L)
    version <- data_version()
    for (filename in c("malformed.json", "partial.json")) {
      expect_false(load_test_set(filename))
      expect_match(notification$html, filename, fixed = TRUE)
      expect_identical(active_test_set(), "valid.json")
      expect_identical(data_version(), version)
      expect_equal(cdm$person$data()$year_of_birth, 1960L)
      expect_equal(
        cdm$observation_period$data()$observation_period_start_date,
        as.Date("2010-02-28")
      )
    }
  })
})

test_that("patientDesigner can prepare a publishable app directory", {
  prepare_publishable <- getFromNamespace(
    "preparePublishablePatientDesigner",
    "PatientGenerator"
  )

  test_set_dir <- tempfile("pg_cases_")
  publish_dir <- tempfile("pg_publish_")
  dir.create(test_set_dir, recursive = TRUE)
  writeLines("{}", file.path(test_set_dir, "example.json"))

  result <- prepare_publishable(
    path = test_set_dir,
    publishDir = publish_dir,
    overwritePublishDir = FALSE
  )

  expect_equal(result, normalizePath(publish_dir, mustWork = FALSE))
  expect_true(file.exists(file.path(publish_dir, "app.R")))
  expect_true(file.exists(file.path(
    publish_dir,
    basename(test_set_dir),
    "example.json"
  )))

  app_code <- readLines(file.path(publish_dir, "app.R"), warn = FALSE)
  expect_true(any(grepl("PatientGenerator::patientDesigner", app_code)))
  expect_true(any(grepl(basename(test_set_dir), app_code, fixed = TRUE)))
})
