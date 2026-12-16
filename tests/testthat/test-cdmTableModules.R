test_that("cdm table input labels remove table context repetition", {
  expect_equal(
    input_display_label("observation_period_start_date", "observation_period"),
    "Start date"
  )
  expect_equal(
    input_display_label("condition_start_date", "condition_occurrence"),
    "Start date"
  )
  expect_equal(
    input_display_label("drug_exposure_end_date", "drug_exposure"),
    "End date"
  )
  expect_equal(
    input_display_label("measurement_concept_id", "measurement"),
    "Concept id"
  )
  expect_equal(
    input_display_label("period_type_concept_id", "observation_period"),
    "Type concept id"
  )
  expect_equal(
    input_display_label("person_id", "observation_period"),
    "Person id"
  )
})

test_that("person input labels keep their full source meaning", {
  expect_equal(
    input_display_label("gender_concept_id", "person"),
    "Gender concept id"
  )
})

test_that("cdmTableServer 'add action' appends event for selected person", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)
  cdm$observation_period$add(person_id = 1L)

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "observation_period",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing
    ), {
      session$setInputs(add = 1)
    }
  )

  expect_equal(nrow(cdm$observation_period$data()), 2L)
  expect_equal(tail(cdm$observation_period$data()$person_id, 1), 1L)
})

test_that("cdmTableServer 'add action' uses entered condition occurrence dates", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "condition_occurrence",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing,
      concept_lookup = function(concept_id) "(Condition)"
    ), {
      session$setInputs(condition_start_date = as.Date("2021-06-10"))
      session$setInputs(condition_end_date = as.Date("2021-07-11"))
      session$setInputs(add = 1)
    }
  )

  dat <- cdm$condition_occurrence$data()
  expect_equal(nrow(dat), 1L)
  expect_equal(dat$condition_start_date[[1]], as.Date("2021-06-10"))
  expect_equal(dat$condition_end_date[[1]], as.Date("2021-07-11"))
})

test_that("cdmTableServer 'add action' uses current condition occurrence concept", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)
  cdm$condition_occurrence$add(
    person_id = 1L,
    condition_concept_id = 201826L
  )

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "condition_occurrence",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing,
      concept_lookup = function(concept_id) "(Condition)"
    ), {
      session$setInputs(condition_occurrence_id = 1L)
      session$setInputs(condition_concept_id = "201826")
      session$setInputs(add = 1)
    }
  )

  dat <- cdm$condition_occurrence$data()
  expect_equal(nrow(dat), 2L)
  expect_equal(dat$condition_concept_id[[2]], 201826L)
})

test_that("cdmTableServer 'add action' keeps default concept when current concept is empty", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "condition_occurrence",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing,
      concept_lookup = function(concept_id) "(Condition)"
    ), {
      session$setInputs(condition_concept_id = "")
      session$setInputs(add = 1)
    }
  )

  dat <- cdm$condition_occurrence$data()
  expect_equal(nrow(dat), 1L)
  expect_equal(dat$condition_concept_id[[1]], 44191562L)
})

test_that("cdmTableServer persists manually entered concept ids", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)
  cdm$measurement$add(person_id = 1L)

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "measurement",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing,
      concept_lookup = function(concept_id) "(Fasting glucose)"
    ), {
      session$setInputs(measurement_id = 1L)
      session$setInputs(measurement_concept_id = "3018251")
    }
  )

  expect_equal(cdm$measurement$data()$measurement_concept_id[[1]], 3018251L)
})

test_that("pregnancy numeric fields use editable text inputs", {
  expect_true(isNumericInputColumn("gestational_length_in_day"))
  expect_true(isNumericInputColumn("prev_pregnancy_gravidity"))
  expect_false(isNumericInputColumn("pregnancy_outcome"))

  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1990L)
  cdm$pregnancy$add(person_id = 1L)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "pregnancy",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = shiny::reactiveVal(FALSE),
      concept_lookup = function(concept_id) "(Pregnancy outcome)"
    ), {
      session$setInputs(pregnancy_id = 1L)
      session$setInputs(gestational_length_in_day = "280")
      session$setInputs(prev_pregnancy_gravidity = "2")
    }
  )

  expect_equal(cdm$pregnancy$data()$gestational_length_in_day[[1]], 280L)
  expect_equal(cdm$pregnancy$data()$prev_pregnancy_gravidity[[1]], 2L)
})

test_that("cdmTableServer persists manually entered procedure dates", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)
  cdm$procedure_occurrence$add(person_id = 1L)

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "procedure_occurrence",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing,
      concept_lookup = function(concept_id) "(Procedure)"
    ), {
      session$setInputs(procedure_occurrence_id = 1L)
      session$setInputs(procedure_date = as.Date("2021-04-03"))
      session$setInputs(procedure_end_date = as.Date("2021-04-05"))
    }
  )

  expect_equal(cdm$procedure_occurrence$data()$procedure_date[[1]], as.Date("2021-04-03"))
  expect_equal(cdm$procedure_occurrence$data()$procedure_end_date[[1]], as.Date("2021-04-05"))
})

test_that("cdmTableServer supports death date without a death_id column", {
  cdm <- new_cdm()
  cdm$person$add(gender_concept_id = 8532L, year_of_birth = 1970L)

  syncing <- shiny::reactiveVal(FALSE)

  shiny::testServer(cdm_table_server,
    args = list(
      id = "death",
      cdm = cdm,
      person_id_selected = shiny::reactive("1"),
      syncing = syncing,
      concept_lookup = function(concept_id) "(Cause)"
    ), {
      session$setInputs(death_date = as.Date("2021-08-09"))
      session$setInputs(add = 1)
    }
  )

  expect_equal(nrow(cdm$death$data()), 1L)
  expect_false("death_id" %in% names(cdm$death$data()))
  expect_equal(cdm$death$data()$person_id[[1]], 1L)
  expect_equal(cdm$death$data()$death_date[[1]], as.Date("2021-08-09"))
})

test_that("death table selector refresh targets person_id", {
  cdm <- new_cdm()
  cdm$loadJsonTestSet(testthat::test_path("testCases", "beta_blocker.json"))

  session <- shiny:::MockShinySession$new()
  messages <- list()
  session$sendInputMessage <- function(inputId, message) {
    messages[[length(messages) + 1L]] <<- list(
      inputId = inputId,
      message = message
    )
  }

  update_table_ids_ns(
    cdm = cdm,
    type = "death",
    input_person_id = function() 1L,
    session = session
  )

  input_ids <- vapply(
    messages,
    function(message) message$inputId,
    character(1)
  )
  expect_true("death-person_id" %in% input_ids)
  expect_false("death-death_id" %in% input_ids)
})

test_that("factRelationshipServer adds a composite-key relationship row", {
  cdm <- new_cdm()

  shiny::testServer(fact_relationship_server,
    args = list(id = "fact_relationship", cdm = cdm), {
      session$setInputs(
        domain_concept_id_1 = 19,
        fact_id_1 = 101,
        domain_concept_id_2 = 19,
        fact_id_2 = 102,
        relationship_concept_id = 44818821,
        add = 1
      )
    }
  )

  relationship <- cdm$fact_relationship$data()
  expect_equal(nrow(relationship), 1L)
  expect_equal(relationship$relationship_concept_id[[1]], 44818821L)
})

test_that("factRelationshipServer refreshes the same row number across test sets", {
  cdm <- new_cdm()
  version <- shiny::reactiveVal(0L)
  mock <- shiny::MockShinySession$new()
  fields <- new.env()
  mock$sendInputMessage <- function(inputId, message) {
    fields[[inputId]] <- message$value
  }

  shiny::testServer(fact_relationship_server,
    args = list(id = "fact_relationship", cdm = cdm, data_version = version),
    session = mock, {
      session$setInputs(
        domain_concept_id_1 = 19, fact_id_1 = 101,
        domain_concept_id_2 = 19, fact_id_2 = 102,
        relationship_concept_id = 44818821, add = 1
      )
      session$setInputs(row_index = fields$row_index)
      expect_equal(as.integer(fields$fact_id_2), 102L)

      cdm$fact_relationship$updateRow(1L, fact_id_2 = 103L)
      version(1L)
      session$flushReact()
      expect_false(identical(input$row_index, fields$row_index))

      # An Update from the previous test set must leave the new row intact.
      session$setInputs(update = 1)
      expect_identical(cdm$fact_relationship$data()$fact_id_2, 103L)
      session$setInputs(row_index = fields$row_index)
      expect_equal(as.integer(fields$fact_id_2), 103L)

      cdm$reset()
      version(2L)
      session$flushReact()
      for (column_name in names(cdm$fact_relationship$data())) {
        expect_identical(fields[[column_name]], "")
      }
    }
  )
})

test_that("factRelationshipServer ignores repeated clicks on a deleted row", {
  cdm <- new_cdm()
  shiny::testServer(fact_relationship_server,
    args = list(id = "fact_relationship", cdm = cdm), {
      session$setInputs(
        domain_concept_id_1 = 19, fact_id_1 = 101,
        domain_concept_id_2 = 19, fact_id_2 = 102,
        relationship_concept_id = 44818821, add = 1
      )
      session$setInputs(fact_id_2 = 103, add = 2)
      session$setInputs(row_index = row_keys()[1])
      session$setInputs(delete = 1)
      session$setInputs(delete = 2)
      expect_identical(cdm$fact_relationship$data()$fact_id_2, 103L)

      session$setInputs(row_index = row_keys()[1])
      session$setInputs(delete = 3)
      session$setInputs(delete = 4)
      session$setInputs(update = 1)
      expect_equal(nrow(cdm$fact_relationship$data()), 0L)
      expect_false(session$isEnded())
    }
  )
})

test_that("factRelationshipServer validates IDs before adding or updating", {
  cdm <- new_cdm()
  shiny::testServer(fact_relationship_server,
    args = list(id = "fact_relationship", cdm = cdm), {
      session$setInputs(
        domain_concept_id_1 = 19, fact_id_1 = 101,
        domain_concept_id_2 = 19, fact_id_2 = 102.9,
        relationship_concept_id = 44818821, add = 1
      )
      session$setInputs(fact_id_2 = 3e9, add = 2)
      expect_equal(nrow(cdm$fact_relationship$data()), 0L)

      session$setInputs(fact_id_2 = 102, add = 3)
      session$setInputs(row_index = row_keys()[1])
      session$setInputs(fact_id_2 = 103.5, update = 1)
      session$setInputs(fact_id_2 = 3e9, update = 2)
      expect_identical(cdm$fact_relationship$data()$fact_id_2, 102L)

      session$setInputs(fact_id_2 = 103, update = 3)
      expect_identical(cdm$fact_relationship$data()$fact_id_2, 103L)
    }
  )
})
