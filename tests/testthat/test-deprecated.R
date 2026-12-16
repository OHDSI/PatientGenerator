test_that("the six deprecated exports keep the 0.2.5 arguments and defaults", {
  signatures <- list(
    patientDesigner = alist(
      path = NULL, makePublishable = FALSE,
      publishDir = file.path(getwd(), "PatientGeneratorApp"),
      overwritePublishDir = FALSE, launch.browser = FALSE,
      includeChat = FALSE, visibleTables = NULL
    ),
    getTestSets = alist(path = NULL),
    hecateClient = alist(baseUrl = NULL, timeoutMs = NULL, apiKey = NULL),
    hecateSearch = alist(
      query = , vocabularyId = NULL, standardConcept = NULL, domainId = NULL,
      conceptClassId = NULL, limit = 20, client = hecateClient()
    ),
    conceptSearchUI = alist(id = , buttonLabel = "Concept search"),
    conceptSearchServer = alist(id = , onConceptSelected = NULL, placeholderText = "")
  )

  for (name in names(signatures)) {
    fun <- getExportedValue("PatientGenerator", name)
    expect_identical(as.list(formals(fun)), signatures[[name]], info = name)
  }
})

test_that("missing PatientDesigner gives an installation hint on use", {
  skip_if(requireNamespace("PatientDesigner", quietly = TRUE), "PatientDesigner installed")
  expect_warning(
    expect_error(PatientGenerator::patientDesigner(), "Install the PatientDesigner package"),
    "PatientDesigner::patientDesigner", class = "deprecatedWarning"
  )
})

test_that("the launcher forwards the original publish directory and user options", {
  skip_if_not_installed("PatientDesigner")
  testthat::local_mocked_bindings(
    patientDesigner = function(...) list(...),
    .package = "PatientDesigner"
  )

  expect_warning(
    defaults <- PatientGenerator::patientDesigner(),
    "PatientDesigner::patientDesigner", class = "deprecatedWarning"
  )
  expect_identical(defaults$publishDir, file.path(getwd(), "PatientGeneratorApp"))
  expect_warning(
    args <- PatientGenerator::patientDesigner(
      "cases", TRUE, "app", TRUE, TRUE, TRUE, "measurement"
    ),
    class = "deprecatedWarning"
  )
  expect_identical(args, list(
    path = "cases", makePublishable = TRUE, publishDir = "app",
    overwritePublishDir = TRUE, launch.browser = TRUE,
    includeChat = TRUE, visibleTables = "measurement"
  ))
})

test_that("test set and concept search wrappers return PatientDesigner results", {
  skip_if_not_installed("PatientDesigner")
  path <- withr::local_tempdir()
  writeLines("{}", file.path(path, "example.json"))
  expect_warning(
    sets <- PatientGenerator::getTestSets(path),
    "PatientDesigner::getTestSets", class = "deprecatedWarning"
  )
  expect_identical(sets, "example")

  expect_warning(
    ui <- PatientGenerator::conceptSearchUI("lookup", "Find"),
    "PatientDesigner::conceptSearchUI", class = "deprecatedWarning"
  )
  expect_identical(
    as.character(ui),
    as.character(PatientDesigner::conceptSearchUI("lookup", "Find"))
  )

  testthat::local_mocked_bindings(
    conceptSearchServer = function(...) list(...),
    .package = "PatientDesigner"
  )
  expect_warning(
    server <- PatientGenerator::conceptSearchServer("lookup", identity, "Search here"),
    "PatientDesigner::conceptSearchServer", class = "deprecatedWarning"
  )
  expect_identical(server, list(
    id = "lookup", onConceptSelected = identity, placeholderText = "Search here"
  ))
})

test_that("Hecate forwards filters and warns only once with the default client", {
  skip_if_not_installed("PatientDesigner")
  testthat::local_mocked_bindings(
    hecateSearch = function(...) list(...),
    .package = "PatientDesigner"
  )
  withr::local_options(list(PatientDesigner.hecate = list(
    base_url = "https://example.org", timeout_ms = 5000, api_key = ""
  )))
  expect_no_warning(expect_warning(
    defaults <- PatientGenerator::hecateSearch("diabetes"),
    "PatientDesigner::hecateSearch", class = "deprecatedWarning"
  ))
  expect_identical(defaults$client, PatientDesigner::hecateClient())
  expect_identical(defaults$limit, 20)

  expect_warning(
    client <- PatientGenerator::hecateClient("https://example.org/api", 1000, ""),
    "PatientDesigner::hecateClient", class = "deprecatedWarning"
  )
  expect_identical(
    client,
    PatientDesigner::hecateClient("https://example.org/api", 1000, "")
  )
  expect_warning(
    args <- PatientGenerator::hecateSearch(
      "diabetes", "SNOMED", "S", "Condition", "Clinical Finding", 5, client
    ),
    class = "deprecatedWarning"
  )
  expect_identical(args, list(
    query = "diabetes", vocabularyId = "SNOMED", standardConcept = "S",
    domainId = "Condition", conceptClassId = "Clinical Finding", limit = 5, client = client
  ))
})
