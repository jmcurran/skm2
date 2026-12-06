test_that("skm2Palette gives distinct neighbouring colours and recycles", {
  cols = skm2Palette(9)
  expect_length(cols, 9)
  expect_false(any(cols[-1] == cols[-9]))
  expect_equal(cols[9], cols[1])
})

test_that("the app object builds", {
  skip_if_not_installed("shiny")
  expect_s3_class(skm2AppObject(), "shiny.appobj")
})

test_that("the server groups typed RIs", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "text", type = "ri", level = "0.05", sigma = 4,
      scale = "rank", calMethod = "fit", calTemps = "", calRis = "",
      text = "1.5185, 1.5180, 1.51851, 1.51801, 1.5190, 1.51901"
    )
    session$setInputs(useText = 1)
    expect_length(raw(), 6)
    expect_null(current())

    session$setInputs(group = 1)
    expect_s3_class(current(), "skm2")
    expect_equal(current()$alpha, 0.05)

    ## the grouping follows the level and the standard deviation
    session$setInputs(level = "0.01")
    expect_equal(current()$alpha, 0.01)
    session$setInputs(sigma = 2.5)
    expect_equal(current()$sigma, 2.5e-5)
    session$setInputs(sigma = 0)
    expect_null(current())
    session$setInputs(sigma = 4)

    ## new data need Group to be clicked again
    session$setInputs(text = "1.5185, 1.5180, 1.5190", useText = 2)
    expect_null(current())
  })
})

test_that("the sensitivity tab follows the data, level and sigma", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  x = c(1.5185, 1.5180, 1.51851, 1.51801, 1.5190, 1.51901)
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "text", type = "ri", level = "0.05", sigma = 4,
      scale = "rank", calMethod = "fit", calTemps = "", calRis = "",
      sensAll = FALSE, sensScale = "log", text = paste(x, collapse = ", ")
    )
    expect_type(sensitivity(), "character")
    session$setInputs(useText = 1)
    expect_s3_class(sensitivity(), "skm2Sensitivity")
    expect_equal(sensitivity()$alpha, 0.05)

    session$setInputs(sensAll = TRUE)
    expect_setequal(sensitivity()$alpha, c(0.1, 0.05, 0.01))
    expect_equal(sensitivity()$alpha[1], 0.05)

    session$setInputs(group = 1)
    expect_equal(
      current()$groups,
      skm2GroupsAt(sensitivity(), 4e-5, alpha = 0.05)
    )
    expect_match(output$sensSummary, "^3 groups for")
  })
})

test_that("sensitivitySummary describes the interval holding sigma", {
  x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
  sens = skm2Sensitivity(x, alpha = 0.05, table = balpha1997)
  st = sens$steps
  mid = (st$sigmaLower[2] + st$sigmaUpper[2]) / 2
  expect_match(
    sensitivitySummary(sens, mid, 0.05),
    sprintf("^%d groups for \u03c3 between", st$nGroups[2])
  )
  expect_match(sensitivitySummary(sens, 1e-9, 0.05), "below")
  expect_match(sensitivitySummary(sens, 1, 0.05), "^1 group for .* or more")
  one = skm2Sensitivity(1.518, alpha = 0.05, table = balpha1997)
  expect_match(sensitivitySummary(one, 4e-5, 0.05), "every")
})

test_that("the server converts temperatures with a calibration", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "text", type = "temperature", level = "0.05", sigma = 4,
      scale = "rank", calMethod = "fit", calTemps = "", calRis = "",
      text = "80, 81, 90"
    )
    session$setInputs(useText = 1)
    expect_type(ri(), "character")

    session$setInputs(calTemps = "60, 100", calRis = "1.53, 1.52")
    expect_equal(ri(), 1.545 - 2.5e-4 * c(80, 81, 90))

    session$setInputs(calName = "test", saveCal = 1)
    expect_named(readCalibrations(path), "test")
  })
})

test_that("dataTable sorts by refractive index", {
  tab = dataTable(c(90, 80), "temperature", c(1.52, 1.53), NULL)
  expect_equal(tab[["Input row"]], c("1", "2"))
  expect_named(tab, c("Obs", "Input row", "Temp (\u00b0C)", "RI"))
})

test_that("the server imports intercept and slope from a .ini file", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  ini = withr::local_tempfile(fileext = ".ini")
  writeLines(c("Slope=-0.00037016", "Intercept= 1.54380000"), ini)
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "text", type = "temperature", level = "0.05", sigma = 4,
      scale = "rank", calMethod = "manual", calIntercept = NA,
      calSlope = NA, text = "80, 81, 90"
    )
    session$setInputs(useText = 1)
    expect_type(ri(), "character")

    session$setInputs(calIni = list(name = "stagold.ini", datapath = ini))
    ## updateNumericInput() only reaches the browser, so set the inputs as
    ## the browser would
    session$setInputs(calIntercept = 1.5438, calSlope = -0.00037016)
    expect_equal(ri(), 1.5438 - 0.00037016 * c(80, 81, 90))
  })
})

test_that("the server pools any chosen samples from a .td3 file", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  td3Path = system.file("extdata", "verify.td3", package = "skm2")
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "file", type = "ri", level = "0.01", sigma = 4,
      scale = "rank", calMethod = "manual", calIntercept = 1.5438,
      calSlope = -0.00037016, calName = ""
    )
    session$setInputs(file = list(name = "verify.td3", datapath = td3Path))
    expect_equal(
      vapply(fileSamples(), `[[`, character(1), "name"),
      c("C1", "C2", "C3", "R1", "R2", "R3")
    )
    ## the first recovered sample is chosen to start with
    expect_equal(raw(), c(71.11, 71.35, 71.00, 71.35, 71.16, 71.43))
    expect_equal(unique(sampleIds()), "R1")

    ## a control and a recovered sample, pooled
    session$setInputs(sampleChoice = c("2", "5"), type = "temperature")
    expect_length(raw(), 12)
    expect_equal(sampleIds(), rep(c("C2", "R2"), each = 6))
    expect_equal(rowIds(), c(1:6, 1L, 2L, 3L, 5L, 6L, 7L))
    session$setInputs(group = 1)
    expect_equal(current()$nGroups, 2)

    session$setInputs(sampleChoice = character(0))
    expect_null(raw())
    expect_equal(ri(), "Choose at least one sample.")
  })
})

test_that("the server reads several samples from a csv file", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  csvPath = system.file("extdata", "verifyWide.csv", package = "skm2")
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "file", type = "ri", level = "0.05", sigma = 4,
      scale = "rank", calMethod = "manual", calIntercept = 1.5438,
      calSlope = -0.00037016, calName = ""
    )
    session$setInputs(file = list(name = "verifyWide.csv", datapath = csvPath))
    expect_length(fileSamples(), 6)
    expect_equal(fileType(), "temperature")
    ## no types in a csv file, so the first sample is chosen
    expect_equal(unique(sampleIds()), "C1")
    expect_equal(
      sampleLabels(fileSamples())[1:2], c("C1 (6)", "C2 (6)")
    )

    session$setInputs(sampleChoice = c("1", "3"))
    expect_equal(unique(sampleIds()), c("C1", "C3"))
  })
})

test_that("a single-column file needs no sample picker", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  csvPath = withr::local_tempfile(fileext = ".csv")
  writeLines(c("RI", "1.5180", "1.5181", "1.5190"), csvPath)
  shiny::testServer(appServer(path), {
    session$setInputs(type = "temperature", level = "0.05", sigma = 4)
    session$setInputs(file = list(name = "ri.csv", datapath = csvPath))
    expect_equal(raw(), c(1.5180, 1.5181, 1.5190))
    expect_equal(fileType(), "ri")
    expect_null(sampleIds())
  })
})

test_that("the server remembers the calibration used for grouping", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "text", type = "temperature", level = "0.05", sigma = 4,
      scale = "rank", calMethod = "manual", calIntercept = 1.5438,
      calSlope = -0.00037016, calName = "ESR1997", text = "80, 81, 90"
    )
    session$setInputs(useText = 1, type = "temperature")
    session$setInputs(group = 1)
  })
  last = readLastCalibration(lastCalibrationPath(path))
  expect_equal(last$intercept, 1.5438)
  expect_equal(last$slope, -0.00037016)
  expect_equal(last$name, "ESR1997")
})

test_that("dataTable adds a Sample column for .td3 data", {
  tab = dataTable(c(3, 1), "ri", c(3, 1), NULL, rows = c(4L, 7L),
    samples = c("C1", "R1")
  )
  expect_named(tab, c("Obs", "Sample", "Input row", "RI"))
  expect_equal(tab$Sample, c("R1", "C1"))
})

test_that("dataTable labels rows with the given ids", {
  tab = dataTable(c(3, 1, 2), "ri", c(3, 1, 2), NULL, rows = c(4L, 7L, 9L))
  expect_equal(tab[["Input row"]], c("7", "9", "4"))
})

test_that("the app table shows a window around sigma", {
  path = system.file("extdata", "caseRI.csv", package = "skm2")
  sens = skm2Sensitivity(utils::read.csv(path)$ri, alpha = 0.05)
  tab = sensitivityAppTable(sens, 0.05, 4e-5, n = 5)
  expect_equal(nrow(tab), 7)
  expect_match(tab[1, 1], "more with smaller")
  expect_match(tab[7, 1], "more with larger")
  expect_equal(tab[4, 3], "<strong>15</strong>")
  expect_equal(nrow(sensitivityAppTable(sens, 0.05, NA, n = 5)), 6)
})
