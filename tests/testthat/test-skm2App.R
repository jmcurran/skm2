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
      source = "text", type = "ri", level = "0.05", sigma = 4e-5,
      scale = "rank", calMethod = "fit", calTemps = "", calRis = "",
      text = "1.5185, 1.5180, 1.51851, 1.51801, 1.5190, 1.51901"
    )
    session$setInputs(useText = 1)
    expect_length(raw(), 6)
    expect_null(current())

    session$setInputs(group = 1)
    expect_s3_class(current(), "skm2")
    expect_equal(current()$alpha, 0.05)

    session$setInputs(level = "0.01")
    expect_null(current())
  })
})

test_that("the server converts temperatures with a calibration", {
  skip_if_not_installed("shiny")
  path = file.path(withr::local_tempdir(), "cal.rds")
  shiny::testServer(appServer(path), {
    session$setInputs(
      source = "text", type = "temperature", level = "0.05", sigma = 4e-5,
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
