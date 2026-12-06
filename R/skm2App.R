#' Interactive SKM2 grouping app
#'
#' Starts a Shiny app for grouping glass measurements with [skm2()]. In the
#' app you can:
#'
#' * load measurements from a `.csv`, `.txt` or `.xlsx` file, or type them
#'   in, separated by commas. A file can hold several samples, either with
#'   a column named `label` and one named `temp` (or `ri`; one row per
#'   measurement), or with one column per sample, optionally headed by the
#'   sample names (otherwise they are called Sample 1, Sample 2, ...);
#' * load a `.td3` file saved by the original Windows program;
#' * when a file has several samples, choose one or more of them, control
#'   or recovered, to group together (the first recovered sample, or the
#'   first sample, is chosen to start with). Examples of every format are
#'   in `system.file("extdata", package = "skm2")`;
#' * say whether they are refractive indices or match temperatures (the app
#'   guesses from the values: between 1.3 and 2 is a refractive index, and
#'   it warns if the values look like a mixture);
#' * for temperatures, set up a calibration line
#'   \eqn{RI = a + bT} converting temperature to refractive index: enter
#'   the intercept and slope, import them from a `.ini` file with lines
#'   `Slope=` and `Intercept=` (as written by the old Windows program), or
#'   fit the line to reference glasses; then save it by name for later
#'   sessions (see [skm2CalibrationPath()]). The last calibration used to
#'   group temperatures, saved or loaded is filled in when the app starts;
#' * choose the confidence level for each split (0.90, 0.95 or 0.99, that
#'   is \eqn{\alpha} = 0.1, 0.05 or 0.01) and the measurement standard
#'   deviation, in units of \eqn{10^{-5}};
#' * view the data in increasing order and, after clicking **Group**, the
#'   splitting tree, with each fragment shown as a node labelled by its
#'   sorted position and coloured by group. Once the data have been
#'   grouped, changing the level or the standard deviation regroups them
#'   straight away;
#' * on the **Sensitivity** tab, see how the number of groups depends on
#'   the standard deviation (see [skm2Sensitivity()]), at the chosen level
#'   or at all three, on a log or linear scale, with the intervals around
#'   the current standard deviation over which it is constant. Click the
#'   plot to set the standard deviation.
#'
#' The app needs the \pkg{shiny} package, and \pkg{readxl} to read `.xlsx`
#' files.
#'
#' @param ... Passed to [shiny::runApp()], for example `port` or
#'   `launch.browser`.
#'
#' @return Called for its side effect of running the app.
#'
#' @seealso [skm2()], [plot.skm2()]
#' @export
#' @examples
#' if (interactive()) {
#'   skm2App()
#' }
skm2App = function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop(
      "The skm2 app needs the shiny package: install.packages(\"shiny\")",
      call. = FALSE
    )
  }
  shiny::runApp(skm2AppObject(), ...)
}

#' Build the SKM2 Shiny app object
#'
#' @return A `shiny.appobj`.
#'
#' @noRd
skm2AppObject = function() {
  shiny::shinyApp(ui = appUi(), server = appServer())
}

#' User interface for the SKM2 app
#'
#' @return A Shiny UI definition.
#'
#' @noRd
appUi = function() {
  shiny::fluidPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML(paste(
      ".data-table { max-height: 70vh; overflow-y: auto; }",
      ".data-table table { width: 100%; }",
      ".status { color: #8a4b08; margin-bottom: 10px; }",
      "#group { width: 100%; font-size: 1.2em; }",
      sep = "\n"
    )))),
    shiny::titlePanel("SKM2 grouping of glass refractive indices"),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        width = 3,
        dataPanel(),
        calibrationPanel(),
        shiny::h4("Grouping"),
        shiny::radioButtons(
          "level", "Critical level for splitting",
          choices = c("0.90" = "0.1", "0.95" = "0.05", "0.99" = "0.01"),
          selected = "0.05", inline = TRUE
        ),
        shiny::numericInput(
          "sigma",
          "Measurement standard deviation (RI, \u00d7 10\u207b\u2075)",
          value = 4, min = 0, step = 0.1
        ),
        shiny::radioButtons(
          "scale", "Horizontal scale of the tree",
          choices = c("Sorted order" = "rank", "Refractive index" = "ri"),
          selected = "rank", inline = TRUE
        ),
        shiny::actionButton("group", "Group", class = "btn-primary")
      ),
      shiny::mainPanel(
        width = 9,
        shiny::fluidRow(
          shiny::column(
            4,
            shiny::h4("Data (ascending order)"),
            shiny::div(class = "status", shiny::textOutput("status")),
            shiny::div(class = "data-table", shiny::tableOutput("data"))
          ),
          shiny::column(
            8,
            shiny::tabsetPanel(
              id = "tabs",
              shiny::tabPanel(
                "Grouping",
                shiny::uiOutput("treeUi")
              ),
              shiny::tabPanel("Sensitivity", sensitivityPanel())
            )
          )
        )
      )
    )
  )
}

#' Sensitivity tab
#'
#' @return A Shiny tag list.
#'
#' @noRd
sensitivityPanel = function() {
  shiny::tagList(
    shiny::p(
      "How the number of groups depends on the measurement standard",
      "deviation, for the samples chosen. Click the plot to set the",
      "standard deviation; the grouping follows it."
    ),
    shiny::checkboxInput("sensAll", "Show all three levels", FALSE),
    shiny::radioButtons(
      "sensScale", "Scale for the standard deviation",
      choices = c("Log" = "log", "Linear" = "linear"),
      selected = "log", inline = TRUE
    ),
    shiny::plotOutput("sensPlot", height = 400, click = "sensClick"),
    shiny::strong(shiny::textOutput("sensSummary")),
    shiny::br(),
    shiny::div(class = "data-table", shiny::tableOutput("sensTable"))
  )
}

#' Data input controls
#'
#' @return A Shiny tag list.
#'
#' @noRd
dataPanel = function() {
  shiny::tagList(
    shiny::h4("Data"),
    shiny::radioButtons(
      "source", NULL,
      choices = c("Load a file" = "file", "Type values" = "text"),
      inline = TRUE
    ),
    shiny::conditionalPanel(
      "input.source == 'file'",
      shiny::fileInput(
        "file", "A .csv, .txt, .xlsx or .td3 file",
        accept = c(".csv", ".txt", ".xlsx", ".td3")
      ),
      shiny::uiOutput("sampleUi")
    ),
    shiny::conditionalPanel(
      "input.source == 'text'",
      shiny::textAreaInput(
        "text", "Values separated by commas",
        rows = 4, placeholder = "1.51820, 1.51823, 1.51831, ..."
      ),
      shiny::actionButton("useText", "Use these values")
    ),
    shiny::radioButtons(
      "type", "The values are",
      choices = c(
        "Refractive indices" = "ri",
        "Temperatures (\u00b0C)" = "temperature"
      ),
      inline = TRUE
    )
  )
}

#' Temperature calibration controls
#'
#' Only shown when the data are temperatures.
#'
#' @return A Shiny tag.
#'
#' @noRd
calibrationPanel = function() {
  shiny::conditionalPanel(
    "input.type == 'temperature'",
    shiny::wellPanel(
      shiny::h4("Calibration"),
      shiny::selectInput("savedCal", "Saved calibrations", choices = NULL),
      shiny::actionButton("loadCal", "Load"),
      shiny::actionButton("deleteCal", "Delete"),
      shiny::hr(),
      shiny::radioButtons(
        "calMethod", NULL,
        choices = c(
          "Enter intercept and slope" = "manual",
          "Fit to reference glasses" = "fit"
        )
      ),
      shiny::conditionalPanel(
        "input.calMethod == 'fit'",
        shiny::textInput(
          "calTemps", "Reference temperatures (\u00b0C)",
          placeholder = "70.1, 85.3, 98.9"
        ),
        shiny::textInput(
          "calRis", "Reference refractive indices",
          placeholder = "1.52361, 1.51800, 1.51287"
        )
      ),
      shiny::conditionalPanel(
        "input.calMethod == 'manual'",
        shiny::numericInput(
          "calIntercept", "Intercept", value = NA, step = 1e-5
        ),
        shiny::numericInput(
          "calSlope", "Slope (per \u00b0C)", value = NA, step = 1e-6
        ),
        shiny::fileInput(
          "calIni", "Or import from a .ini file", accept = ".ini"
        )
      ),
      shiny::strong(shiny::textOutput("calSummary")),
      shiny::br(),
      shiny::textInput("calName", "Save as"),
      shiny::actionButton("saveCal", "Save calibration")
    )
  )
}

#' Server logic for the SKM2 app
#'
#' @param calPath File of saved calibrations; changed in tests.
#'
#' @return A Shiny server function.
#'
#' @importFrom graphics par
#' @importFrom stats setNames
#' @importFrom tools file_path_sans_ext
#' @noRd
appServer = function(calPath = skm2CalibrationPath()) {
  function(input, output, session) {
    raw = shiny::reactiveVal(NULL)
    rowIds = shiny::reactiveVal(NULL)
    sampleIds = shiny::reactiveVal(NULL)
    fileSamples = shiny::reactiveVal(NULL)
    fileType = shiny::reactiveVal(NULL)
    savedCals = shiny::reactiveVal(readCalibrations(calPath))

    ## `read` returns the measurements; `rows` labels them in the table
    ## (default 1, 2, ...), `samples` gives the sample each came from and
    ## `type` overrides the guessed type.
    setData = function(read, rows = NULL, samples = NULL, type = NULL) {
      x = tryCatch(read(), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
        NULL
      })
      if (is.null(x)) {
        return(invisible(NULL))
      }
      if (is.null(rows)) {
        rows = seq_along(x)
      }
      if (is.null(type)) {
        type = guessType(x)
      }
      raw(x)
      rowIds(rows)
      sampleIds(samples)
      shiny::updateRadioButtons(session, "type", selected = type)
    }

    ## Guess the measurement type, warning if the values are mixed
    guessType = function(x) {
      type = guessMeasurementType(x)
      if (type != "mixed") {
        return(type)
      }
      shiny::showNotification(
        paste(
          "Some values look like refractive indices (between 1.3 and 2)",
          "and some like temperatures. Check the data, and the type below."
        ),
        type = "warning", duration = NULL
      )
      "temperature"
    }

    shiny::observeEvent(input$file, {
      ext = tolower(file_ext(input$file$name))
      samples = tryCatch(
        readSamples(input$file$datapath, ext),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (is.null(samples)) {
        return()
      }
      samples = Filter(function(smp) {
        length(smp$value) > 0L
      }, samples)
      if (length(samples) == 0L) {
        shiny::showNotification("The file has no measurements.", type = "error")
        return()
      }

      ## .td3 files always hold temperatures; otherwise guess from all the
      ## values in the file, so the type doesn't change with the selection
      type = "temperature"
      if (ext != "td3") {
        type = guessType(unlist(lapply(samples, `[[`, "value")))
      }
      fileSamples(samples)
      fileType(type)
      useSamples(defaultSample(samples))
    })

    ## Pool the chosen samples (indices into fileSamples())
    useSamples = function(chosen) {
      chosen = chosen[chosen >= 1L & chosen <= length(fileSamples())]
      if (length(chosen) == 0L) {
        raw(NULL)
        rowIds(NULL)
        sampleIds(NULL)
        return(invisible(NULL))
      }
      smps = fileSamples()[chosen]
      names = NULL
      if (length(fileSamples()) > 1L) {
        names = unlist(lapply(smps, function(smp) {
          rep(smp$name, length(smp$value))
        }))
      }
      setData(function() {
        unlist(lapply(smps, `[[`, "value"))
      },
      rows = unlist(lapply(smps, `[[`, "row")),
      samples = names, type = fileType()
      )
    }

    ## The sample picker is only needed when a file has several samples
    output$sampleUi = shiny::renderUI({
      samples = fileSamples()
      if (length(samples) < 2L) {
        return(NULL)
      }
      shiny::selectInput("sampleChoice", "Samples to group",
        choices = setNames(
          as.character(seq_along(samples)), sampleLabels(samples)
        ),
        selected = as.character(defaultSample(samples)),
        multiple = TRUE
      )
    })

    shiny::observeEvent(input$sampleChoice,
      {
        if (length(fileSamples()) > 1L) {
          useSamples(as.integer(input$sampleChoice))
        }
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    shiny::observeEvent(input$useText, {
      fileSamples(NULL)
      setData(function() {
        parseMeasurements(input$text)
      })
    })

    ## Calibration -----------------------------------------------------------
    lastPath = lastCalibrationPath(calPath)
    last = readLastCalibration(lastPath)

    shiny::observe({
      choices = names(savedCals())
      selected = shiny::isolate(input$savedCal)
      if (is.null(selected) && !is.null(last) && last$name %in% choices) {
        selected = last$name
      }
      shiny::updateSelectInput(session, "savedCal",
        choices = choices, selected = selected
      )
    })

    ## Fill in the calibration inputs from a calibration
    showCalibration = function(cal, name) {
      if (is.null(cal$temperature)) {
        shiny::updateRadioButtons(session, "calMethod", selected = "manual")
      } else {
        shiny::updateRadioButtons(session, "calMethod", selected = "fit")
        shiny::updateTextInput(session, "calTemps",
          value = paste(cal$temperature, collapse = ", ")
        )
        shiny::updateTextInput(session, "calRis",
          value = paste(cal$ri, collapse = ", ")
        )
      }
      shiny::updateNumericInput(session, "calIntercept", value = cal$intercept)
      shiny::updateNumericInput(session, "calSlope", value = cal$slope)
      shiny::updateTextInput(session, "calName", value = name)
    }

    ## Start with the calibration used last time
    if (!is.null(last)) {
      showCalibration(last, last$name)
    }

    ## Remember a calibration for next time; failure to write is not fatal
    rememberCalibration = function(cal, name) {
      tryCatch(
        saveLastCalibration(cal, name, lastPath),
        error = function(e) {
          NULL
        }
      )
    }

    calibration = shiny::reactive({
      if (identical(input$calMethod, "manual")) {
        if (is.na(input$calIntercept) || is.na(input$calSlope)) {
          return("Enter the intercept and slope.")
        }
        return(list(
          intercept = input$calIntercept, slope = input$calSlope,
          rSquared = NA_real_
        ))
      }
      if (!nzchar(trimws(input$calTemps)) || !nzchar(trimws(input$calRis))) {
        return("Enter the reference temperatures and refractive indices.")
      }
      tryCatch(
        fitCalibration(
          parseMeasurements(input$calTemps), parseMeasurements(input$calRis)
        ),
        error = conditionMessage
      )
    })

    output$calSummary = shiny::renderText({
      cal = calibration()
      if (is.character(cal)) {
        return(cal)
      }
      formatCalibration(cal)
    })

    shiny::observeEvent(input$saveCal, {
      cal = calibration()
      if (is.character(cal)) {
        shiny::showNotification(cal, type = "error")
        return()
      }
      result = tryCatch(
        saveCalibration(input$calName, cal, calPath),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (!is.null(result)) {
        savedCals(result)
        rememberCalibration(cal, trimws(input$calName))
        shiny::updateSelectInput(session, "savedCal",
          choices = names(result), selected = trimws(input$calName)
        )
        shiny::showNotification(
          paste0("Saved calibration \"", trimws(input$calName), "\".")
        )
      }
    })

    shiny::observeEvent(input$calIni, {
      cal = tryCatch(readCalibrationIni(input$calIni$datapath),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (is.null(cal)) {
        return()
      }
      shiny::updateNumericInput(session, "calIntercept", value = cal$intercept)
      shiny::updateNumericInput(session, "calSlope", value = cal$slope)
      shiny::updateTextInput(session, "calName",
        value = file_path_sans_ext(input$calIni$name)
      )
    })

    shiny::observeEvent(input$loadCal, {
      cal = savedCals()[[input$savedCal]]
      if (is.null(cal)) {
        return()
      }
      showCalibration(cal, input$savedCal)
      rememberCalibration(cal, input$savedCal)
    })

    shiny::observeEvent(input$deleteCal, {
      if (is.null(input$savedCal) || !nzchar(input$savedCal)) {
        return()
      }
      savedCals(deleteCalibration(input$savedCal, calPath))
    })

    ## Data and grouping -----------------------------------------------------
    ## Refractive indices to group, or a message saying why there are none.
    ri = shiny::reactive({
      x = raw()
      if (is.null(x)) {
        if (length(fileSamples()) > 1L) {
          return("Choose at least one sample.")
        }
        return("Load a file or type some values.")
      }
      if (identical(input$type, "ri")) {
        return(x)
      }
      cal = calibration()
      if (is.character(cal)) {
        return(paste("Set up a calibration to convert temperatures.", cal))
      }
      applyCalibration(x, cal)
    })

    ## The sigma input is in units of 1e-5; NA if it is not positive
    settings = shiny::reactive({
      sigma = input$sigma * 1e-5
      if (length(sigma) != 1L || is.na(sigma) || sigma <= 0) {
        sigma = NA_real_
      }
      list(alpha = as.numeric(input$level), sigma = sigma)
    })

    ## Show messages, such as "Simulating critical value", as notifications
    notifying = function(expr) {
      withCallingHandlers(expr, message = function(m) {
        shiny::showNotification(conditionMessage(m))
        invokeRestart("muffleMessage")
      })
    }

    ## The data as they were when Group was last clicked
    grouped = shiny::reactiveVal(NULL)

    shiny::observeEvent(input$group, {
      x = ri()
      if (is.character(x)) {
        shiny::showNotification(x, type = "error")
        return()
      }
      if (is.na(settings()$sigma)) {
        shiny::showNotification(
          "The standard deviation must be positive.", type = "error"
        )
        return()
      }
      if (identical(input$type, "temperature")) {
        rememberCalibration(calibration(), trimws(input$calName))
      }
      grouped(x)
    })

    ## The grouping is shown while the data are those grouped; it follows
    ## the level and standard deviation.
    current = shiny::reactive({
      x = ri()
      s = settings()
      if (is.null(grouped()) || is.character(x) ||
        !identical(grouped(), x) || is.na(s$sigma)) {
        return(NULL)
      }
      shiny::withProgress(message = "Grouping", {
        notifying(skm2(x,
          sigma = s$sigma, alpha = s$alpha, table = skm2Table(ask = FALSE)
        ))
      })
    })

    ## Sensitivity to sigma ---------------------------------------------------
    sensitivity = shiny::reactive({
      x = ri()
      if (is.character(x)) {
        return(x)
      }
      if (length(x) == 0L) {
        return("There are no measurements.")
      }
      alpha = settings()$alpha
      if (isTRUE(input$sensAll)) {
        alpha = unique(c(alpha, 0.1, 0.05, 0.01))
      }
      shiny::withProgress(message = "Finding the sensitivity", {
        notifying(skm2Sensitivity(x,
          alpha = alpha, table = skm2Table(ask = FALSE)
        ))
      })
    })

    output$sensPlot = shiny::renderPlot({
      sens = sensitivity()
      shiny::validate(shiny::need(!is.character(sens), sens))
      sigma = settings()$sigma
      if (is.na(sigma)) {
        sigma = NULL
      }
      par(mar = c(4.1, 4.1, 1, 1))
      plot(sens, sigma = sigma, logX = !identical(input$sensScale, "linear"))
    })

    shiny::observeEvent(input$sensClick, {
      s = input$sensClick$x
      if (is.numeric(s) && s > 0) {
        shiny::updateNumericInput(session, "sigma", value = signif(s, 3))
      }
    })

    output$sensSummary = shiny::renderText({
      sens = sensitivity()
      sigma = settings()$sigma
      if (is.character(sens) || is.na(sigma)) {
        return("")
      }
      sensitivitySummary(sens, sigma, settings()$alpha)
    })

    output$sensTable = shiny::renderTable(
      {
        sens = sensitivity()
        shiny::req(!is.character(sens))
        sensitivityAppTable(sens, settings()$alpha, settings()$sigma)
      },
      align = "r", sanitize.text.function = identity
    )

    output$status = shiny::renderText({
      x = ri()
      if (is.character(x)) {
        return(x)
      }
      ""
    })

    output$data = shiny::renderTable(
      {
        x = raw()
        shiny::req(x)
        dataTable(x, input$type, ri(), current(), rowIds(), sampleIds())
      },
      align = "r", sanitize.text.function = identity
    )

    output$treeUi = shiny::renderUI({
      res = current()
      if (is.null(res)) {
        msg = "Click Group to group the measurements."
        if (is.na(settings()$sigma)) {
          msg = "The standard deviation must be positive."
        } else if (!is.null(grouped())) {
          msg = "The data have changed. Click Group to regroup."
        }
        return(shiny::p(msg))
      }
      depth = max(0L, res$tests$depth)
      shiny::tagList(
        shiny::plotOutput("tree", height = 200 + 90 * (depth + 2)),
        shiny::verbatimTextOutput("treeText")
      )
    })

    output$tree = shiny::renderPlot({
      res = current()
      shiny::req(res)
      ## No title or y axis, so trim those margins
      par(mar = c(4.1, 1, 1, 1))
      plot(res,
        scale = input$scale, pointLabels = TRUE,
        col = skm2Palette(res$nGroups), main = "", cex = 0.9
      )
    })

    output$treeText = shiny::renderPrint({
      res = current()
      shiny::req(res)
      print(res)
    })
  }
}

#' Table of measurements in increasing order
#'
#' @param x Measurements in input order.
#' @param type `"ri"` or `"temperature"`.
#' @param ri Refractive indices, or a message string if they are not
#'   available (temperatures without a calibration).
#' @param res The current `skm2` result, or `NULL`.
#' @param rows Labels for the measurements in input order, such as the
#'   spreadsheet rows of a `.td3` sample; `NULL` for 1, 2, ...
#' @param samples Names of the samples the measurements came from, shown
#'   in a `Sample` column; `NULL` for none.
#'
#' @return A data frame of formatted columns, one row per measurement. The
#'   `Group` column holds HTML, with a dot in the group's colour.
#'
#' @noRd
dataTable = function(x, type, ri, res, rows = NULL, samples = NULL) {
  if (is.null(rows)) {
    rows = seq_along(x)
  }
  ## Sort by RI when it is available; a negative calibration slope reverses
  ## the order of the temperatures.
  ord = order(x)
  if (!is.character(ri)) {
    ord = order(ri)
  }
  tab = data.frame(
    Obs = as.character(seq_along(x)), "Input row" = as.character(rows[ord]),
    check.names = FALSE
  )
  if (!is.null(samples)) {
    tab = cbind(tab[1], Sample = samples[ord], tab[-1])
  }
  if (identical(type, "temperature")) {
    tab[["Temp (\u00b0C)"]] = formatC(x[ord], format = "f", digits = 2)
  }
  if (!is.character(ri)) {
    tab$RI = formatC(ri[ord], format = "f", digits = 5)
  }
  if (!is.null(res)) {
    g = res$groups[ord]
    tab$Group = sprintf(
      '<span style="color:%s">&#9679;</span> %d',
      skm2Palette(res$nGroups)[g], g
    )
  }
  tab
}

#' One-line summary of the sensitivity at a given sigma
#'
#' @param sens An `skm2Sensitivity` object.
#' @param sigma The standard deviation in use.
#' @param alpha The level in use; one of `sens$alpha`.
#'
#' @return A sentence such as "15 groups for sigma between 3.2 and 4.1
#'   x 10^-5" (with Unicode symbols).
#'
#' @noRd
sensitivitySummary = function(sens, sigma, alpha) {
  alpha = chooseAlpha(sens, alpha)
  st = sens$steps[sens$steps$alpha == alpha, ]
  i = findInterval(sigma, st$sigmaLower)
  n = st$nGroups[i]
  unit = " \u00d7 10\u207b\u2075"
  lower = formatSigma(st$sigmaLower[i], 2)
  upper = formatSigma(st$sigmaUpper[i], 2)
  range = if (nrow(st) == 1L) {
    "for every \u03c3"
  } else if (i == 1L) {
    paste0("for \u03c3 below ", upper, unit)
  } else if (i == nrow(st)) {
    paste0("for \u03c3 of ", lower, unit, " or more")
  } else {
    paste0("for \u03c3 between ", lower, " and ", upper, unit)
  }
  sprintf("%d group%s %s (level %s)", n, pluralS(n), range,
    format(1 - alpha, nsmall = 2)
  )
}

#' The table of sigma intervals shown in the app
#'
#' Shows up to `n` intervals around the one holding `sigma`, which is in
#' bold, with a row at either end saying how many more there are.
#'
#' @param sens An `skm2Sensitivity` object.
#' @param alpha The level in use; one of `sens$alpha`.
#' @param sigma The standard deviation in use, or `NA`.
#' @param n The most intervals to show.
#'
#' @return A data frame of character columns holding HTML.
#'
#' @noRd
sensitivityAppTable = function(sens, alpha, sigma, n = 11) {
  tab = sensitivityTable(sens, chooseAlpha(sens, alpha), sigma, n, digits = 2)
  out = data.frame(
    from = tab$from, to = tab$to, groups = as.character(tab$nGroups)
  )
  bold = tab$current
  out[bold, ] = lapply(out[bold, , drop = FALSE], function(v) {
    paste0("<strong>", v, "</strong>")
  })
  more = function(k, which) {
    data.frame(
      from = sprintf("<em>%d more with %s \u03c3</em>", k, which),
      to = "", groups = ""
    )
  }
  if (attr(tab, "before") > 0L) {
    out = rbind(more(attr(tab, "before"), "smaller"), out)
  }
  if (attr(tab, "after") > 0L) {
    out = rbind(out, more(attr(tab, "after"), "larger"))
  }
  names(out) = c("\u03c3 from (\u00d7 10\u207b\u2075)", "to", "Groups")
  out
}

#' Sample chosen when a file with several samples is loaded
#'
#' @param samples Samples from `readSamples()`.
#'
#' @return The index of the first recovered sample, or 1 if there are
#'   none.
#'
#' @noRd
defaultSample = function(samples) {
  types = vapply(samples, `[[`, character(1), "type")
  first = which(types == "recovered")[1]
  if (is.na(first)) {
    return(1L)
  }
  first
}

#' Labels for the sample picker
#'
#' @param samples Samples from `readSamples()`.
#'
#' @return Labels such as `"R2 (recovered, 6)"`, or `"Sample 1 (6)"` when
#'   the type is not known.
#'
#' @noRd
sampleLabels = function(samples) {
  vapply(samples, function(smp) {
    if (is.na(smp$type)) {
      return(sprintf("%s (%d)", smp$name, length(smp$value)))
    }
    sprintf("%s (%s, %d)", smp$name, smp$type, length(smp$value))
  }, character(1))
}
