#' Interactive SKM2 grouping app
#'
#' Starts a Shiny app for grouping glass measurements with [skm2()]. In the
#' app you can:
#'
#' * load measurements from a `.csv`, `.txt` or `.xlsx` file (the first
#'   column is used, and a header row is skipped), or type them in,
#'   separated by commas;
#' * say whether they are refractive indices or match temperatures (the app
#'   guesses from the values);
#' * for temperatures, set up a calibration line converting temperature to
#'   refractive index, either fitted to reference glasses or entered
#'   directly, and save it by name for later sessions (see
#'   [skm2CalibrationPath()]);
#' * choose the confidence level for each split (0.90, 0.95 or 0.99, that
#'   is \eqn{\alpha} = 0.1, 0.05 or 0.01) and the measurement standard
#'   deviation;
#' * view the data in increasing order and, after clicking **Group**, the
#'   splitting tree, with each fragment shown as a node labelled by its
#'   sorted position and coloured by group.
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
          selected = "0.01", inline = TRUE
        ),
        shiny::numericInput(
          "sigma", "Measurement standard deviation (RI)",
          value = 4e-5, min = 0, step = 1e-5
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
            shiny::h4("Grouping"),
            shiny::uiOutput("treeUi")
          )
        )
      )
    )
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
        "file", "One column of values (.csv, .txt or .xlsx)",
        accept = c(".csv", ".txt", ".xlsx")
      )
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
          "Fit to reference glasses" = "fit",
          "Enter intercept and slope" = "manual"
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
        shiny::numericInput("calIntercept", "Intercept", value = NA),
        shiny::numericInput("calSlope", "Slope (per \u00b0C)", value = NA)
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
#' @noRd
appServer = function(calPath = skm2CalibrationPath()) {
  function(input, output, session) {
    raw = shiny::reactiveVal(NULL)
    savedCals = shiny::reactiveVal(readCalibrations(calPath))

    setData = function(read) {
      x = tryCatch(read(), error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error")
        NULL
      })
      if (is.null(x)) {
        return(invisible(NULL))
      }
      raw(x)
      shiny::updateRadioButtons(session, "type",
        selected = guessMeasurementType(x)
      )
    }

    shiny::observeEvent(input$file, {
      setData(function() {
        readMeasurements(
          input$file$datapath, file_ext(input$file$name)
        )
      })
    })
    shiny::observeEvent(input$useText, {
      setData(function() {
        parseMeasurements(input$text)
      })
    })

    ## Calibration -----------------------------------------------------------
    shiny::observe({
      shiny::updateSelectInput(session, "savedCal",
        choices = names(savedCals())
      )
    })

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
        shiny::updateSelectInput(session, "savedCal",
          choices = names(result), selected = trimws(input$calName)
        )
        shiny::showNotification(
          paste0("Saved calibration \"", trimws(input$calName), "\".")
        )
      }
    })

    shiny::observeEvent(input$loadCal, {
      cal = savedCals()[[input$savedCal]]
      if (is.null(cal)) {
        return()
      }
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
      shiny::updateTextInput(session, "calName", value = input$savedCal)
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

    settings = shiny::reactive({
      list(alpha = as.numeric(input$level), sigma = input$sigma)
    })

    result = shiny::reactiveVal(NULL)

    shiny::observeEvent(input$group, {
      x = ri()
      s = settings()
      if (is.character(x)) {
        shiny::showNotification(x, type = "error")
        return()
      }
      if (is.na(s$sigma) || s$sigma <= 0) {
        shiny::showNotification(
          "The standard deviation must be positive.", type = "error"
        )
        return()
      }
      res = shiny::withProgress(message = "Grouping", {
        withCallingHandlers(
          skm2(x, sigma = s$sigma, alpha = s$alpha,
               table = skm2Table(ask = FALSE)),
          message = function(m) {
            shiny::showNotification(conditionMessage(m))
            invokeRestart("muffleMessage")
          }
        )
      })
      result(res)
    })

    ## The grouping is only shown while it matches the current data and
    ## settings.
    current = shiny::reactive({
      res = result()
      x = ri()
      s = settings()
      if (is.null(res) || is.character(x)) {
        return(NULL)
      }
      same = identical(res$x, x) && isTRUE(res$alpha == s$alpha) &&
        isTRUE(res$sigma == s$sigma)
      if (!same) {
        return(NULL)
      }
      res
    })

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
        dataTable(x, input$type, ri(), current())
      },
      align = "r", sanitize.text.function = identity
    )

    output$treeUi = shiny::renderUI({
      res = current()
      if (is.null(res)) {
        msg = "Click Group to group the measurements."
        if (!is.null(result())) {
          msg = "The data or settings have changed. Click Group to regroup."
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
#'
#' @return A data frame of formatted columns, one row per measurement. The
#'   `Group` column holds HTML, with a dot in the group's colour.
#'
#' @noRd
dataTable = function(x, type, ri, res) {
  ## Sort by RI when it is available; a negative calibration slope reverses
  ## the order of the temperatures.
  ord = order(x)
  if (!is.character(ri)) {
    ord = order(ri)
  }
  tab = data.frame(
    Obs = as.character(seq_along(x)), "Input row" = as.character(ord),
    check.names = FALSE
  )
  if (identical(type, "temperature")) {
    tab[["Temp (\u00b0C)"]] = formatC(x[ord], format = "f", digits = 2)
  }
  if (!is.character(ri)) {
    tab$RI = formatC(ri[ord], format = "f", digits = 5)
  }
  if (!is.null(res)) {
    g = res$groups[ord]
    tab$Group = sprintf(
      '<span style="color:%s">&#9679;</span> %d', skm2Palette(res$nGroups)[g], g
    )
  }
  tab
}
