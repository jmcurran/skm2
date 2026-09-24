#' Fit a temperature to refractive index calibration line
#'
#' Fits \eqn{RI = a + bT} by least squares to reference glasses of known
#' refractive index and their measured match temperatures.
#'
#' @param temperature Match temperatures of the reference glasses.
#' @param ri Their refractive indices.
#'
#' @return A calibration: a list with `intercept`, `slope`, `rSquared`, and
#'   the `temperature` and `ri` used.
#'
#' @importFrom stats lm coef
#' @noRd
fitCalibration = function(temperature, ri) {
  if (length(temperature) != length(ri)) {
    stop(
      "There must be the same number of temperatures and refractive ",
      "indices.",
      call. = FALSE
    )
  }
  if (length(unique(temperature)) < 2L) {
    stop(
      "At least two reference glasses with different temperatures are ",
      "needed.",
      call. = FALSE
    )
  }

  fit = lm(ri ~ temperature)
  rSquared = NA_real_
  if (length(ri) > 2L) {
    rSquared = summary(fit)$r.squared
  }
  list(
    intercept = unname(coef(fit)[1]), slope = unname(coef(fit)[2]),
    rSquared = rSquared, temperature = temperature, ri = ri
  )
}

#' Read a calibration line from a .ini file
#'
#' Reads the `Slope` and `Intercept` of a temperature to refractive index
#' calibration from a `.ini` file such as those written by the original
#' Windows program:
#'
#' ```
#' Slope=-0.00037016
#' Intercept= 1.54380000
#' ```
#'
#' Keys are not case sensitive. Section headers (`[...]`), comments
#' (starting with `;` or `#`) and other keys are ignored.
#'
#' @param path Path to the file.
#'
#' @return A calibration: a list with `intercept`, `slope` and `rSquared`
#'   (`NA`).
#'
#' @importFrom tools toTitleCase
#' @noRd
readCalibrationIni = function(path) {
  lines = trimws(readLines(path, warn = FALSE))
  lines = lines[grepl("=", lines, fixed = TRUE) & !grepl("^[;#[]", lines)]
  keys = tolower(trimws(sub("=.*$", "", lines)))
  values = suppressWarnings(as.numeric(trimws(sub("^[^=]*=", "", lines))))

  getValue = function(key) {
    v = values[keys == key]
    if (length(v) != 1L || is.na(v)) {
      stop(
        "The .ini file must have exactly one numeric '",
        toTitleCase(key), "=' line.",
        call. = FALSE
      )
    }
    v
  }
  list(
    intercept = getValue("intercept"), slope = getValue("slope"),
    rSquared = NA_real_
  )
}

#' Convert temperatures to refractive indices
#'
#' @param temperature Numeric vector of temperatures.
#' @param cal A calibration from `fitCalibration()`, or any list with
#'   `intercept` and `slope`.
#'
#' @return Numeric vector of refractive indices.
#'
#' @noRd
applyCalibration = function(temperature, cal) {
  cal$intercept + cal$slope * temperature
}

#' Location of saved calibration lines
#'
#' Calibrations saved from [skm2App()] are kept in a single file in the
#' directory given by [tools::R_user_dir()]. The app also keeps the last
#' calibration used in `lastCalibration.rds` in the same directory, so it
#' can be filled in next time. Nothing is written there unless a
#' calibration is saved, loaded or used for grouping in the app.
#'
#' @return The file path (the file may not exist).
#' @export
#' @examples
#' skm2CalibrationPath()
skm2CalibrationPath = function() {
  file.path(R_user_dir("skm2", which = "config"), "calibrations.rds")
}

#' Location of the last calibration used
#'
#' @param calPath File of saved calibrations; the last calibration is kept
#'   in the same directory.
#'
#' @return The file path (the file may not exist).
#'
#' @noRd
lastCalibrationPath = function(calPath = skm2CalibrationPath()) {
  file.path(dirname(calPath), "lastCalibration.rds")
}

#' Read the last calibration used
#'
#' @param path File written by `saveLastCalibration()`.
#'
#' @return The calibration with its `name` (possibly `""`), or `NULL` if
#'   there is none or it cannot be read.
#'
#' @noRd
readLastCalibration = function(path = lastCalibrationPath()) {
  if (!file.exists(path)) {
    return(NULL)
  }
  cal = tryCatch(readRDS(path), error = function(e) {
    NULL
  })
  if (!is.list(cal) || !is.numeric(cal$intercept) || !is.numeric(cal$slope)) {
    return(NULL)
  }
  cal
}

#' Remember the last calibration used
#'
#' @param cal A calibration. Anything else, such as the message the app
#'   shows when there is no valid calibration, is ignored.
#' @param name Its name, or `""` if it has not been saved.
#' @param path File to write.
#'
#' @return `path`, invisibly, or `NULL` if nothing was written.
#'
#' @noRd
saveLastCalibration = function(cal, name, path = lastCalibrationPath()) {
  if (!is.list(cal)) {
    return(invisible(NULL))
  }
  cal$name = name
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cal, path)
  invisible(path)
}

#' Read saved calibrations
#'
#' @param path File of saved calibrations.
#'
#' @return A named list of calibrations; empty if there are none.
#'
#' @noRd
readCalibrations = function(path = skm2CalibrationPath()) {
  if (!file.exists(path)) {
    return(list())
  }
  readRDS(path)
}

#' Save a calibration under a name
#'
#' Replaces any calibration already saved with the same name.
#'
#' @param name Name of the calibration.
#' @param cal The calibration.
#' @param path File of saved calibrations.
#'
#' @return The updated list of calibrations, invisibly.
#'
#' @noRd
saveCalibration = function(name, cal, path = skm2CalibrationPath()) {
  name = trimws(name)
  if (!nzchar(name)) {
    stop("Give the calibration a name.", call. = FALSE)
  }
  cal$saved = format(Sys.time(), "%Y-%m-%d %H:%M")
  cals = readCalibrations(path)
  cals[[name]] = cal
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cals, path)
  invisible(cals)
}

#' Delete a saved calibration
#'
#' @param name Name of the calibration.
#' @param path File of saved calibrations.
#'
#' @return The updated list of calibrations, invisibly.
#'
#' @noRd
deleteCalibration = function(name, path = skm2CalibrationPath()) {
  cals = readCalibrations(path)
  cals[[name]] = NULL
  if (file.exists(path)) {
    saveRDS(cals, path)
  }
  invisible(cals)
}

#' Describe a calibration line in words
#'
#' @param cal A calibration.
#'
#' @return A string.
#'
#' @noRd
formatCalibration = function(cal) {
  text = sprintf(
    "RI = %s %s %s \u00d7 T",
    formatC(cal$intercept, format = "f", digits = 6),
    if (cal$slope < 0) "\u2212" else "+",
    formatC(abs(cal$slope), format = "e", digits = 4)
  )
  if (!is.null(cal$rSquared) && !is.na(cal$rSquared)) {
    text = sprintf(
      "%s  (%d standards, R\u00b2 = %s)", text, length(cal$ri),
      formatC(cal$rSquared, format = "f", digits = 5)
    )
  }
  text
}
