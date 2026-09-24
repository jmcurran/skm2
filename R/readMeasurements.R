#' Read a single column of measurements from a file
#'
#' Reads refractive indices or temperatures from a `.csv`, `.txt` or
#' `.xlsx` file. Only the first column is used. A header in the first row is
#' dropped if it is not a number. Blank rows are ignored.
#'
#' @param path Path to the file.
#' @param ext File extension (`"csv"`, `"txt"` or `"xlsx"`). Shiny uploads
#'   are saved without their original name, so this is given separately.
#'
#' @return A numeric vector, in file order.
#'
#' @importFrom tools file_ext
#' @noRd
readMeasurements = function(path, ext = file_ext(path)) {
  ext = tolower(ext)
  if (ext == "xlsx") {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Reading .xlsx files needs the readxl package.", call. = FALSE)
    }
    sheet = readxl::read_excel(path, col_names = FALSE, col_types = "text")
    if (ncol(sheet) == 0L) {
      stop("The spreadsheet is empty.", call. = FALSE)
    }
    return(cleanMeasurements(sheet[[1]]))
  }
  if (!ext %in% c("csv", "txt")) {
    stop("Files must be .csv, .txt or .xlsx.", call. = FALSE)
  }

  lines = trimws(readLines(path, warn = FALSE))
  lines = lines[nzchar(lines)]
  first = vapply(strsplit(lines, "[,;[:space:]]+"), function(f) {
    if (length(f) == 0L) {
      return(NA_character_)
    }
    f[1]
  }, character(1))
  cleanMeasurements(first)
}

#' Parse measurements typed into a text box
#'
#' @param text A string of numbers separated by commas, semicolons, spaces
#'   or new lines.
#'
#' @return A numeric vector, in the order typed.
#'
#' @noRd
parseMeasurements = function(text) {
  fields = unlist(strsplit(text, "[,;[:space:]]+"))
  values = cleanMeasurements(fields[nzchar(fields)], header = FALSE)
  values
}

#' Convert text fields to numbers
#'
#' @param values Character vector of fields.
#' @param header Drop the first field if it is not a number?
#'
#' @return A numeric vector. An error lists any fields that are not
#'   numbers.
#'
#' @importFrom utils head
#' @noRd
cleanMeasurements = function(values, header = TRUE) {
  values = trimws(as.character(values))
  values = gsub('^"|"$', "", values)
  values = values[!is.na(values) & nzchar(values)]
  x = suppressWarnings(as.numeric(values))
  if (header && length(x) > 0L && is.na(x[1])) {
    x = x[-1]
    values = values[-1]
  }

  bad = values[is.na(x)]
  if (length(bad) > 0L) {
    stop(
      "These values are not numbers: ",
      paste(head(bad, 5), collapse = ", "),
      if (length(bad) > 5L) ", ...",
      call. = FALSE
    )
  }
  if (length(x) == 0L) {
    stop("No measurements were found.", call. = FALSE)
  }
  x
}

#' Guess whether measurements are refractive indices or temperatures
#'
#' Glass refractive indices lie between about 1.4 and 1.8; GRIM match
#' temperatures are tens of degrees Celsius.
#'
#' @param x Numeric vector.
#'
#' @return `"ri"` or `"temperature"`.
#'
#' @noRd
guessMeasurementType = function(x) {
  if (all(x > 1.3 & x < 2)) {
    return("ri")
  }
  "temperature"
}
