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
  cleanMeasurements(fields[nzchar(fields)])
}

#' Convert text fields to numbers
#'
#' @param values Character vector of fields.
#'
#' @return A numeric vector. An error lists any fields that are not
#'   numbers.
#'
#' @importFrom utils head
#' @noRd
cleanMeasurements = function(values) {
  values = trimws(as.character(values))
  values = gsub('^"|"$', "", values)
  values = values[!is.na(values) & nzchar(values)]
  x = suppressWarnings(as.numeric(values))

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
#' temperatures are tens of degrees Celsius. So values between 1.3 and 2
#' are taken to be refractive indices and anything else a temperature.
#'
#' @param x Numeric vector.
#'
#' @return `"ri"` if all of `x` look like refractive indices,
#'   `"temperature"` if none do, and `"mixed"` otherwise.
#'
#' @noRd
guessMeasurementType = function(x) {
  isRi = x > 1.3 & x < 2
  if (all(isRi)) {
    return("ri")
  }
  if (!any(isRi)) {
    return("temperature")
  }
  "mixed"
}
