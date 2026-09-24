#' Read a .td3 file from the original Windows program
#'
#' Reads the samples in a TDENSITY 3.0 (`.td3`) file, following
#' `OpenTD3File()` in the original C code. The program was a spreadsheet
#' with one column per sample, and the file lists the non-empty cells of
#' each column in turn:
#'
#' ```
#' TD30
#' R1              sample name
#' 1               sample type: 0 = control, 1 = recovered
#' None            a one-line note, or "None"
#'   1   2  66.05  spreadsheet row, column and match temperature
#'   ...
#' END_SAMPLE      another sample follows
#' ...
#' END
#' ```
#'
#' Gaps in the row numbers are empty cells and are ignored. Blank lines are
#' skipped, as in the original, and Windows line endings are accepted.
#' Unlike the original, a malformed file gives an error rather than being
#' silently misread.
#'
#' @param path Path to the file.
#'
#' @return A list with one element per sample, in file order, each a list
#'   with `name`, `type` (`"control"` or `"recovered"`), `notes` (`NA` for
#'   "None"), `row` (the spreadsheet rows) and `value` (the temperatures);
#'   see `newSample()`.
#'
#' @noRd
readTd3 = function(path) {
  lines = trimws(readLines(path, warn = FALSE))
  lineNo = which(nzchar(lines))
  lines = lines[lineNo]
  if (length(lines) == 0L || lines[1] != "TD30") {
    stop("This is not a .td3 file: the first line is not TD30.", call. = FALSE)
  }

  samples = list()
  i = 2L
  repeat {
    if (i + 2L > length(lines)) {
      stop("The file ends in the middle of a sample.", call. = FALSE)
    }
    name = lines[i]
    if (!lines[i + 1L] %in% c("0", "1")) {
      stop(sprintf(
        "Line %d: the type of sample '%s' is '%s'; it must be 0 or 1.",
        lineNo[i + 1L], name, lines[i + 1L]
      ), call. = FALSE)
    }
    type = c("control", "recovered")[as.integer(lines[i + 1L]) + 1L]
    notes = lines[i + 2L]
    if (notes == "None") {
      notes = NA_character_
    }

    first = i + 3L
    last = first
    while (last <= length(lines) && !lines[last] %in% c("END_SAMPLE", "END")) {
      last = last + 1L
    }
    if (last > length(lines)) {
      stop("The file has no END line.", call. = FALSE)
    }

    cells = td3Cells(lines[seq_len(last - first) + first - 1L],
      lineNo[seq_len(last - first) + first - 1L]
    )
    samples[[length(samples) + 1L]] = newSample(
      name, cells$row, cells$temperature,
      type = type, notes = notes
    )

    if (lines[last] == "END") {
      break
    }
    i = last + 1L
  }
  samples
}

#' Parse the cell lines of one .td3 sample
#'
#' @param lines Lines of the form `row column value`.
#' @param lineNo Their line numbers in the file, for error messages.
#'
#' @return A list with integer `row` and numeric `temperature`.
#'
#' @noRd
td3Cells = function(lines, lineNo) {
  fields = strsplit(lines, "[[:space:]]+")
  values = suppressWarnings(lapply(fields, as.numeric))
  ok = vapply(values, function(v) {
    length(v) == 3L && !anyNA(v)
  }, logical(1))
  if (!all(ok)) {
    bad = which(!ok)[1]
    stop(sprintf(
      "Line %d is not 'row column temperature': %s",
      lineNo[bad], lines[bad]
    ), call. = FALSE)
  }
  list(
    row = as.integer(vapply(values, `[`, numeric(1), 1L)),
    temperature = vapply(values, `[`, numeric(1), 3L)
  )
}
