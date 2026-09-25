#' Read samples of measurements from a file
#'
#' Reads one or more samples of refractive indices or temperatures from a
#' `.csv`, `.txt`, `.xlsx` or `.td3` file. `.td3` files are read with
#' `readTd3()`. The other files can be laid out in either of two ways:
#'
#' * **Long:** a header row with a column named `label` and one value
#'   column named `temp`, `temperature`, `ri` or `value` (in any order and
#'   any case; other columns are ignored). Each row is one measurement,
#'   and rows with the same label form a sample. The column name does not
#'   decide whether the values are temperatures or refractive indices;
#'   that is guessed from the values (see `guessMeasurementType()`).
#' * **Wide:** each column is a sample. If the first row contains text it
#'   is taken as the sample names, and a blank name becomes `"Sample j"`
#'   for column `j`; otherwise the samples are named `"Sample 1"`,
#'   `"Sample 2"`, and so on. Columns with no numbers at all (such as
#'   notes) are ignored. A single column is the simplest case.
#'
#' Blank cells are skipped. `.txt` files may be separated by tabs, commas,
#' semicolons or spaces.
#'
#' @param path Path to the file.
#' @param ext File extension. Shiny uploads are saved without their
#'   original name, so this is given separately.
#'
#' @return A list with one element per sample, in file order, each a list
#'   with `name`, `type` (`"control"` or `"recovered"` for `.td3` files,
#'   `NA` otherwise), `notes`, `row` (the row of each measurement: the
#'   spreadsheet row for `.td3` files, otherwise the data row, not counting
#'   the header) and `value`.
#'
#' @importFrom tools file_ext
#' @noRd
readSamples = function(path, ext = file_ext(path)) {
  ext = tolower(ext)
  if (ext == "td3") {
    return(readTd3(path))
  }
  sampleTable(readCells(path, ext))
}

#' Read a file into a matrix of cells
#'
#' @param path Path to the file.
#' @param ext File extension: `"csv"`, `"txt"` or `"xlsx"`.
#'
#' @return A character matrix, with `NA` for empty cells. Empty rows and
#'   columns are dropped.
#'
#' @importFrom utils read.table
#' @noRd
readCells = function(path, ext) {
  if (ext == "xlsx") {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Reading .xlsx files needs the readxl package.", call. = FALSE)
    }
    sheet = readxl::read_excel(
      path,
      col_names = FALSE, col_types = "text", .name_repair = "minimal"
    )
    cells = as.matrix(as.data.frame(sheet))
  } else if (ext %in% c("csv", "txt")) {
    lines = readLines(path, warn = FALSE)
    lines = lines[nzchar(trimws(lines))]
    if (length(lines) == 0L) {
      stop("No measurements were found.", call. = FALSE)
    }
    cells = as.matrix(read.table(
      text = lines, sep = guessSeparator(lines, ext), header = FALSE,
      colClasses = "character", fill = TRUE, strip.white = TRUE,
      quote = "\"'", comment.char = "", na.strings = character(0)
    ))
  } else {
    stop("Files must be .csv, .txt, .xlsx or .td3.", call. = FALSE)
  }

  cells = trimws(cells)
  cells[!is.na(cells) & !nzchar(cells)] = NA
  dimnames(cells) = NULL
  cells = cells[rowSums(!is.na(cells)) > 0L, , drop = FALSE]
  cells = cells[, colSums(!is.na(cells)) > 0L, drop = FALSE]
  if (length(cells) == 0L) {
    stop("No measurements were found.", call. = FALSE)
  }
  cells
}

#' Guess the separator of a delimited text file
#'
#' @param lines The lines of the file.
#' @param ext File extension.
#'
#' @return A separator for `read.table()`: `","` for `.csv` files;
#'   otherwise a tab, comma or semicolon if any line has one, or `""`
#'   (white space).
#'
#' @noRd
guessSeparator = function(lines, ext) {
  if (ext == "csv") {
    return(",")
  }
  for (sep in c("\t", ",", ";")) {
    if (any(grepl(sep, lines, fixed = TRUE))) {
      return(sep)
    }
  }
  ""
}

#' Split a table of cells into samples
#'
#' @param cells Character matrix from `readCells()`.
#'
#' @return A list of samples, as for `readSamples()`.
#'
#' @noRd
sampleTable = function(cells) {
  first = cells[1, ]
  isText = !is.na(first) & is.na(suppressWarnings(as.numeric(first)))
  if (!any(isText)) {
    return(wideSamples(cells, NULL))
  }

  header = tolower(first)
  labelCol = which(header == "label")
  valueCol = which(header %in% c("temp", "temperature", "ri", "value"))
  if (length(labelCol) == 1L && length(valueCol) == 1L) {
    return(longSamples(cells[-1, , drop = FALSE], labelCol, valueCol))
  }
  wideSamples(cells[-1, , drop = FALSE], first)
}

#' Samples from a long table
#'
#' @param body Data rows of the table (no header).
#' @param labelCol,valueCol Columns holding the labels and values.
#'
#' @return A list of samples, in order of first appearance.
#'
#' @noRd
longSamples = function(body, labelCol, valueCol) {
  rows = which(!is.na(body[, valueCol]))
  label = body[rows, labelCol]
  value = sampleNumbers(body[rows, valueCol], sprintf("row %d", rows))
  if (anyNA(label)) {
    stop(sprintf(
      "Row %d has a value but no label.", rows[is.na(label)][1]
    ), call. = FALSE)
  }
  if (length(value) == 0L) {
    stop("No measurements were found.", call. = FALSE)
  }

  lapply(unique(label), function(name) {
    keep = label == name
    newSample(name, rows[keep], value[keep])
  })
}

#' Samples from a wide table
#'
#' @param body Data rows of the table (no header).
#' @param names Header row, or `NULL` if there is none.
#'
#' @return A list of samples, one per column that contains numbers.
#'
#' @noRd
wideSamples = function(body, names) {
  if (is.null(names)) {
    names = rep(NA_character_, ncol(body))
  }
  blank = is.na(names)
  names[blank] = paste("Sample", which(blank))
  names = make.unique(names, sep = " ")

  samples = list()
  for (j in seq_len(ncol(body))) {
    rows = which(!is.na(body[, j]))
    cells = body[rows, j]
    ## A column with no numbers at all, such as notes, is not a sample
    if (all(is.na(suppressWarnings(as.numeric(cells))))) {
      next
    }
    value = sampleNumbers(
      cells, sprintf("column %d (%s), row %d", j, names[j], rows)
    )
    samples[[length(samples) + 1L]] = newSample(names[j], rows, value)
  }
  if (length(samples) == 0L) {
    stop("No measurements were found.", call. = FALSE)
  }
  samples
}

#' Convert the cells of a sample to numbers
#'
#' @param cells Character vector of non-empty cells.
#' @param where Where each cell is, for error messages.
#'
#' @return A numeric vector. An error lists the first few cells that are
#'   not numbers.
#'
#' @importFrom utils head
#' @noRd
sampleNumbers = function(cells, where) {
  x = suppressWarnings(as.numeric(cells))
  bad = which(is.na(x))
  if (length(bad) > 0L) {
    stop(
      "These values are not numbers: ",
      paste(
        sprintf("'%s' (%s)", cells[head(bad, 3)], where[head(bad, 3)]),
        collapse = ", "
      ),
      if (length(bad) > 3L) ", ...",
      call. = FALSE
    )
  }
  x
}

#' Construct a sample
#'
#' @param name Sample name.
#' @param row Rows of the measurements.
#' @param value The measurements.
#' @param type `"control"`, `"recovered"` or `NA`.
#' @param notes A note, or `NA`.
#'
#' @return A list with `name`, `type`, `notes`, `row` and `value`.
#'
#' @noRd
newSample = function(name, row, value, type = NA_character_,
                     notes = NA_character_) {
  list(
    name = name, type = type, notes = notes,
    row = as.integer(row), value = value
  )
}
