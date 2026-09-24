#' Find the default critical value table without regenerating it
#'
#' Looks first for a table the user has regenerated, saved at
#' `skm2TablePath()`, then for the built-in data set `critTable`.
#'
#' @return The table with a `source` attribute, or `NULL` if neither exists.
#'
#' @noRd
findTable = function() {
  path = skm2TablePath()
  if (file.exists(path)) {
    tab = tryCatch(readRDS(path), error = function(e) {
      NULL
    })
    if (is.matrix(tab)) {
      attr(tab, "source") = path
      return(tab)
    }
    warning(
      "Could not read the critical value table at ", path,
      "; ignoring it.",
      call. = FALSE
    )
  }

  tab = loadDataset("critTable")
  if (!is.null(tab)) {
    attr(tab, "source") = "built-in data set critTable"
  }
  tab
}

#' Regenerate the default table and save it
#'
#' Only called when the user asks for it, either with
#' `skm2Table(regenerate = TRUE)` or by agreeing at the prompt.
#'
#' @param nsim,cores,seed Passed to `skm2MakeTable()`.
#'
#' @return The new table, with a `source` attribute.
#'
#' @noRd
regenerateTable = function(nsim, cores, seed) {
  message(sprintf(
    paste0(
      "Simulating critical values for k = 2..99 with nsim = %s ",
      "using %d core(s). This may take a few minutes."
    ),
    format(nsim, big.mark = ",", scientific = FALSE), cores
  ))
  tab = skm2MakeTable(nsim = nsim, seed = seed, cores = cores, progress = TRUE)
  path = skm2TablePath()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(tab, path)
  message("Saved to ", path)
  attr(tab, "source") = path
  tab
}
