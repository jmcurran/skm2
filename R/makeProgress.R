#' A minimal progress bar
#'
#' Uses 'cli' if it is installed, which shows elapsed time and an estimate
#' of the time remaining, and `utils::txtProgressBar()` otherwise. 'cli' is
#' only suggested, so it is called with `cli::` after checking it is
#' available rather than imported.
#'
#' @param total Total amount of work.
#' @param show Show the bar? If not, the returned functions do nothing.
#' @param label Label for the bar.
#' @param envir Frame the 'cli' bar is attached to; it is closed when that
#'   frame exits. Defaults to the caller.
#'
#' @return A list with functions `tick(n)`, which advances the bar by `n`,
#'   and `close()`.
#'
#' @importFrom utils txtProgressBar setTxtProgressBar getTxtProgressBar
#' @noRd
makeProgress = function(total, show, label = "Simulating",
                        envir = parent.frame()) {
  noop = list(
    tick = function(n) {
      invisible(NULL)
    },
    close = function() {
      invisible(NULL)
    }
  )
  if (!isTRUE(show)) {
    return(noop)
  }

  if (requireNamespace("cli", quietly = TRUE)) {
    id = cli::cli_progress_bar(
      name = label, total = total, clear = FALSE, .envir = envir,
      format = paste(
        "{cli::pb_name} {cli::pb_bar} {cli::pb_percent}",
        "| {cli::pb_elapsed} elapsed | ETA {cli::pb_eta}"
      )
    )
    return(list(
      tick = function(n) {
        cli::cli_progress_update(id = id, inc = n, .envir = envir)
      },
      close = function() {
        cli::cli_progress_done(id = id, .envir = envir)
      }
    ))
  }

  bar = txtProgressBar(min = 0, max = total, style = 3)
  list(
    tick = function(n) {
      setTxtProgressBar(bar, getTxtProgressBar(bar) + n)
    },
    close = function() {
      close(bar)
    }
  )
}
