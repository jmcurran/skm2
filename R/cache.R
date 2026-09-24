#' Session cache for skm2
#'
#' Environment holding the critical value table in use for the session
#' (`table`) and any critical values simulated on the fly (keys starting
#' with `sim_`).
#'
#' @noRd
skm2Cache = new.env(parent = emptyenv())
