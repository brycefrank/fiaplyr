#' Virtual Parent Class for fiaplyr
#'
#' @slot db A DBIConnection object.
#' @slot tables A list of lazy queries for the tables.
#' @slot pipeline Pending operations grouped by target table and operation.
#' @slot spec The AnalysisSpec used.
#' @export
setClass("BaseHandler",
  slots = list(
    db = "DBIConnection",
    tables = "list",
    pipeline = "list",
    spec = "AnalysisSpec"
  ),
  contains = "VIRTUAL"
)
