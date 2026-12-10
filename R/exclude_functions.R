#' Exclude rows from an ATO slot
#'
#' If exclusion parameters are not provided, removes the entire slot.
#'
#' @param object an \code{\link[ATO]{ATO}}
#' @param ... named arguments to exclude by. The argument's name must match
#'   one of the column names in the target slot. If only one value is provided,
#'   data is excluded by exact match. If two values are provided for continuous
#'   variables, data is filtered within the interval provided. If three or more
#'   values are provided, data is filtered by exact match. If no arguments
#'   are provided, the entire slot is removed.
#' @param slot The slot to be filtered.
#' @param hard If false (the default), animal rows are flagged as invalid
#'   through the valid column, but kept in the dataset. Switch to true to drop
#'   the rows that do not fit the filtering criteria (useful to improve
#'   performance when handling very large datasets).
#' @param silent Logical: Supress summary messages
#'
#' @return the updated ATO
#'
#' @examples
#' test_ato <- exclude(example_ato, "ani",
#'                     animal = c("4450", "4451"),
#'                     silent = TRUE)
#'
#' @export
#'
exclude <- function(
  object,
  slot = c("ani", "dep", "det", "tag", "obs"),
  ...,
  hard = FALSE,
  silent = FALSE
) {
  slot <- match.arg(slot)
  ATO::is_ato(object)
  ATO::has(object, slot, error = TRUE)

  checks <- list(...)
  if (length(checks) == 0) {
    to_run <- paste0("object@", slot, " <- ATO::.ATO_", slot)
    eval(parse(text = to_run))
  } else {
    filter_vec <- create_filter_vec(object, slot = slot, checks = checks)
    object <- .apply_filter(
      object,
      filter_vec,
      exclude = TRUE,
      slot = slot,
      hard = hard
    )
  }

  if (getOption("ATO_match_immediate", default = TRUE)) {
    object <- ATO::match_update(object, silent = TRUE)
  }
  return(object)
}

#' Wrapper to exclude detections that to not match the deployments
#'
#' @param object an \code{\link[ATO]{ATO}}
#' @param hard If false (the default), detections are flagged as invalid through
#'   the invalid column, but kept in the dataset. Switch to true to completely
#'   remove the detections from the dataset (useful to improve performance when
#'   handling very large datasets).
#'
#' @return the updated ATO
#'
#' @examples
#' test_ato <- ATO::init_ato(
#'              ani = ATO::ani(example_ato)[1:4, ],
#'              det = ATO::det(example_ato)[1000:1010, ],
#'              dep = ATO::dep(example_ato)[1, ]
#'             )
#'
#' excluded <- exclude_orphan_dets(test_ato)
#'
#' @export
#'
exclude_orphan_dets <- function(object, hard = FALSE) {
  ATO::is_ato(object)
  ATO::has(object, "det", error = TRUE)

  object <- exclude(object, "det", dep_match = NA_integer_, hard = hard)

  return(object)
}
