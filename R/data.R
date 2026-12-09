#' Example ATO object
#'
#' The ATO package comes with a small example ATO object to allow for quick
#' exploration of the object structure
#'
#' @format An S4 object with 8 slots:
#' \describe{
#'   \item{ani}{Information about tagged animals.}
#'   \item{dep}{Information about deployments.}
#'   \item{det}{Information about detections.}
#'   \item{obs}{Information about observations.}
#'   \item{tag}{Information about tags.}
#'   \item{pkg}{Reserved for other packages of the trackyverse}
#'   \item{log}{Log of actions.}
#' }
#' @source The data in the example is the same as provided by the package actel,
#'  and was collected by the author
#'
#' @name example_ato
#'
#' @seealso [ATO::make_ani()], [ATO::make_dep()], [ATO::make_det()],
#' [ATO::make_obs()], and [ATO::make_tag()]
#' @keywords internal
#'
'example_ato'
