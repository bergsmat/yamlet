#' Reorder a List
#' 
#' Reorders a list.
#' Creates temporary default names where missing
#' by means of \code{\link{deparse1}}.
#' Use dplyr-style selection rules 
#' to reorder the list by name.
#' It is an error if the effective names are not unique.
#'
#' @param x list
#' @param ... unnamed arguments whose values are the actual or implied element names
#' @return list (named if x was named)
#' @exportS3Method stats::reorder
#' @examples
#' library(magrittr)
#' x <- list(a = 1, b = 2, 3, NULL)
#' x %>% reorder(`NULL`, b, a, `3`)
#' x %>% reorder(`3`, everything())
#' 
#' 
reorder.list <- function(x, ...) {
  hasNames <- !is.null(names(x))
  nms <- names(x)
  if(is.null(nms)){
    nms <- rep('', length(x))
  }
  mis <- nms == ''
  defaults <- unlist(lapply(x, deparse1))
  names(x)[mis] <- defaults[mis]
  d <- anyDuplicated(names(x))
  if(d > 0) stop('duplicated name ', names(x)[[d]])
  # now names are unique
  # names in original order
  bad <- names(x)[mis]
  vars <- selected(x, ...)
  x <- x[vars]
  names(x)[names(x) %in% bad] <- ''
  if(!hasNames){
    names(x) <- NULL
  }
  
  x
}
