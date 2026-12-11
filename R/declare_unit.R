#' Declare a Valid Unit
#'
#' Declares a valid unit, overwriting by default.
#' Generic, with method \code{\link{declare_unit.default}}.
#' if resolve() does not recognize a guide as 'units', 
#' you may want to declare it.
#' 
#' Unlike the underlying function 
#' \code{\link[units]{install_unit}},
#' this function silently overwrites
#' an existing installed unit instead of returning an error.
#' You can explicitly use \pkg{units}
#' interface for finer control.
#'
#' @param x object
#' @param ... passed arguments
#' @export
#' @family parseable
#' @examples
#' is_parseable(c(
#'   'kg/m2','kg/m^2',  # yes
#'   'kg.m/s2','µg/L'   # yes
#' ))                   # yes
#' is_parseable('foo')  # no
#' declare_unit('foo')
#' is_parseable('foo')  # yes
#' declare_unit('foo')  # repeatable

declare_unit <- function(x,...)UseMethod('declare_unit')


#' Declare a Valid Unit
#'
#' Declares a valid unit, overwriting by default.
#' Generic, with method \code{\link{declare_unit.default}}.
#' if resolve() does not recognize a guide as 'units', 
#' you may want to declare it.
#' 
#' We deliberately mask the underlying function 
#' \code{\link[units]{install_unit}}
#' with a substitute that silently overwrites
#' an existing installed unit instead of returning an error.
#' You can explicitly use \pkg{units}
#' interface for finer control.
#'
#' @param x character
#' @param ... ignored arguments
#' @param overwrite whether to attempt removal before installing
#' @export
#' @return logical
#' @keywords internal
#' @importFrom units install_unit remove_unit
#' @family parseable
#' @examples
#' is_parseable(c('kg/m2','kg/m^2','kg.m/s2','µg/L'))
#' is_parseable('foo')
#' declare_unit('foo')
#' is_parseable('foo')
#' declare_unit('foo') # repeatable
#'
declare_unit.default <- function(x, ..., overwrite = TRUE){
  res <- sapply(x, .declare_unit.default, overwrite = overwrite , USE.NAMES = FALSE)
  res
}

.declare_unit.default <- function(x, ..., overwrite = TRUE){
  stopifnot(length(x) == 1)
  if(overwrite){
    units::remove_unit(x)
  }
  res <- try(
    silent = TRUE,
    suppressWarnings(
      suppressMessages(
        units::install_unit(x)
      )
    )
  )
  res <- !inherits(res, 'try-error')
  res
}



