#' Check that Something is Units
#'
#' Checks if something is parseable as units.
#' The function \code{resolve()} tries to guess
#' whether a 'guide' attribute is recognized
#' as units.  It checks the 'units' package
#' for known examples. Something unusual
#' like 'IU' (international units) is likely
#' not listed by default.  You can add it
#' yourself, as illustrated in the examples
#' below.
#'
#' @param x object
#' @param ... passed arguments
#' @export
#' @return logical
#' @family parseable
#' @examples
#' is_parseable(c('kg/m2','kg/m^2','kg.m/s2','µg/L')) # yes
#' is_parseable('foo')                                # no
#' declare_unit('foo')
#' is_parseable('foo')                                # yes
is_parseable <- function(x,...)UseMethod('is_parseable')


#' Check Something is Parseable as Units
#'
#' Checks if something is parseable as units.
#' Tests against the udunits library in \pkg{units}.
#' See \code{\link[units]{as_units}}.
#' See also \code{\link{declare_unit}}
#' for finer control.
#'
#' @param x character
#' @param ... passed arguments
#' @export
#' @keywords internal
#' @importFrom units as_units
#' @return logical
#' @family parseable
#' @examples
#' is_parseable(c('kg/m2','kg/m^2','kg.m/s2','µg/L'))
#' is_parseable('foo')
#' declare_unit('foo')
#' is_parseable('foo')
#'
is_parseable.default <- function(x,...){
  res <- sapply(x, .is_parseable.default, ..., USE.NAMES = FALSE)
  res
}

.is_parseable.default <- function(x,...){
  stopifnot(length(x) == 1)
  res <- try(
    silent = TRUE,
    suppressWarnings(
      suppressMessages(
        as_units(x,...)
      )
    )
  )
  res <- !inherits(res, 'try-error')
  res
}



