#' Resolve Guide
#'
#' Resolves implicit usage of default key 'guide' to explicit usage.
#' Generic, with methods 
#' \code{\link{resolve.decorated}} and \code{\link{resolve.dvec}}.
#' This function creates title attributes for continuous variables
#' by concatenating labels and units.  It converts factor-like
#' variables to classified factors, remembering the mapping between
#' levels and labels.
#' 
#' For decorated data.frames, \code{resolve(x, scripted = TRUE)} 
#' flexibly supports subscripts and superscripts for latex, html, and plotmath. 
#' Labels and units will be parsed using "spork" rules
#' (\code{\link[spork]{as_spork}}).
#' 
#'   * `_` precedes a subscript.
#'   * `^` precedes a superscript.
#'   * `.` is used to force the termination of either a superscript or a subscript 
#'   where necessary. 
#'   * Units should generally be written using `*`, `/`, and `^`; e.g. `kg*m^2/s^2`.
#'   * A literal backslash followed by `n` represents a newline. 
#'   * Greek letters are represented by their names, except where names are 
#'   enclosed in backticks.
#'   * Special characters mentioned above may be escaped with a backslash.
#'
#' @param x object
#' @param ... passed arguments
#' @export
#' @md
#' @return same as x
#' @family resolve
#' @examples
#' library(tibble)
#' library(magrittr)
#' 
#' # We create some sample data, and decorate it.
#' 
#' x <- tribble(
#'   ~SUBJID,  ~STUDY, ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
#'   '101-01', 101,    45,   0,    70,  0,     1,     20,   NA,
#'   '101-01', 101,    45,   0,    70,  1,     0,     NA,    1,
#'   '101-02', 101,    50,   1,    75,  0,     1,     20,   NA,
#'   '101-02', 101,    50,   1,    75,  2,     0,     NA,   10,
#'   '201-01', 201,    55,   1,    80,  0,     1,     20,   NA,
#'   '201-01', 201,    55,   1,    80,  4,     0,     NA,    5,
#'   '201-02', 201,    35,   0,    65,  0,     1,     20,   NA,
#'   '201-02', 201,    35,   0,    65,  8,     0,     NA,    3
#' )
#' 
#' x %<>% decorate('
#' 
#' SUBJID: Subject Identifier
#' STUDY:  Study Identifier
#' AGE:    [ Age, year ]
#' SEX:    [ Sex, [ Male: 1, Female: 0 ]]
#' WT:     [ Baseline Body Weight, kg ]
#' TIME:   [ Time Since First Dose, h ]
#' EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
#' AMT:    [ Dose Amount, mg ]
#' DV:     [ Drug Concentration, ng/mL ]
#' 
#' ')
#' 
#' # unresolved data displays conventionally:
#' x
#' 
#' # resolved data determines converts categoricals to factors ...
#' x %>% resolve
#' 
#' # and makes titles for continuous variables.
#' x %>% resolve %>% decorations(AGE, WT, TIME, AMT)
#' 


resolve <- function(x, ...)UseMethod('resolve')

#' Resolve Default
#'
#' By default, resolves by returning the unmodified object.
#' @param x object
#' @param ... passed arguments
#' @export
#' @keywords internal
#' @return class of x
#' @family resolve
resolve.default <- function(x, ...)x

#' Resolve Guide for Decorated
#'
#' Resolves implicit usage of default key 'guide' to
#' explicit usage for decorated class.
#' Calls 
#' \code{\link{explicit_guide}},
#' \code{\link{classified}}, and
#' \code{\link{make_title}}.
#' @param x decorated
#' @param ... passed to \code{\link{explicit_guide}}, \code{\link{classified}}, and \code{\link{make_title}}
#' @param scripted logical; invokes \code{\link{enscript.decorated}} if TRUE
#' @export
#' @keywords internal
#' @return decorated
#' @family resolve
#' @examples
#' # generate some decorated data
#' library(magrittr)
#' file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
#' x <- decorate(file)
#' x %>% decorations(Age, glyco)
#' 
#' # resolve everything, and show selected decorations
#' x %>% resolve %>% decorations(Age, glyco)
#' 
#' # resolve selectively, and show selected decorations
#' x %>% resolve(glyco) %>% decorations(Age, glyco)

resolve.decorated <- function(x, ..., scripted = FALSE){
  stopifnot(length(scripted) == 1, is.logical(scripted))
  x <- explicit_guide(x, ...)
  x <- classified(x, ...)
  x <- make_title(x, ...)
  if(!scripted) return(x)
  enscript(x, ...)
}

#' Resolve Guide for Decorated Vector
#'
#' Resolves implicit usage of default key 'guide' to
#' explicit usage for class dvec.
#' Simply calls \code{\link{explicit_guide}}
#' followed by \code{\link{classified}} if x has a codelist attribute.
#' If option \code{yamlet_with_title} is not NULL, and if 'units'
#' present, label and units will be concatenated by default to create
#' a title attribute.
#' @param x dvec
#' @param ... passed to \code{\link{explicit_guide}}, \code{\link{classified}}, and \code{\link{make_title}}
#' @export
#' @keywords internal
#' @return dvec or classified
#' @family resolve
#' @family dvec
#' @examples
#' library(magrittr)
#' x <- as_dvec(1:3, guide = list(a = 1, b = 2, c = 3))
#' x %>% str
#' x %>% classified %>% str
#' x %>% explicit_guide %>% classified %>% str
#' x %>% resolve %>% str

resolve.dvec <- function(x, ...){
  x <- explicit_guide(x, ...)
  if('codelist' %in% names(attributes(x))){
    x <- classified(x, ...)
  }
  if('units' %in% names(attributes(x))){
    x <- make_title(x, ...)
  }
  x
}

#' Resolve Guide for Factor
#'
#' Resolves implicit usage of default key 'guide' to
#' explicit usage for factor.
#' Calls \code{\link{explicit_guide}}
#' followed by \code{\link{classified}}.
#' If option \code{yamlet_with_title} is not NULL, and if 'units'
#' present, label and units will be concatenated by default to create
#' a title attribute (but this is generally unexpected).
#' 
#' If decorating a factor with a guide, it is recommended to 
#' supply one that resolves to a codelist. An even safer practice
#' is to convert the factor first to character, so that there are 
#' no factor levels to disagree with the (somewhat equivalent) codelist.
#' 
#' @param x factor
#' @param ... passed to \code{\link{explicit_guide}}, \code{\link{classified}}, and \code{\link{make_title}}
#' @export
#' @keywords internal
#' @return classified
#' @family resolve
#' @family dvec
#' @examples
#' library(magrittr)
#' x <- factor(1:3)
#' attr(x, 'guide') <- list(a = 1, b = 2, c = 3)
#' x
#' resolve(x)
#' x <- data.frame(bar = x)
#' x
#' resolve(x)
#' 
resolve.factor <- function(x, ...){
  x <- explicit_guide(x, ...)
  x <- classified(x, ...)
  if('units' %in% names(attributes(x))){
    x <- make_title(x, ...)
  }
  x
}

#' Resolve Classified
#'
#' Resolves classified.
#' A non-operation since classified already has an explicit guide.
#' Useful to make resolve() idempotent for 'dvec'.
#' @param x classified
#' @param ... ignored
#' @export
#' @keywords internal
#' @return classified
#' @family resolve
#' @family dvec
#' @examples
#' library(magrittr)
#' x <- as_dvec(1:3, guide = list(a = 1, b = 2, c = 3))
#' x %>% str
#' x %>% classified %>% str
#' x %>% explicit_guide %>% classified %>% str
#' x %>% resolve %>% str
#' # idempotent:
#' x %>% resolve %>% resolve %>% str

resolve.classified <- function(x, ...){
  return(x)
}

#' Resolve Data Frame
#' 
#' Resolves data.frame.
#' Coerces first using as_decorated().
#' 
#' @param x data.frame
#' @param ... ignored
#' @export
#' @keywords internal
#' @return decorated
#' @family resolve
#' @examples
#' head(resolve(Theoph))
resolve.data.frame <- function(x, ...){
  #resolve(as_decorated(x, ...), ...)
  # @ 1.0.3: above, first use of dots 
  # can pass anonymous args to decorate.list,
  # which apparently understands one of them
  # as 'meta' and issues an error
  resolve(as_decorated(x), ...)
}


