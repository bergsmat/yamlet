#' Drop Unused Guide Elements
#'
#' Drops unused guide elements.
#' Generic, with methods \code{\link{drop_unused.dvec}}
#' and \code{\link{drop_unused.classified}}.
#'
#' @param x object
#' @param ... passed arguments
#' @export
#' @family drop_unused
#' @examples
#' library(tibble)
#' library(magrittr)
#' library(dplyr)
#' library(wrangle)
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
#' STUDYC: Study Identifier
#' AGE:    [ Age, year ]
#' SEX:    [ Sex, [ Male: 1, Female: 0 ]]
#' WT:     [ Baseline Body Weight, kg ]
#' TIME:   [ Time Since First Dose, h ]
#' EVID:   [ Event Type, [ Observation: 0, Dose: 1, Other: 2 ]]
#' AMT:    [ Dose Amount, mg ]
#' DV:     [ Drug Concentration, ng/mL ]
#' 
#' ')
#' 
#' x%$% EVID %>% attr('guide')
#' 
#' x%$% EVID %>% drop_unused %>% attr('guide')
#' 
#' x %>% drop_unused %>% decorations(EVID)
#' 
#' x %>% resolve %>% drop_unused %>% decorations(EVID)
#' 

drop_unused <- function(x, ...)UseMethod('drop_unused')


#' Drop Unused Guide Elements
#'
#' This default method returns its argument unmodified.
#' The goal is to support object types for which the
#' behavior is irrelevant or undefined.
#'
#' @param x object
#' @param ... ignored arguments
#' @export
#' @return same class as x
#' @keywords internal
#' @family drop_unused
drop_unused.default <- function(x, ...)x


#' Drop Unused Guide Elements for Classified
#'
#' Drops unused guide elements for 'classified'.
#'
#' @param x classified
#' @param ... passed to \code{\link{classified.classified}}
#' @export
#' @return same class as x
#' @keywords internal
#' @family drop_unused

drop_unused.classified <- function(x, ...){
  x <- classified(x, drop = TRUE, ...)
  x
}

#' Drop Unused Guide Elements for Decorated Vectors
#'
#' Drops unused guide elements for class 'dvec'.
#' Variables that resolve to 'classified' 
#' are passed to \code{\link{drop_unused.classified}}
#' and then to \code{\link{desolve}}.
#'
#' @param x dvec
#' @param ... passed to \code{\link{resolve}}, \code{\link{desolve}}, and \code{\link{classified}}  
#' @export
#' @return dvec
#' @keywords internal
#' @family drop_unused

drop_unused.dvec <- function(x, ...){
  y <- resolve(x,...)
  if(!inherits(y, 'classified')){
    return(x)
  }
  y <- drop_unused(y, ...)
  y <- desolve(y, ...)
  return(y)
}


#' Drop Unused Guide Elements for Decorated
#'
#' Drops unused guide elements for class 'decorated'.
#'
#' @param x decorated
#' @param ... indicated columns, or name-value pairs passed to other methods
#' @export
#' @return same class as x
#' @keywords internal
#' @family drop_unused
drop_unused.decorated <- function(x, ...){
  vars <- selected(x, ...)
  args <- named(x, ...)
  for(var in vars){
    x[[var]] <- do.call(
      drop_unused, 
      c(
        list(x = x[[var]]), 
        args
      )
    )
  }
  return(x)
}







