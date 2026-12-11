globalVariables(c('guide', '.'))

#' Coerce to Categorical
#' 
#' Coerce to categorical. 
#' Generic, with method \code{\link{as_categorical.decorated}}, which
#' coerces (elements of) 'decorated' to categorical.  See examples.
#' Briefly, a continuous variable with units (and a small set of existing values)
#' is converted to a factor-ready variable.
#' 
#' @export
#' @family as_categorical
#' @param x object passed to methods
#' @param ... passed to methods
#' @examples
#' 
#' # We load some packages.
#' 
#' library(magrittr)
#' library(tablet)
#' library(kableExtra)
#' library(yamlet)
#' library(dplyr)
#' library(tibble)
#' 
#' # We make some test data. 
#' 
#' x <- tribble(
#' ~SUBJID,  ~STUDY, ~STUDYC,   ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~DOSE, ~DV,
#' '101-01', 101,    'ABC-101', 45,   0,    70,  0,     1,     12,     NA,
#' '101-01', 101,    'ABC-101', 45,   0,    70,  1,     0,     12,      1,
#' '101-02', 101,    'ABC-101', 50,   1,    75,  0,     1,     1.2,    NA,
#' '101-02', 101,    'ABC-101', 50,   1,    75,  2,     0,     1.2,    10,
#' '201-01', 201,    'ABC-201', 55,   1,    80,  0,     1,     2.4,    NA,
#' '201-01', 201,    'ABC-201', 55,   1,    80,  4,     0,     2.4,     5,
#' '201-02', 201,    'ABC-201', 35,   0,    65,  0,     1,     6,      NA,
#' '201-02', 201,    'ABC-201', 35,   0,    65,  8,     0,     6,       3
#' )
#' # We decorate it.
#' 
#' x %<>% decorate('
#'
#' SUBJID: Subject Identifier
#' STUDY:  Study Identifier
#' STUDYC: Character Study Identifier
#' AGE:    [ Age, year ]
#' SEX:    [ Sex, [ Male: 1, Female: 0 ]]
#' WT:     [ Baseline Body Weight, kg ]
#' TIME:   [ Time Since First Dose, h ]
#' EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
#' DOSE:   [ Dose Amount, mg ]
#' DV:     [ Drug Concentration, ng/mL ]
#' 
#' ')
#'   
#' # Note that DOSE is continuous.
#' # Below, we summarize it as categorical.
#'   
#' x %>% 
#'   filter(EVID == 0) %>%
#'   as_categorical(DOSE) %>%
#'   resolve %>% 
#'   group_by(STUDYC) %>%
#'   select(STUDYC, DOSE, AGE, SEX, WT) %>%
#'   tablet %>% 
#'   as_kable %>%
#'   kable_classic
#'   


as_categorical <- function(x, ...) UseMethod('as_categorical')

#' Coerce decorated to Categorical
#' 
#' Coerces (elements of) 'decorated' to categorical.  See example(s).
#' Briefly, a continuous variable with units (and a small set of existing values)
#' is converted to a factor-ready variable.
#' 
#' @export
#' @keywords internal
#' @family as_categorical
#' @param x decorated
#' @param ... unquoted names of columns to be converted
#' @return decorated
#' @examples
#' example(as_categorical)
#'   
as_categorical.decorated <- function(x, ...)modify(x, ..., guide = .as_categorical(., guide))

# this does not work.
# .as_categorical <- function(x, guide)structure(names = paste(as.list(sort(unique(x)), guide)))
# this works, but requires %>%
# .as_categorical <-  \(x, guide)as.list(sort(unique(x)) %>% structure(names = paste(., guide))) # works
# re-write without pipe
.as_categorical <- function(x, guide){
  su <- sort(unique(x))
  st <- structure(su, names = paste(su, guide))
  sv <- as.list(st)
  sv
}

