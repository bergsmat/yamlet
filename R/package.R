#' Yamlet Syntax
#'
#' The \pkg{yamlet} package supports manipulation of variable
#' metadata in yaml format.  The most important function
#' is \code{\link{decorate}}: it lets you 'decorate'
#' your data by attaching attributes coded using yamlet syntax.
#' Typically your data will be of class
#' 'data.frame', but it could be anything that is essentially
#' a named list.
#' 
#' Below is an overview of the yamlet syntax itself.  
#' For a quick start guide, see the 
#' \href{../doc/yamlet.html}{yamlet vignette}.
#' 
#' @section Definitions:
#'
#' The meaning of "metadata" depends on context.  Here we use it
#' to mean the attributes of variables in a collection, e.g. columns
#' of a data.frame.  The most common attributes include: (1) a descriptive
#' label for the variable itself and (2) a guide to the interpretation
#' of the variable. The guide typically consists of units for 
#' continuous variables, or a list (in preferred order) of 
#' possible values (levels) for a categorical variable. Optionally,
#' the levels may have descriptive labels.
#' 
#'
#' @section Syntax:
#'
#' Yamlet syntax is a subset of well-formed YAML.
#' Technically, it is a map of sequences.
#' It need not be complete: attributes
#' or their names may be missing. You could
#' store yamlet specifications in a file to be read in,
#' or embedded directly in an R script (more common).
#' 
#' In the simplest case, the data specification consists
#' of a list of column (item) names, followed by semicolons.
#' Perhaps you only have one column:
#'
#' \code{mpg:}
#'
#' or maybe several:
#'
#' \preformatted{
#' mpg:
#' cyl:
#' disp:
#' }
#'
#' If you know descriptive labels for your columns, provide them
#' (skip a space after the colon).
#'
#' \preformatted{
#' mpg: fuel economy
#' cyl: number of cylinders
#' disp: displacement
#' }
#'
#' If you know units, create a sequence with square brackets.
#'
#' \preformatted{
#' mpg: [ fuel economy, miles/gallon ]
#' cyl: number of cylinders
#' disp: [ displacement , in^3 ]
#' }
#'
#' If you are going to give units, you probably should give a
#' key first, since the first anonymous element is 'label'
#' by default, and the second is 'guide'.  (A guide can be
#' units for numeric variables, factor levels/labels for
#' categorical variables, or a format string for dates, times,
#' and datetimes.)  You could give just the units
#' but you would have to be specific:
#'
#' \code{mpg: [units: miles/gallon]}
#'
#' You can over-ride default keys by providing them in your data:
#'
#' \preformatted{
#' mpg: [units: miles/gallon]
#' _keys: [label, units]
#' }
#'
#' Notice that stored yamlet can be informationally defective
#' while syntactically correct. If you don't know an item
#' key at the time of data authoring, you can omit it.
#' Here, we know that 'race' can have a value of 2, but we're
#' not sure yet what that means:
#'
#' \code{race: [race, [white: 0, black: 1, 2, asian: 3 ]]}
#'
#' Or perhaps you know the key but not the value.
#' Below, we know that race may be 'other', but we're
#' not sure what recorded value will correspond to that:
#'
#' \code{race: [race, [white: 0, black: 1, asian: 2, ? other ]]}
#'
#' Notice that \code{race} is factor-like; the factor sequence
#' is nested within the attribute sequence. Here we repeat
#' the specification with explicit attribute labels to 
#' make the point clearer. Notice the two closing square brackets!
#'
#' \code{race: [label: race, guide: [white: 0, black: 1, asian: 2, ? other ]]}
#'
#' If you have a codelist of length one, you should still enclose it in brackets.
#' It looks a little strange, but it signals that this variable should
#' be considered factor-like: especially important for integer levels, which
#' could otherwise be treated as numeric.
#'
#' \code{sex: [Sex, [ M ]]}
#' 
#' If you have a variable with too many values to enumerate,
#' you can still signal that it is factor-like by using empty 
#' square brackets.  This tells the tools to accept all incoming
#' values and coerce to factor where appropriate:
#' 
#' \code{subjid: [ Subject Identifier, [] ]}
#'
#' Caution!  Remember to quote a literal value of yes, no, y, n, true false, 
#' on, off, or any of these capitalized, or any of these as all-caps. 
#' Otherwise they will be converted to TRUE or FALSE by the yaml parser.
#'
#' To get started using yamlet, see see the 
#' \href{../doc/yamlet.html}{yamlet vignette} mentioned above.
#'
#' @docType package
#' @name yamlet
"_PACKAGE"
