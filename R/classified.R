#' Create Classified Objects
#'
#' Creates a "classified" object.  
#' Generic, with method \code{\link{classified.default}}.
#' The default method creates a factor with a "codelist"
#' attribute that supports reversion to original values.
#' 
#' @param x object of dispatch
#' @param ... passed arguments
#' @export
#' @return typically "classified factor"
#' @family classified
#' @examples
#' 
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
#' # The decorations indicate that SEX is factor-like.
#' # At the moment, it is numeric (effectively integer).
#' # On resolve(), it becomes classified.
#' 
#' x %$% SEX %>% str
#' x %>% resolve %$% SEX %>% str
#' x %>% resolve %$% SEX %>% class
#' 
#' # Assuming one-to-one levels and labels, a classified factor
#' # can be reverted to original form.
#' 
#' x %>% resolve(SEX)
#' x %>% resolve(SEX) %>% desolve(SEX)
#'

classified <- function(x, ...)UseMethod('classified')

#' Create Classified from Factor
#' 
#' Creates classified from factor. Uses \code{\link{classified.default}},
#' but supplies existing levels by default.
#' 
#' @export
#' @keywords internal
#' @return 'classified' 'factor'
#' @param x see \code{\link{factor}}
#' @param levels passed to \code{\link{classified.default}}; defaults to \code{levels(x)}
#' @param labels passed to \code{\link{classified.default}}; must be same length as levels(after removing values in \code{exclude}) and must not contain duplicates
#' @param exclude see \code{\link{factor}}
#' @param ordered see \code{\link{factor}}
#' @param nmax see \code{\link{factor}}
#' @param token informative label for messages
#' @param ... ignored
#' @importFrom dplyr distinct
#' @family classified
#' @examples
#' a <- factor(c('c','b','a'))
#' levels(classified(a))
#' attr(classified(a), 'codelist')
classified.factor <- function(
    x = character(),
    levels,
    labels,
    exclude = NA,
    ordered = is.ordered(x),
    nmax = NA,
    token = character(0),
    ...
){
  stopifnot(is.character(token), length(token) <= 1)
  if(missing(levels)) levels <- match.fun('levels')(x)
  levels <- setdiff(levels, exclude)
  if(missing(labels)) labels <- levels
  stopifnot(identical(length(levels), length(labels)))
  if(any(duplicated(labels)))(stop(paste( collapse = ': ', c(token, 'duplicated labels not supported in this context'))))
  
  # @ 1.3.0 to support decorated factors (incl. resolve.factor())
  at <- attributes(x)
  at$class <- NULL
  at$levels <- NULL
  x <- type.convert(x, as.is = TRUE)
  attributes(x) <- at
  
  # if x has a codelist attribute, don't pass levels and labels)
  
  args <- list(x)
  if(!('codelist' %in% names(attributes(x)))){
    args <- c(args, list(levels = levels, labels = labels))
  }
  args <- c(args, list(exclude = exclude, ordered = ordered, nmax = nmax))
  args <- c(args, list(...))
  
  # y <- classified.default(
  #   x,
  #   levels = levels,
  #   labels = labels,
  #   exclude = exclude,
  #   ordered = ordered,
  #   nmax = NA,
  #   ...
  # )
  
  y <- do.call(classified.default, args)
  y
}

#' Create Classified by Default
#'
#' Creates a factor of subclass 'classified',
#' for which there are attribute-preserving methods.
#' In particular, classified has a codelist attribute
#' indicating the origin of its levels: it is
#' constructed from the codelist attribute of x
#' if available, or from 'levels' and 'labels'
#' by default. Unlike the case for \code{\link{factor}},
#' length of labels cannot be one (i.e., different from
#' length of levels).
#'
#' @export
#' @keywords internal
#' @return 'classified' 'factor'
#' @param x see \code{\link{factor}}
#' @param levels see \code{\link{factor}}
#' @param labels see \code{\link{factor}}, must have same length as levels
#' @param exclude see \code{\link{factor}}
#' @param ordered see \code{\link{factor}}
#' @param nmax see \code{\link{factor}}
#' @param token informative label for messages
#' @param ... ignored
#' @importFrom dplyr distinct
#' @family classified
#' @examples
#' 
#' # classified creates a factor with a corresponding codelist attribute
#' classified(c('a','b','c'))
#' 
#' # codelist 'remembers' the origins of levels
#' classified(c('a','b','c'), labels = c('A','B','C'))
#' 
#' # classified is 'reversible'
#' library(magrittr)
#' c('a','b','c') %>%
#'   classified(labels = c('A','B','C')) %>%
#'   unclassified


classified.default <- function(
  x = character(),
  levels,
  labels,
  exclude = NA,
  ordered = is.ordered(x),
  nmax = NA,
  token = character(0),
  ...
){
  cl <- attr(x,'codelist') # could be NULL
  # if we have a codelist, use it
  if(!is.null(cl)){
    attr(x,'codelist') <- NULL

    # before working with codelist, honor the exclude request
    bad <- sapply(cl, function(val)val %in% exclude)
    cl <- cl[!bad]
    # mimic non-NA exclude behavior:
    # @ 0.10.12, commenting next (nonsensical?)
    # if(length(exclude) == 0) cl <- c(cl, NA)

    # default levels and labels
    if(missing(levels)){
      levels <- unlist(cl)
    }
    if(missing(labels)){
      labels <- names(cl)
      if(is.null(labels))labels <- rep('', length(levels))
      labels[labels == ''] <- levels[labels == '']
    }
  }

  # if no codelist, set up default labels and levels
  if (missing(levels)) {
    y <- unique(x, nmax = nmax)
    ind <- order(y)
    levels <- unique(as.character(y)[ind])
    levels <- setdiff(levels, exclude)
  }
  if(missing(labels)){
    labels <- as.character(levels)
  }

  # at this point, levels and labels should have matching length
  # should be true using defaults
  if(length(levels) != length(labels))stop(
    paste(
      collapse = ': ',
      c(
        token,
        'classified requires labels and levels of the same length'
      )
    )
  )

  # under some circumstances, levels has names, which may be NA
  # then data.frame inherits NA rownames which is an error.
  names(levels) <- NULL
  names(labels) <- NULL
  codes <- data.frame(levels = levels, labels = labels)
  if(any(duplicated(codes))){
    duplicated <- anyDuplicated(codes)
    msg <- paste0(
      'dropping duplicated levels, e.g.: ', 
      codes$levels[[duplicated]], 
      ' (', 
      codes$labels[[duplicated]],
       ')'      
    )
    msg <- paste(collapse = ': ', c(token, msg))
    warning(msg)
    codes <- unique(codes)
  }
  
  if(any(duplicated(codes$levels))){
    duplicated <- anyDuplicated(codes$levels)
    msg <- paste0(
      'level(s) cross-labelled, e.g.: ', 
      codes$levels[[duplicated]], 
      ': ', 
      paste(
        collapse = ', ', 
        codes$labels[codes$levels == codes$levels[[duplicated]]]
      )
    )
    msg <- paste(collapse = ': ', token, msg)
    warning(msg)
  }
  if(any(duplicated(codes$labels))){
    duplicated <- anyDuplicated(codes$labels)
    msg <- paste0(
      'levels like-labelled, e.g.: ', 
      paste(collapse = ', ', codes$levels[codes$labels == codes$labels[[duplicated]]]), 
      ': ', 
      codes$labels[[duplicated]]
    )
    msg <- paste(collapse = ': ', token, msg)
    warning(msg)
  }
  
  # having dropped any duplicates, we unpack codes
  labels <- codes$labels
  levels <- codes$levels
  
  # in every case, make a good codelist
  codelist <- as.list(labels)
  names(codelist) <- levels

  # simplify codelist if possible
  if(identical(paste(names(codelist)), paste(unlist(codelist)))) {
    names(codelist) <- NULL
    # codelist <- unlist(codelist) # @v0.8.9 for consistency with other methods
  }


  # call factor()
  z <- factor(
    x = x,
    levels = levels,
    labels = labels,
    exclude = exclude, # but exclusions will have already occurred
    ordered = ordered,
    nmax = nmax
  )

  # enforce attributes
  nms <- names(attributes(x))
  nms <- setdiff(nms, c('class','levels'))
  for(nm in nms){
    attr(z, nm) <- attr(x, nm)
  }
  attr(z, 'codelist') <- codelist

  # enforce class
  class(z) <- union('classified', class(z))

  # return
  z
}

# Coerce to Classified
#
# Coerce something to classified.
# Generic, with method for factor.
# Deprecated.  Prefer classified().
#
# @param x object
# @param ... passed arguments
# @export
# @keywords internal
# @family classified
# @return see methods
# @examples
# example(as_classified.factor)
# as_classified <- function(x, ...)UseMethod('as_classified')

# Coerce Factor to Classified
#
# Coerce factor to classified.
# Creates a factor that retains attributes during subsetting.
# Deprecated.  Prefer classified().
#
# @param x factor
# @param ... ignored arguments
# @export
# @keywords internal
# @family classified
# @return class 'classified' 'factor'
# @examples
# class(as_classified(factor(letters)))
# as_classified.factor <- function(x, ...){
#   class(x) <- union('classified', class(x))
#   x
# }


# http://adv-r.had.co.nz/S3.html
# When implementing a vector class, you should implement these methods:
#length, [, [<-, [[, [[<-, c.


#' Subset Classified
#'
#' Subsets classified factor, retaining attributes.
#' @param x classified factor
#' @param ... passed to next method
#' @export
#' @keywords internal
#' @family classified
#' @return class 'classified' 'factor'
#' @examples
#' a <- classified(letters[1:3])
#' attr(a, 'label') <- 'foo'
#' a <- a[1:3]
#' attributes(a)

`[.classified` <- function(x, ...){
  y <- NextMethod()
  # contrasts and levels will have been handled
  nms <- names(attributes(x))
  nms <- setdiff(nms, c('contrasts','levels'))
  for(nm in nms){
    attr(y, nm) <- attr(x, nm)
  }
  y
}

#' Element-select Classified
#'
#' Selects element of classified factor, retaining attributes.
#' @param x classified factor
#' @param ... passed to next method
#' @export
#' @keywords internal
#' @family classified
#' @return class 'classified' 'factor'
#' @examples
#' a <- classified(letters[1:3])
#' attr(a, 'label') <- 'foo'
#' a <- a[[2]]
#' attributes(a)

`[[.classified` <- function(x, ...){
  y <- NextMethod()
  # contrasts and levels will have been handled
  nms <- names(attributes(x))
  nms <- setdiff(nms, c('contrasts','levels'))
  for(nm in nms){
    attr(y, nm) <- attr(x, nm)
  }
  y
}

#' Assign Subset of Classified
#'
#' Assigns subset of classified factor, retaining attributes.
#' @param x classified factor
#' @param ... passed to next method
#' @export
#' @keywords internal
#' @family classified
#' @return class 'classified' 'factor'
#' @examples
#' a <- classified(letters[1:3])
#' a[2:3] <- 'a'
#' str(a)
#' class(a)

`[<-.classified` <- function(x, ..., value){
  y <- NextMethod()
  # class and levels will have been handled
  nms <- names(attributes(x))
  nms <- setdiff(nms, c('levels')) # implicitly restore class
  for(nm in nms){
    attr(y, nm) <- attr(x, nm)
  }
  y
}
#' Assign Element of Classified
#'
#' Assigns element of classified factor, retaining attributes.
#' @param x classified factor
#' @param ... passed to next method
#' @export
#' @keywords internal
#' @family classified
#' @return class 'classified' 'factor'
#' @examples
#' a <- classified(letters[1:3])
#' a[[3]] <- 'a'
#' str(a)
#' class(a)

`[[<-.classified` <- function(x, ..., value){
  y <- NextMethod()
  # class and levels will have been handled
  nms <- names(attributes(x))
  nms <- setdiff(nms, c('levels')) # implicitly restore class
  for(nm in nms){
    attr(y, nm) <- attr(x, nm)
  }
  y
}
#' Combine Classified
#'
#' Combines classified factor, retaining attributes.
#' Attributes other than levels and codelist are taken
#' from the first argument if \code{reconcile_attributes} is FALSE;
#' otherwise remaining attributes are reconciled (default as of 1.3.1).
#' Attribute 'levels' is
#' supplied by next method.  Attribute 'codelist'
#' is the combined codelists in sequence of
#' all (dots) arguments, after silently removing
#' exact duplicates. If any names are duplicated,
#' the entire codelist is replaced by the effective levels,
#' with optional warning.
#'
#' @param ... passed to next method
#' @param recursive passed to unlist() internally
#' @param warn_conflicted logical: warn if any duplicated codelist names?
#' @param reconcile_attributes logical: reconcile attribute lists (other than levels and attributes) if TRUE (default as of 1.3.1); else take attributes from first argument (former behavior)
#' @export
#' @keywords internal
#' @family classified
#' @return class 'classified' 'factor'
#' @examples
#' a <- classified(letters[1:3])
#' b <- classified(letters[3:5])
#' c <- c(a,b)
#' c
#' class(c)
#'

`c.classified` <- function( 
    ..., 
    recursive = TRUE, 
    warn_conflicted = getOption('yamlet_warn_conflicted', FALSE),
    reconcile_attributes = getOption('yamlet_reconcile_attributes', TRUE)
){
  c_factor <- function (..., recursive = TRUE) { # i.e. c.factor() from R 4.1.0
    x <- list(...)
    y <- unlist(x, recursive = recursive)
    if (
      inherits(y, "factor") &&
      all(vapply(x, inherits, NA, "ordered")) &&
      (length(unique(lapply(x, levels))) == 1L)
    ) class(y) <- c("ordered", "factor")
    y
  }
  # y <- NextMethod() # not back-compatible before R 4.1.0
  y <- c_factor(..., recursive = recursive)
  # class and levels will have been handled
  
  # assign secondary attributes
  all <- list(...)
  atr <- all # copy for reconciling attributes
  
  if(!reconcile_attributes){
    x <- all[[1]]
    nms <- names(attributes(x))
    nms <- setdiff(nms, c('levels')) # implicitly restore class
    for(nm in nms){
      attr(y, nm) <- attr(x, nm)
    }
  } else { # new behavior in 1.3.1
    atr <- lapply(atr, `attr<-`, "levels", NULL)   # handled later
    atr <- lapply(atr, `attr<-`, "codelist", NULL) # handled later
    atr <- lapply(atr, `attr<-`, "class", NULL)    # handled later
    rec <- reconcile(atr)
    for(nm in names(rec)){
      attr(y, nm) <- rec[[nm]]
    }
  }
  # combine levels
  codelist <- list()
  for(i in 1:length(all)){
    codelist <- c(codelist, attr(all[[i]], 'codelist'))
  }
  # explicit names
  if(is.null(names(codelist)))names(codelist) <- unlist(codelist)

  # codelist names can be be NA but not blank
  names(codelist)[which(names(codelist) == '')] <- unlist(codelist)[which(names(codelist) == '')]
  codelist <- codelist[!duplicated(codelist)] # silently remove exact dups
  if(any(duplicated(names(codelist)))){
    if(warn_conflicted)warning('conflicting codelist specifications')
    lev <- levels(y)
  # codelist <- codelist[!duplicated(names(codelist))]
    codelist <- structure(as.list(lev, names = lev)) # @ 1.1.1
   }
  
  #if(all(names(codelist) == unlist(codelist))){
  if(identical(names(codelist), as.character(unlist(codelist)))){
    names(codelist) <- NULL
    codelist <- unlist(codelist)
  }
  attr(y,'codelist') <- codelist
  y
}

#' Classify Data Frame
#'
#' Coerces items in data.frame with codelist attribute to 'classified':
#' a factor with a codelist attribute.
#'
#' @param x data.frame
#' @param ... passed to \code{\link[dplyr]{select}} to limit column scope
#; also passed to \code{\link{classified.default}} to modify behavior
#' @param exclude see \code{\link{factor}}
#' @param ordered see \code{\link{factor}}
#' @param nmax see \code{\link{factor}}
#' @export
#' @keywords internal
#' @return data.frame
#' @family classified
#' @examples
#' library(magrittr)
#' file <- system.file(package = 'yamlet', 'extdata','quinidine.csv')
#' x <- decorate(file)
#' x %>% explicit_guide %>% decorations(Age, Race, Heart:glyco)
#' x %>% explicit_guide %>% classified %>% decorations(Age, Race, Heart:glyco)
#' x %>% explicit_guide %>% classified(Heart:glyco) %>% decorations(Age, Race, Heart:glyco)

classified.data.frame <- function(
    x,
    ...,
    exclude = NA,
    ordered = is.ordered(x),
    nmax = NA
){
  my_class <- class(x)
  for(nm in selected(x,...)){
    if('codelist' %in% names(attributes(x[[nm]]))){
      # grouped_df can drop subclass!
      x[[nm]] <- classified(
        x[[nm]],
        exclude = exclude,
        ordered = ordered,
        nmax = nmax,
        token = nm
      )
    }
  }
  class(x) <- my_class
  x
}
#' Classify Decorated Vector
#'
#' Coerces dvec to 'classified':
#' a factor with a codelist attribute.
#' Results may differ if explicit_guide()
#' is called first.
#'
#' @param x dvec
#' @param ... un-named arguments ignored.  Named arguments passed to \code{\link{classified.default}} to modify behavior
#' @param exclude see \code{\link{factor}}
#' @param ordered see \code{\link{factor}}
#' @param nmax see \code{\link{factor}}
#' @param token informative label for messages
#' @export
#' @keywords internal
#' @return classified
#' @family classified
#' @family dvec
#' @examples
#' library(magrittr)
#' x <- as_dvec(1:3)
#' attr(x, 'guide') <- list(a = 1, b = 2, c = 3)
#' x %>% str
#' x %>% classified %>% str
#' x %>% explicit_guide %>% classified %>% str

classified.dvec <- function(
    x,
    ...,
    exclude = NA,
    ordered = is.ordered(x),
    nmax = NA,
    token = character(0)
){
  y <- unclass(x)
  y <- classified(
    y,
    exclude = exclude,
    ordered = ordered,
    nmax = nmax,
    token = token,
    ...
  )
  y
}

#' Coerce Classified to Integer
#'
#' Coerces classified to integer.
#' Result is like \code{as.integer(as.numeric(x)) + offset}
#' but has a guide attribute: a list of integers 
#' whose names are the original levels of x.
#' If you need a simple integer, consider coercing first to numeric.
#'
#' @param x classified, see \code{\link{classified}}
#' @param offset an integer value to add to intermediate result
#' @param ... passed to \code{\link{desolve}}
#' @param persistence whether to return 'dvec' (is.integer(): TRUE) or just integer.
# @param exclude_attr discard these when preserving attributes of x in result
#' @export
#' @family classified
#' @return integer (possibly of class dvec)
#' @keywords internal
#' @examples
#' library(magrittr)
#' 
#' # create factor with codelist attribute
#' classified(c('knife','fork','spoon'))
#' 
#' # give back a simple numeric
#' classified(c('knife','fork','spoon')) %>% as.numeric
#' 
#' # intentionally preserve levels as 'guide' attribute
#' classified(c('knife','fork','spoon')) %>% as.integer
#' 
#' # implement offset
#' classified(c('knife','fork','spoon')) %>% as.integer(-1)
#' 
#' # globally defeat the 'persistence' paradigm
#' options(yamlet_persistence = FALSE)
#' c('knife','fork','spoon') %>% 
#'   classified %>%
#'   as.integer %>% 
#'   class # integer
#'   
#' # remove option to restore default persistence paradigm
#' options(yamlet_persistence = NULL)
#' c('knife','fork','spoon') %>% 
#'   classified %>%
#'   as.integer %>% 
#'   class # dvec
#'   
#' # locally defeat persistence paradigm
#' c('knife','fork','spoon') %>% 
#'   classified %>%
#'   as.integer(persistence = FALSE) %>% 
#'   class # integer
#'   
#'
as.integer.classified <- function(
    x, 
    offset = 0L, 
    ..., 
    persistence = getOption('yamlet_persistence', TRUE) #,
    #exclude_attr = getOption("yamlet_as.integer_exclude_attr", c("class", "levels", "codelist"))
  ){
  stopifnot(
    length(offset) == 1,
    !is.na(offset),
    as.integer(offset) == offset
  )
  offset <- as.integer(offset)
  
  # note: levels(x) should be same as unlist(attr(x, 'codelist'))
  
  # y <- as.numeric(x, ...)
  # y <- as.integer(y, ...) # explicitly casting to int as of 0.9.0
  # y <- y + offset
  # z <- mimic(x, y, ...) # drops levels!
  
  # x has a codelist and seq gives integer
  vals <- seq_along(attr(x, 'codelist')) 
  vals <- vals + offset
  names(attr(x, 'codelist')) <- vals

  r <- desolve(x, persistence = TRUE, ...) # gives guide instead of codelist at 0.9.0
  
  # at this point, r should be dvec
  # passing persistence to desolve fails because there is no 
  # vector method for implicit_guide (only a data.frame method)
  if(!persistence) {
    r <- unclass(r)
  }
  r
}

#' Convert Levels to Integer Codes
#'
#' Converts levels to integer codes.
#' Generic, with method \code{\link{codify.default}}.
#' Character, factor, and classified variables
#' are replaced with integers (optionally with an offset)
#' while documenting decodes in a codelist.
#' codify() supplies codes for decodes; 
#' see also \code{\link{mimic}}, which supplies
#' decodes for codes.
#' 
#' @param x object
#' @param ... passed arguments
#' @export
#' @return typically integer
#' @family codify
#' @examples
#' 
#' library(tibble)
#' library(magrittr)
#' 
#' # We create some sample data.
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
#' # We create a simple integer representation for SUBJID, 
#' # offset by 1000.
#' 
#' x$SUBJID %<>% codify(1000)
#' x
#' x %>% decorations(SUBJID)
#' 
#'
codify <- function(x, ...)UseMethod('codify')

#' Convert to Codes
#'
#' Reduces x to integer codes with appropriate decorations.
#' Result is like \code{as.integer(as.numeric(x)) + offset}
#' but has a guide attribute: a list of integers 
#' whose names are the original levels of x.
#' A wrapper for \code{as.integer(classified(x)}.
#'
#' @param x anything for which there is a 'classified' method; see \code{\link{classified}}
#' @param offset an integer value to add to intermediate result
#' @param ... passed to \code{\link{classified}}; for relevance, see \code{\link{classified.default}}
#  no point in passing ... to desolve, because as.integer() doesn't work
#  on list-like objects, and desolve only uses unnamed dots args to select columns.
#' @param persistence whether to return 'dvec' (is.integer(): TRUE) or just integer.
#' @export
#' @keywords internal
#' @family codify
#' @return integer (possibly of class dvec)
#' @examples
#' library(magrittr)
#' 
#' # convert to decorated integer
#' c('knife','fork','spoon') %>% codify
#' 
#' # implement offset
#' c('knife','fork','spoon') %>% codify(-1)
#' 
#' # globally defeat the 'persistence' paradigm
#' options(yamlet_persistence = FALSE)
#' c('knife','fork','spoon') %>% 
#'   codify %>% 
#'   class # integer
#'   
#' # remove option to restore default persistence paradigm
#' options(yamlet_persistence = NULL)
#' c('knife','fork','spoon') %>% 
#'   codify %>%
#'   class # dvec
#'   
#' # locally defeat persistence paradigm
#' c('knife','fork','spoon') %>% 
#'   codify(persistence = FALSE) %>% 
#'   class # integer
#'   
#' # pass levels
#' c('knife','fork','spoon') %>%
#'   codify(levels = c('spoon', 'knife', 'fork'))
#' 

codify.default <- function(
    x, 
    offset = 0L, 
    ..., 
    persistence = getOption('yamlet_persistence', TRUE)
){
  y <- as.integer(
    classified(x, ...), 
    offset = offset, 
    ..., 
    persistence = persistence
  )
  return(y)
}

#' Create Classified from Classified
#'
#' See \code{\link{classified.default}}.
#' Formerly (version 0.10.10), calling classified() on a
#' classified object was a non-operation.
#' Currently we call factor(x, ...) and then 
#' try to reconcile the codelist attribute with resulting 
#' levels.
#' 
#' By default classified is idempotent, such that classified(classified(x)) is
#' the same as classified(x).  In contrast, factor(factor(x)) will drop unused
#' levels (not shown). To drop unused levels, use classified(classified(x), drop = TRUE).
#'
#' @export
#' @keywords internal
#' @return 'classified' 'factor'
#' @param x classified
#' @param levels passed to \code{\link{factor}}; defaults to \code{levels(x)}
#' @param labels passed to \code{\link{factor}}; must be same length as levels(after removing values in \code{exclude} and unused levels if \code{drop} is TRUE) and must not contain duplicates
#' @param exclude passed to \code{\link{factor}}
#' @param ordered passed to \code{\link{factor}}
#' @param nmax passed to \code{\link{factor}}
#' @param drop whether to drop unused levels
#' @param ... ignored
#' @keywords internal
#' @family classified
#' @examples
#' 
#' a <- 4:6
#' attr(a, 'codelist') <- list(d = 4, e = 5, f = 6, g = 7)
#' b <- classified(a)
#' a
#' b
#' class(b)
#' classified(b)
#' identical(b, classified(b))

classified.classified <- function(
    x, 
    levels,
    labels,
    exclude = NULL,
    ordered = is.ordered(x),
    nmax = NA,
    drop = FALSE,
    ...
){
  if(missing(levels)) levels <- match.fun('levels')(x)
  levels <- setdiff(levels, exclude)
  if(drop) levels <- levels[levels %in% x]
  if(missing(labels)) labels <- levels
  stopifnot(identical(length(levels), length(labels)))
  if(any(duplicated(labels)))(stop('duplicated labels not supported in this context'))
  codelist <- attr(x, 'codelist')
  nms <- names(codelist) # from (character)
  vals <- as.character(unlist(codelist)) # to (coerced to character)
  stopifnot(identical(levels(x), vals)) # continuity check: should always be true
  
  y <- factor(
    x, 
    levels = levels,
    labels = labels,
    exclude = exclude,
    ordered = ordered,
    nmax = nmax
  )
  
  # now we rebuild the codelist
  # nms is the original form and order
  # levels(y) is the current from and order
  # we need a codelist with levels(y) but names from nms
  # i.e., we need to (re) map names to the current levels
  # the current levels though derive from the provided labels
  # current level order should prevail,
  # labels should be traced to provided levels,
  # and thence to provided (codelist) vals,
  # and thence to provided (codelist) nms
  
  codelist <- as.list(type.convert(levels(y), as.is = TRUE))
  # what provided values of 'levels' match existing values of 'levels', 
  # which are taken from provided 'labels'?
  was <- levels[match(levels(y), labels)]
  # now we have each former level for existing levels(y)
  # in an order corresponding to levels(y)
  # Those former levels were necessarily among the vals of former codelist.
  # we recover the meanings from nms
  meant <- nms[match(was, vals)]
  # now we know what these levels meant originally.  Possibly nothing.  Possibly NA.
  names(codelist) <- meant
  
  # all this manipulation could introduce multiple NA as codelist names.
  # in fact, codelist names should never be duplicated.
  if(any(duplicated(meant))){
    example <- meant[duplicated(meant)][[1]]
    warning('codelist names should not contain duplicates, e.g. ', example)
  }
  # enforce attributes
  nms <- names(attributes(x))
  nms <- setdiff(nms, c('class','levels','codelist','guide'))
  for(nm in nms){
    attr(y, nm) <- attr(x, nm)
  }
  
  attr(y, 'codelist') <- codelist
  class(y) <- union('classified', class(y))
  y
}

# Abbreviate Classified
# 
# Abbreviated class name for 'classified'.
# 
# @export
# @importFrom vctrs vec_ptype_abbr
# @method vec_ptype_abbr classified
# @return character
# @keywords internal
# @param x classified
# @param ... ignored
# @examples
# cat(vec_ptype_abbr(classified(0)))
# vec_ptype_abbr.classified <- function(x, ...) {
#   "clsfd"
# }

#' @importFrom pillar type_sum
#' @export
pillar::type_sum

#' Summarize Type of Classified
#' 
#' Summarizes type of classified.
#' 
#' @param x classified
#' @importFrom pillar type_sum
#' @export
#' @keywords internal
#' @method type_sum classified
#' @examples 
#' type_sum(classified(0))
type_sum.classified <- function(x){
  'clfac'
}
