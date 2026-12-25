#' @include families.R
NULL

#' @title Access the parameters of a param object
#' @name param-access
#' @aliases $,processParam-method $<-,processParam-method [,processParam,missing,missing,missing-method [<-,processParam,missing,missing,list-method $,analyzeParam-method $<-,analyzeParam-method [,analyzeParam,missing,missing,missing-method [<-,analyzeParam,missing,missing,list-method $,filterParam-method $<-,filterParam-method [,filterParam,missing,missing,missing-method [<-,filterParam,missing,missing,list-method $,reduceParam-method $<-,reduceParam-method [,reduceParam,missing,missing,missing-method [<-,reduceParam,missing,missing,list-method $,networkParam-method $<-,networkParam-method [,networkParam,missing,missing,missing-method [<-,networkParam,missing,missing,list-method $,spatialDomainParam-method $<-,spatialDomainParam-method [,spatialDomainParam,missing,missing,missing-method [<-,spatialDomainParam,missing,missing,list-method
#' @description
#' Every param family keeps its parameters in a `param` list. `x$name` reads
#' one and `x$name <- value` sets it, revalidating the object. `x[]` reads
#' the whole list and `x[] <- value` replaces it. Engines inherit these from
#' their family.
#' @param x a param object of any family (the usage shows `processParam`;
#'   every family has the same methods)
#' @param name a parameter name
#' @param value the value to set
#' @param i,j not used
#' @usage
#' \S4method{$}{processParam}(x, name)
#'
#' \S4method{$}{processParam}(x, name) <- value
#'
#' \S4method{[}{processParam,missing,missing,missing}(x, i, j)
#'
#' \S4method{[}{processParam,missing,missing,list}(x, i, j) <- value
#' @returns `$` and `[` return the parameter (or list); the replacement forms
#'   return the updated param object
NULL

# Each family carries its own accessors (no shared parent), so that the
# families stay independent classes an engine package can extend alone
.param_get <- function(x, name) x@param[[name]]
.param_set <- function(x, name, value) {
    x@param[[name]] <- value
    initialize(x)
}
.param_names <- function(x, pattern) names(x@param)

#' @exportMethod $ $<-
setMethod("$", "processParam", .param_get)
setMethod("$<-", "processParam", .param_set)
setMethod("$", "analyzeParam", .param_get)
setMethod("$<-", "analyzeParam", .param_set)
setMethod("$", "filterParam", .param_get)
setMethod("$<-", "filterParam", .param_set)
setMethod("$", "reduceParam", .param_get)
setMethod("$<-", "reduceParam", .param_set)
setMethod("$", "networkParam", .param_get)
setMethod("$<-", "networkParam", .param_set)
setMethod("$", "spatialDomainParam", .param_get)
setMethod("$<-", "spatialDomainParam", .param_set)

#' @export
.DollarNames.processParam <- .param_names
#' @export
.DollarNames.analyzeParam <- .param_names
#' @export
.DollarNames.filterParam <- .param_names
#' @export
.DollarNames.reduceParam <- .param_names
#' @export
.DollarNames.networkParam <- .param_names
#' @export
.DollarNames.spatialDomainParam <- .param_names

#' @exportMethod [ [<-
NULL

.param_all <- function(x, i, j) x@param
.param_replace_all <- function(x, i, j, value) {
    x@param <- value
    initialize(x)
}

setMethod("[",
    signature(x = "processParam", i = "missing", j = "missing",
        drop = "missing"),
    .param_all)
setMethod("[<-",
    signature(x = "processParam", i = "missing", j = "missing",
        value = "list"),
    .param_replace_all)
setMethod("[",
    signature(x = "analyzeParam", i = "missing", j = "missing",
        drop = "missing"),
    .param_all)
setMethod("[<-",
    signature(x = "analyzeParam", i = "missing", j = "missing",
        value = "list"),
    .param_replace_all)
setMethod("[",
    signature(x = "filterParam", i = "missing", j = "missing",
        drop = "missing"),
    .param_all)
setMethod("[<-",
    signature(x = "filterParam", i = "missing", j = "missing",
        value = "list"),
    .param_replace_all)
setMethod("[",
    signature(x = "reduceParam", i = "missing", j = "missing",
        drop = "missing"),
    .param_all)
setMethod("[<-",
    signature(x = "reduceParam", i = "missing", j = "missing",
        value = "list"),
    .param_replace_all)
setMethod("[",
    signature(x = "networkParam", i = "missing", j = "missing",
        drop = "missing"),
    .param_all)
setMethod("[<-",
    signature(x = "networkParam", i = "missing", j = "missing",
        value = "list"),
    .param_replace_all)
setMethod("[",
    signature(x = "spatialDomainParam", i = "missing", j = "missing",
        drop = "missing"),
    .param_all)
setMethod("[<-",
    signature(x = "spatialDomainParam", i = "missing", j = "missing",
        value = "list"),
    .param_replace_all)
