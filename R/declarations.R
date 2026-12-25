#' @include families.R
NULL

# Param declarations ####
# A package makes an engine findable with a paramInfo() method for its class.
# Declarations live in the generic's method tables, so the set is always that
# of the loaded namespaces: nothing to register, prune or keep in step. Only
# what S4 cannot tell is declared; the verb and package are looked up.

# The base families, with the verb their engines are methods of
.family_verbs <- c(processParam = "processData", filterParam = "filterData",
    reduceParam = "reduceData", spatialDomainParam = "clusterData",
    analyzeParam = "analyzeData", networkParam = "createNetwork")

#' @title Declare a param class
#' @name paramInfo
#' @description
#' A package makes an engine findable by tools (and by family constructors
#' such as `pcaParam(method =)`) with a `paramInfo()` method for its param
#' class that returns [declareParam()]:
#'
#' ```r
#' setMethod("paramInfo", "gramEigenPcaParam", function(x, ...) declareParam(
#'     method = "gram_eigen", label = "Gram eigen (two passes)",
#'     description = "Two passes over the store; for expression on disk."))
#' ```
#'
#' Declarations are read from the method tables of the loaded packages, so
#' they appear and disappear with them. Only a class's own method counts: a
#' subclass does not inherit its parent's declaration. See
#' [paramDeclarations()] to list them and [validateParam()] to check one.
#' @param x an empty object of the declared class, `new(<class>)`
#' @param ... not used
#' @returns a `paramDeclaration`, from [declareParam()]
#' @export
setGeneric("paramInfo", function(x, ...) standardGeneric("paramInfo"))

#' @title What a param declaration holds
#' @name declareParam
#' @description The value of a [paramInfo()] method.
#' @param method its name under the family's selector, such as
#'   `"gram_eigen"` for `pcaParam(method = "gram_eigen")`
#' @param label a short name for menus
#' @param description one or two sentences on what it does and when to use it
#' @param constructor the name of the exported function that makes the
#'   class, in the declaring package. `NULL` (default) is the class name.
#' @param spec optional list describing the parameters beyond what the
#'   constructor shows; `spec$required` names constructor arguments that have
#'   no default, `spec$derived` entries of the `param` list computed from the
#'   arguments rather than set by one
#' @returns a `paramDeclaration` list
#' @export
declareParam <- function(method, label = method, description = "",
    constructor = NULL, spec = NULL) {
    site <- "[declareParam]"
    one <- function(v) is.character(v) && length(v) == 1L && !is.na(v)
    if (!one(method) || !grepl("^[A-Za-z][A-Za-z0-9_.-]*$", method)) {
        stop(site, " `method` must be one name, such as \"gram_eigen\"",
            call. = FALSE)
    }
    if (!one(label)) stop(site, " `label` must be one string", call. = FALSE)
    if (!one(description)) {
        stop(site, " `description` must be one string", call. = FALSE)
    }
    if (!is.null(constructor) && !one(constructor)) {
        stop(site, " `constructor` must be one function name", call. = FALSE)
    }
    if (!is.null(spec) && !is.list(spec)) {
        stop(site, " `spec` must be a list", call. = FALSE)
    }
    structure(list(method = method, label = label, description = description,
        constructor = constructor, spec = spec), class = "paramDeclaration")
}

#' @title Make a param object from its constructor's arguments
#' @name newParam
#' @description Called at the end of a param constructor: makes an object of
#' `class` whose `param` list holds every argument of the constructor, as it
#' stands when `newParam()` runs (after `match.arg()` and other checks), plus
#' the constructor's `...`. Arguments in `...` here replace or add entries,
#' for values that are coerced first. `NULL` values are left out, and so are
#' arguments without a default that were not given.
#'
#' ```r
#' nnsvgParam <- function(n_neighbors = 10L, order = c("AMMD", "Sum_coords")) {
#'     order <- match.arg(order)
#'     newParam("nnsvgParam", n_neighbors = as.integer(n_neighbors))
#' }
#' ```
#' @param class name of the param class, extending a param family
#' @param ... named entries that replace or add to the arguments taken
#' @returns an object of `class`
#' @export
newParam <- function(class, ...) {
    site <- "[newParam]"
    if (is.na(.param_verb(class))) {
        stop(site, " '", class, "' extends no param family (",
            paste(names(.family_verbs), collapse = ", "), ")", call. = FALSE)
    }
    given <- list(...)
    unnamed <- function(l) is.null(names(l)) || any(!nzchar(names(l)))
    if (length(given) && unnamed(given)) {
        stop(site, " entries in `...` must be named", call. = FALSE)
    }
    p <- list()
    if (sys.parent() > 0L) {
        env <- parent.frame()
        f <- formals(sys.function(sys.parent()))
        for (a in setdiff(names(f), "...")) {
            # an argument with no default that was not given has no value
            no_value <- identical(f[[a]], quote(expr = )) &&
                eval(call("missing", as.name(a)), env)
            if (!no_value) p[a] <- list(get(a, envir = env))
        }
        if ("..." %in% names(f)) {
            dots <- eval(quote(list(...)), env)
            if (length(dots) && unnamed(dots)) {
                stop(site, " the constructor's `...` must be named",
                    call. = FALSE)
            }
            p[names(dots)] <- dots
        }
    }
    p[names(given)] <- given
    p <- p[!vapply(p, is.null, logical(1L))]
    methods::new(class, param = p)
}

#' @title List the declared param classes
#' @name paramDeclarations
#' @description The param classes of the loaded packages that declare
#' themselves with [paramInfo()]. Declarations of packages that are installed
#' but not loaded are listed by [availableParams()].
#' @param family optional class name: only classes extending it, such as
#'   `"reduceParam"` or a family within one (`"pcaParam"`)
#' @returns a `data.frame` with one row per declared class: `class`,
#'   `package`, `verb`, `method`, `label`, `description` and `constructor`
#' @export
paramDeclarations <- function(family = NULL) {
    sigs <- methods::findMethodSignatures("paramInfo")
    classes <- unique(as.character(sigs))
    rows <- lapply(classes, function(cl) {
        if (!methods::isClass(cl) || methods::isVirtualClass(cl)) return(NULL)
        if (!is.null(family) && !methods::extends(cl, family)) return(NULL)
        d <- .param_declaration(cl)
        if (is.null(d)) return(NULL)
        data.frame(class = cl, package = methods::getClass(cl)@package,
            verb = .param_verb(cl), method = d$method, label = d$label,
            description = d$description, constructor = d$constructor %||% cl)
    })
    rows <- Filter(Negate(is.null), rows)
    if (!length(rows)) {
        return(data.frame(class = character(), package = character(),
            verb = character(), method = character(), label = character(),
            description = character(), constructor = character()))
    }
    out <- do.call(rbind, rows)
    out[order(out$verb, out$package, out$method), , drop = FALSE]
}

#' @title Make a param by its family and method name
#' @name paramFrom
#' @description What a family constructor's `method =` selector calls: finds
#' the declared class of `family` named `method` and calls its constructor.
#' A method name declared by more than one package is an error unless it is
#' given as `"<package>::<method>"`, or one of them is `prefer`, the package
#' of the family constructor calling it: loading another package never
#' changes what an existing call makes.
#' @param family class name of the family, such as `"pcaParam"`
#' @param method the declared method name, or `"<package>::<method>"`
#' @param ... passed to the constructor
#' @param prefer optional package whose declaration wins a shared name
#' @returns a param object
#' @export
paramFrom <- function(family, method, ..., prefer = NULL) {
    site <- "[paramFrom]"
    pkg <- NULL
    if (grepl("::", method, fixed = TRUE)) {
        parts <- strsplit(method, "::", fixed = TRUE)[[1L]]
        pkg <- parts[[1L]]
        method <- parts[[2L]]
    }
    d <- paramDeclarations(family)
    hit <- d[d$method == method, , drop = FALSE]
    if (!is.null(pkg)) hit <- hit[hit$package == pkg, , drop = FALSE]
    if (nrow(hit) > 1L && !is.null(prefer) && prefer %in% hit$package) {
        hit <- hit[hit$package == prefer, , drop = FALSE]
    }
    if (!nrow(hit)) {
        stop(site, " no ", family, " method '", method, "' in the loaded ",
            "packages; loaded: ", paste(unique(d$method), collapse = ", "),
            ". availableParams() lists those of installed packages",
            call. = FALSE)
    }
    if (nrow(hit) > 1L) {
        stop(site, " ", family, " method '", method, "' is declared by ",
            paste(hit$package, collapse = " and "), "; give it as \"",
            hit$package[[1L]], "::", method, "\"", call. = FALSE)
    }
    .param_constructor(hit$package, hit$constructor)(...)
}

#' @title Check a param declaration
#' @name validateParam
#' @description Checks that a param class is declared and can be made the
#' way tools make it: an own [paramInfo()] method; an exported constructor
#' that, called with no arguments, returns the class with every argument not
#' defaulting to `NULL` kept in its `param` list (arguments without a default
#' must be listed in `spec$required`), and no setting in that list that is not
#' an argument (values derived from the arguments are listed in
#' `spec$derived`); and a method name no other class of its family declares.
#' @param class name of the param class
#' @returns a character vector of problems, empty when there are none
#' @export
validateParam <- function(class) {
    out <- character()
    if (!methods::isClass(class)) return(sprintf("no class '%s'", class))
    if (methods::isVirtualClass(class)) {
        return(sprintf("'%s' is virtual: declare its concrete classes", class))
    }
    if (is.na(.param_verb(class))) {
        out <- c(out, sprintf("'%s' extends no param family (%s)", class,
            paste(names(.family_verbs), collapse = ", ")))
    }
    if (!methods::existsMethod("paramInfo", class)) {
        if (methods::hasMethod("paramInfo", class)) {
            return(c(out, sprintf(paste("'%s' only inherits a declaration;",
                "give it a paramInfo() method of its own"), class)))
        }
        return(c(out, sprintf("'%s' has no paramInfo() method", class)))
    }
    d <- tryCatch(paramInfo(methods::new(class)), error = function(e) e)
    if (inherits(d, "error")) {
        return(c(out, sprintf("paramInfo() fails on an empty '%s': %s", class,
            conditionMessage(d))))
    }
    if (!inherits(d, "paramDeclaration")) {
        return(c(out, "paramInfo() must return declareParam()"))
    }

    pkg <- methods::getClass(class)@package
    ctor_name <- d$constructor %||% class
    if (!identical(pkg, ".GlobalEnv") &&
        !ctor_name %in% getNamespaceExports(pkg)) {
        return(c(out, sprintf("constructor %s() is not exported from %s",
            ctor_name, pkg)))
    }
    ctor <- .param_constructor(pkg, ctor_name)
    f <- formals(ctor)
    f <- f[names(f) != "..."]
    no_default <- names(f)[vapply(f, function(a) identical(a, quote(expr = )),
        logical(1L))]
    undeclared <- setdiff(no_default, d$spec$required)
    if (length(undeclared)) {
        out <- c(out, sprintf(paste("constructor arguments without a default:",
            "%s; give them defaults or list them in spec$required"),
            paste(undeclared, collapse = ", ")))
    } else if (!length(no_default)) {
        obj <- tryCatch(ctor(), error = function(e) e)
        if (inherits(obj, "error")) {
            out <- c(out, sprintf("%s() fails with no arguments: %s",
                ctor_name, conditionMessage(obj)))
        } else if (!identical(class(obj)[[1L]], class)) {
            out <- c(out, sprintf("%s() returns a '%s', not a '%s'",
                ctor_name, class(obj)[[1L]], class))
        } else {
            # a NULL default leaves its entry out of the list
            kept <- names(f)[!vapply(f, is.null, logical(1L))]
            lost <- setdiff(kept, names(obj@param))
            if (length(lost)) {
                out <- c(out, sprintf(paste("constructor arguments not kept",
                    "in @param: %s"), paste(lost, collapse = ", ")))
            }
            # settings the object holds that no argument shows (defaults set
            # in a body); values derived from the arguments go in spec$derived
            hidden <- setdiff(names(obj@param), c(names(f), d$spec$derived))
            if (length(hidden)) {
                out <- c(out, sprintf(paste("settings in @param that %s()",
                    "does not take as arguments: %s; add them as arguments,",
                    "or list derived values in spec$derived"), ctor_name,
                    paste(hidden, collapse = ", ")))
            }
        }
    }

    fam <- .param_family(class)
    if (!is.na(fam)) {
        same <- paramDeclarations(fam)
        same <- same[same$method == d$method & same$class != class, ,
            drop = FALSE]
        if (nrow(same)) {
            out <- c(out, sprintf(paste("method '%s' is also declared for %s",
                "by %s"), d$method, fam, paste0(same$class, " (",
                same$package, ")", collapse = ", ")))
        }
    }
    out
}

#' @title List the param classes of installed packages
#' @name availableParams
#' @description Loads the installed packages that import or depend on
#' GiottoGenerics (only those can declare a param class) and lists their
#' declarations, as [paramDeclarations()] does for the loaded ones. Loading
#' runs each package's load hooks: tools should call it in a worker, over
#' packages they trust.
#' @param packages optional package names to load instead of every candidate
#' @param lib.loc library paths to search; `NULL` is [.libPaths()]
#' @returns the [paramDeclarations()] table with a `version` column
#' @export
availableParams <- function(packages = NULL, lib.loc = NULL) {
    if (is.null(packages)) packages <- .param_candidates(lib.loc)
    for (p in packages) {
        suppressPackageStartupMessages(
            requireNamespace(p, lib.loc = lib.loc, quietly = TRUE))
    }
    d <- paramDeclarations()
    d$version <- vapply(d$package, function(p) {
        if (identical(p, ".GlobalEnv")) NA_character_
        else as.character(utils::packageVersion(p))
    }, character(1L), USE.NAMES = FALSE)
    d
}

# The installed packages that import or depend on GiottoGenerics, from their
# DESCRIPTION files alone
.param_candidates <- function(lib.loc = NULL) {
    ip <- utils::installed.packages(lib.loc = lib.loc,
        fields = c("Depends", "Imports"))
    uses <- grepl("\\bGiottoGenerics\\b", ip[, "Depends"]) |
        grepl("\\bGiottoGenerics\\b", ip[, "Imports"])
    unique(unname(ip[uses, "Package"]))
}

# A class's own declaration, NULL when it has none or it is broken
.param_declaration <- function(class) {
    if (!methods::existsMethod("paramInfo", class)) return(NULL)
    d <- tryCatch(paramInfo(methods::new(class)), error = function(e) NULL)
    if (inherits(d, "paramDeclaration")) d else NULL
}

# The verb of the base family a class extends, NA for none
.param_verb <- function(class) {
    for (fam in names(.family_verbs)) {
        if (methods::extends(class, fam)) return(.family_verbs[[fam]])
    }
    NA_character_
}

# The nearest virtual class a class extends: the family its method name has
# to be unique in
.param_family <- function(class) {
    ct <- methods::getClass(class)@contains
    if (!length(ct)) return(NA_character_)
    dist <- vapply(ct, function(x) x@distance, numeric(1L))
    virt <- vapply(names(ct), methods::isVirtualClass, logical(1L))
    cand <- names(ct)[virt & names(ct) != "VIRTUAL"]
    if (!length(cand)) return(NA_character_)
    cand[[which.min(dist[cand])]]
}

.param_constructor <- function(package, name) {
    if (identical(package, ".GlobalEnv")) return(get(name, envir = globalenv()))
    getExportedValue(package, name)
}
