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
#' @param x an empty object of the declared class
#' @param ... not used
#' @returns a `paramDeclaration`, from [declareParam()]
#' @export
setGeneric("paramInfo", function(x, ...) standardGeneric("paramInfo"))

#' @title What a param declaration holds
#' @name declareParam
#' @description The value of a [paramInfo()] method.
#'
#' A class is made by its constructor: a function taking every setting as an
#' argument and ending in [newParam()]. By default that is the exported
#' function named like the class. A family with many classes can keep its
#' constructors internal and hand each over as `constructor`, with `entry`
#' naming the exported family constructor that reaches it through
#' [paramFrom()]:
#'
#' ```r
#' setMethod("paramInfo", "logNormParam", function(x, ...) declareParam(
#'     method = "log", label = "Log transform",
#'     constructor = .norm_param_log, entry = "normParam"))
#' ```
#' @param method its name under the family's selector, such as `"log"` for
#'   `normParam(method = "log")`
#' @param label a short name for menus
#' @param description one or two sentences on what it does and when to use it
#' @param constructor the function that makes the class, defined in the
#'   declaring package (it may be internal). `NULL` (default) is the exported
#'   function named like the class.
#' @param entry name of the exported function that people and recorded code
#'   call to make the class: a family constructor taking the method name
#'   first, in the declaring package or as `"<package>::<function>"`. `NULL`
#'   (default) is the constructor itself, which must then be exported.
#' @param spec optional list describing the parameters beyond what the
#'   constructor shows; `spec$required` names constructor arguments that have
#'   no default, `spec$derived` entries of the `param` list computed from the
#'   arguments rather than set by one
#' @returns a `paramDeclaration` list
#' @export
declareParam <- function(method, label = method, description = "",
    constructor = NULL, entry = NULL, spec = NULL) {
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
    if (!is.null(constructor) && !is.function(constructor)) {
        stop(site, " `constructor` must be the function itself, not its name",
            call. = FALSE)
    }
    if (!is.null(entry) && !one(entry)) {
        stop(site, " `entry` must be one function name", call. = FALSE)
    }
    if (!is.null(spec) && !is.list(spec)) {
        stop(site, " `spec` must be a list", call. = FALSE)
    }
    structure(list(method = method, label = label, description = description,
        constructor = constructor, entry = entry, spec = spec),
        class = "paramDeclaration")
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
#'   `"reduceParam"` or a family within one (`"normParam"`)
#' @returns a `data.frame` with one row per declared class: `class`,
#'   `package`, `verb`, `method`, `label`, `description`, `entry` (the
#'   exported function that makes it, as `"<package>::<function>"`) and
#'   `settings` (its constructor's arguments, `;`-separated)
#' @export
paramDeclarations <- function(family = NULL) {
    out <- .param_rows(.param_found(family))
    out$families <- NULL
    out
}

#' @title Make a param by its family and method name
#' @name paramFrom
#' @description What a family constructor's `method =` selector calls: finds
#' the declared class of `family` named `method` among the loaded packages
#' and calls its constructor. `"<package>::<method>"` names the package,
#' loading it when it is installed but not loaded; a bare name is looked up
#' among the loaded packages only. A name declared by more than one package
#' is an error unless one of them is `prefer`, the package of the family
#' constructor calling it: loading another package never changes what an
#' existing call makes.
#' @param family class name of the family, such as `"normParam"`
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
        if (!pkg %in% c(loadedNamespaces(), ".GlobalEnv") &&
            !requireNamespace(pkg, quietly = TRUE)) {
            stop(site, " package '", pkg, "' is not installed", call. = FALSE)
        }
    }
    found <- .param_found(family)
    hit <- Filter(function(x) identical(x$decl$method, method), found)
    if (!is.null(pkg)) hit <- Filter(function(x) identical(x$package, pkg), hit)
    pkgs <- vapply(hit, `[[`, "", "package")
    if (length(hit) > 1L && !is.null(prefer) && prefer %in% pkgs) {
        hit <- hit[pkgs == prefer]
    }
    if (!length(hit)) {
        elsewhere <- .param_cached_providers(family, method)
        stop(site, " no ", family, " method '", method, "' in the loaded ",
            "packages",
            if (length(elsewhere)) paste0("; it is declared by ",
                paste(elsewhere, collapse = ", "), ": load it or give it as \"",
                elsewhere[[1L]], "::", method, "\"")
            else paste0("; loaded: ", paste(unique(vapply(found, function(x)
                x$decl$method, "")), collapse = ", ")),
            call. = FALSE)
    }
    if (length(hit) > 1L) {
        stop(site, " ", family, " method '", method, "' is declared by ",
            paste(pkgs, collapse = " and "), "; give it as \"", pkgs[[1L]],
            "::", method, "\"", call. = FALSE)
    }
    .param_builder(hit[[1L]])(...)
}

#' @title The call that makes a param
#' @name paramCall
#' @description The call to the declared entry of a param's class (a family
#' constructor with its method name, or the class's own constructor) with
#' every setting of the param written out, in the constructor's argument
#' order: what tools record so that a script makes the same param again.
#' A method of another package reached through a family constructor is
#' written as `"<package>::<method>"`, which [paramFrom()] loads.
#' @param param a param object of a declared class
#' @returns a call; `deparse()` it for text
#' @examples
#' \dontrun{
#' paramCall(Giotto::normParam("log", base = 10))
#' #> Giotto::normParam("log", base = 10, offset = 1)
#' }
#' @export
paramCall <- function(param) {
    site <- "[paramCall]"
    cls <- class(param)[[1L]]
    pkg <- attr(class(param), "package") %||% methods::getClass(cls)@package
    x <- .param_one(cls, pkg)
    if (is.null(x)) {
        stop(site, " '", cls, "' has no paramInfo() declaration", call. = FALSE)
    }
    vals <- param@param
    first <- intersect(.param_settings(x), names(vals))
    vals <- vals[c(first, setdiff(names(vals), first))]
    e <- .param_entry(x)
    fun <- if (identical(e$package, ".GlobalEnv")) as.name(e$name)
        else call("::", as.name(e$package), as.name(e$name))
    if (e$selector) {
        m <- if (identical(e$package, pkg)) x$decl$method
            else paste0(pkg, "::", x$decl$method)
        vals <- c(list(m), vals)
    }
    as.call(c(list(fun), vals))
}

#' @title Check a param declaration
#' @name validateParam
#' @description Checks that a param class is declared and can be made the
#' way tools make it:
#'
#' * an own [paramInfo()] method, in the class's own package (not checked
#'   for classes defined in the global environment);
#' * a constructor defined in that package, exported unless an `entry` is
#'   declared, that called with no arguments returns the class with every
#'   argument not defaulting to `NULL` kept in its `param` list (arguments
#'   without a default must be listed in `spec$required`), and no setting in
#'   that list that is not an argument (values derived from the arguments are
#'   listed in `spec$derived`);
#' * an exported `entry` that, given the method name, makes the class;
#' * a method name no other class of its family declares.
#' @param class name of the param class
#' @returns a character vector of problems, empty when there are none
#' @export
validateParam <- function(class) {
    out <- character()
    if (!methods::isClass(class)) return(sprintf("no class '%s'", class))
    def <- methods::getClass(class)
    if (def@virtual) {
        return(sprintf("'%s' is virtual: declare its concrete classes", class))
    }
    if (is.na(.param_verb(def))) {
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
    pkg <- def@package
    home <- .param_home(pkg)
    # where a function lives is checked for classes of packages; classes made
    # interactively take functions from anywhere
    from_home <- function(f) identical(pkg, ".GlobalEnv") ||
        identical(topenv(environment(f)), home)
    if (!from_home(methods::getMethod("paramInfo", class))) {
        out <- c(out, sprintf("the paramInfo() method of '%s' is not in %s",
            class, pkg))
    }
    d <- tryCatch(paramInfo(methods::new(def)), error = function(e) e)
    if (inherits(d, "error")) {
        return(c(out, sprintf("paramInfo() fails on an empty '%s': %s", class,
            conditionMessage(d))))
    }
    if (!inherits(d, "paramDeclaration")) {
        return(c(out, "paramInfo() must return declareParam()"))
    }
    x <- list(class = class, package = pkg, def = def, decl = d)

    # the constructor
    if (!is.null(d$constructor)) {
        if (!from_home(d$constructor)) {
            return(c(out, sprintf(
                "the constructor of '%s' is not defined in %s", class, pkg)))
        }
    } else if (!.param_exported(pkg, class)) {
        return(c(out, sprintf(paste("constructor %s() is not exported from",
            "%s; export it, or declare it with an `entry`"), class, pkg)))
    }
    ctor <- .param_builder(x)
    ctor_name <- if (is.null(d$constructor)) paste0(class, "()")
        else "the constructor"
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
            out <- c(out, sprintf("%s fails with no arguments: %s", ctor_name,
                conditionMessage(obj)))
        } else if (!identical(class(obj)[[1L]], class)) {
            out <- c(out, sprintf("%s returns a '%s', not a '%s'", ctor_name,
                class(obj)[[1L]], class))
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
                out <- c(out, sprintf(paste("settings in @param that %s",
                    "does not take as arguments: %s; add them as arguments,",
                    "or list derived values in spec$derived"), ctor_name,
                    paste(hidden, collapse = ", ")))
            }
        }
    }

    # the entry reaches the class
    if (!is.null(d$entry)) {
        e <- .param_entry(x)
        if (!.param_exported(e$package, e$name)) {
            out <- c(out, sprintf("entry %s() is not exported", e$text))
        } else if (!length(no_default)) {
            m <- if (identical(e$package, pkg)) d$method
                else paste0(pkg, "::", d$method)
            made <- tryCatch(.param_get(e$package, e$name)(m),
                error = function(e) e)
            if (inherits(made, "error") ||
                !identical(class(made)[[1L]], class)) {
                out <- c(out, sprintf(paste("%s(\"%s\") does not make a '%s';",
                    "route it through paramFrom()"), e$text, m, class))
            }
        }
    }

    fam <- .param_family(def)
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
#' @description Lists the declarations of the loaded packages, as
#' [paramDeclarations()] does, and of the installed packages that import or
#' depend on GiottoGenerics (only those can declare a param class). A
#' package that is not loaded is read from a cache kept per package version
#' and library; one that is not in the cache is loaded once to fill it.
#' Loading runs each package's load hooks: tools should call this in a
#' worker, over packages they trust (`packages`).
#' @param packages optional package names to consider instead of every
#'   candidate, such as the packages a tool allows
#' @param lib.loc library paths to search; `NULL` is [.libPaths()]
#' @param cache logical. Whether to read and fill the cache in
#'   `getOption("GiottoGenerics.cache_dir")`, by default a directory under
#'   `tools::R_user_dir("GiottoGenerics", "cache")`
#' @returns the [paramDeclarations()] table with `version` and `loaded`
#'   columns
#' @export
availableParams <- function(packages = NULL, lib.loc = NULL, cache = TRUE) {
    ip <- utils::installed.packages(lib.loc = lib.loc,
        fields = c("Depends", "Imports"))
    ip <- ip[!duplicated(ip[, "Package"]), , drop = FALSE]
    cand <- packages %||% .param_candidates(ip)
    cand <- intersect(cand, ip[, "Package"])
    at <- match(cand, ip[, "Package"])
    keys <- paste(cand, ip[at, "Version"], ip[at, "LibPath"], sep = "|")
    names(keys) <- cand
    stored <- if (cache) .param_cache_read() else .param_cache_rows()
    cached <- stored[stored$key %in% keys[setdiff(cand, loadedNamespaces())],
        , drop = FALSE]
    for (p in setdiff(cand, c(loadedNamespaces(), cached$package))) {
        suppressPackageStartupMessages(
            requireNamespace(p, lib.loc = lib.loc, quietly = TRUE))
    }
    live <- .param_rows(.param_found())
    live$version <- vapply(live$package, function(p) {
        if (identical(p, ".GlobalEnv")) NA_character_
        else as.character(utils::packageVersion(p))
    }, character(1L), USE.NAMES = FALSE)
    if (cache) {
        # loaded candidates replace their entries; one that declares nothing
        # keeps a row with no class, so it is not loaded again
        fresh <- live[live$package %in% cand, , drop = FALSE]
        fresh$key <- unname(keys[fresh$package])
        empty <- setdiff(intersect(cand, loadedNamespaces()), fresh$package)
        rows <- rbind(stored[!stored$package %in% c(fresh$package, empty), ,
            drop = FALSE], fresh, .param_cache_rows(keys[empty], empty))
        if (!setequal(rows$key, stored$key)) .param_cache_write(rows)
    }
    cols <- c(names(.param_empty_rows()), "version")
    out <- rbind(live[, cols], cached[!is.na(cached$class), cols])
    out$loaded <- out$package %in% c(loadedNamespaces(), ".GlobalEnv")
    rownames(out) <- NULL
    out[order(out$verb, out$package, out$method), , drop = FALSE]
}

# Finding declarations ####

# The declared, concrete classes of the loaded packages (optionally those
# extending `family`), each as list(class, package, def, decl). A method's
# signature carries its class's package, so two packages' classes of the same
# name stay apart.
.param_found <- function(family = NULL) {
    ms <- methods::findMethods("paramInfo")
    out <- list()
    for (m in ms) {
        cls <- m@defined[[1L]]
        pkg <- m@defined@package[[1L]]
        x <- .param_one(cls, pkg)
        if (is.null(x)) next
        if (!is.null(family) && !methods::extends(x$def, family)) next
        out[[length(out) + 1L]] <- x
    }
    out
}

# One class's declaration, NULL when it has none, is virtual or is broken
.param_one <- function(cls, pkg) {
    def <- tryCatch(methods::getClass(cls, where = .param_home(pkg)),
        error = function(e) NULL)
    if (is.null(def) || def@virtual) return(NULL)
    if (!methods::existsMethod("paramInfo", cls)) return(NULL)
    d <- tryCatch(paramInfo(methods::new(def)), error = function(e) NULL)
    if (!inherits(d, "paramDeclaration")) return(NULL)
    list(class = cls, package = pkg, def = def, decl = d)
}

# The function that makes a declared class
.param_builder <- function(x) {
    x$decl$constructor %||% .param_get(x$package, x$class)
}

# The constructor's arguments: the settings tools offer
.param_settings <- function(x) {
    b <- tryCatch(.param_builder(x), error = function(e) NULL)
    if (is.null(b)) return(character())
    setdiff(names(formals(b)), "...")
}

# The exported function that makes a declared class: package, name, whether
# it takes the method name first, and its text
.param_entry <- function(x) {
    e <- x$decl$entry
    if (is.null(e)) {
        pkg <- x$package
        name <- x$class
        selector <- FALSE
    } else if (grepl("::", e, fixed = TRUE)) {
        parts <- strsplit(e, "::", fixed = TRUE)[[1L]]
        pkg <- parts[[1L]]
        name <- parts[[2L]]
        selector <- TRUE
    } else {
        pkg <- x$package
        name <- e
        selector <- TRUE
    }
    text <- if (identical(pkg, ".GlobalEnv")) name else paste0(pkg, "::", name)
    list(package = pkg, name = name, selector = selector, text = text)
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
.param_family <- function(def) {
    ct <- def@contains
    if (!length(ct)) return(NA_character_)
    dist <- vapply(ct, function(x) x@distance, numeric(1L))
    virt <- vapply(names(ct), methods::isVirtualClass, logical(1L))
    cand <- names(ct)[virt & names(ct) != "VIRTUAL"]
    if (!length(cand)) return(NA_character_)
    cand[[which.min(dist[cand])]]
}

.param_home <- function(pkg) {
    if (identical(pkg, ".GlobalEnv")) globalenv() else asNamespace(pkg)
}

.param_get <- function(pkg, name) {
    if (identical(pkg, ".GlobalEnv")) return(get(name, envir = globalenv()))
    getExportedValue(pkg, name)
}

.param_exported <- function(pkg, name) {
    if (identical(pkg, ".GlobalEnv")) {
        return(exists(name, envir = globalenv(), mode = "function"))
    }
    isNamespaceLoaded(pkg) && name %in% getNamespaceExports(pkg)
}

# Listing and the cache ####

.param_empty_rows <- function() {
    data.frame(class = character(), package = character(),
        verb = character(), method = character(), label = character(),
        description = character(), entry = character(),
        settings = character())
}

# One row per found declaration, with the classes each extends (`families`,
# for the cache)
.param_rows <- function(found) {
    rows <- lapply(found, function(x) {
        data.frame(class = x$class, package = x$package,
            verb = .param_verb(x$def), method = x$decl$method,
            label = x$decl$label, description = x$decl$description,
            entry = .param_entry(x)$text,
            settings = paste(.param_settings(x), collapse = ";"),
            families = paste(names(x$def@contains), collapse = ";"))
    })
    if (!length(rows)) {
        return(cbind(.param_empty_rows(), families = character()))
    }
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    out[order(out$verb, out$package, out$method), , drop = FALSE]
}

# Cache rows: one per declared class, keyed by "<package>|<version>|<lib>"
.param_cache_rows <- function(key = character(), package = character()) {
    na <- rep(NA_character_, length(key))
    data.frame(class = na, package = as.character(package), verb = na,
        method = na, label = na, description = na, entry = na, settings = na,
        families = na, version = na, key = unname(as.character(key)))
}

.param_cache_file <- function() {
    dir <- getOption("GiottoGenerics.cache_dir",
        tools::R_user_dir("GiottoGenerics", "cache"))
    file.path(dir, "declarations.rds")
}

.param_cache_read <- function() {
    f <- .param_cache_file()
    rows <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
    if (!is.data.frame(rows) || !identical(names(rows),
        names(.param_cache_rows()))) {
        return(.param_cache_rows())
    }
    rows
}

.param_cache_write <- function(rows) {
    f <- .param_cache_file()
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    rownames(rows) <- NULL
    tryCatch(saveRDS(rows, f), error = function(e) NULL)
    invisible(rows)
}

# Packages the cache says declare `method` for `family`, not loaded now
.param_cached_providers <- function(family, method) {
    rows <- .param_cache_read()
    rows <- rows[!is.na(rows$class) & rows$method == method &
        !rows$package %in% loadedNamespaces(), , drop = FALSE]
    fam <- vapply(strsplit(rows$families, ";", fixed = TRUE), function(f)
        family %in% f, logical(1L))
    unique(rows$package[fam])
}

# The installed packages that import or depend on GiottoGenerics, from their
# DESCRIPTION files alone
.param_candidates <- function(ip) {
    uses <- grepl("\\bGiottoGenerics\\b", ip[, "Depends"]) |
        grepl("\\bGiottoGenerics\\b", ip[, "Imports"])
    unique(unname(ip[uses, "Package"]))
}
