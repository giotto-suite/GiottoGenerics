# Toy engines in the global environment: a family within reduceParam and
# engines declared from two "packages" (both .GlobalEnv here)
local_engines <- function(env = parent.frame()) {
    g <- globalenv()
    setClass("toyPcaParam", contains = c("VIRTUAL", "reduceParam"), where = g)
    setClass("fastToyPcaParam", contains = "toyPcaParam", where = g)
    setClass("slowToyPcaParam", contains = "toyPcaParam", where = g)
    setClass("childToyPcaParam", contains = "fastToyPcaParam", where = g)
    assign("fastToyPcaParam", function(ncp = 10L)
        new("fastToyPcaParam", param = list(ncp = ncp)), envir = g)
    assign("slowToyPcaParam", function(ncp = 10L, iter)
        new("slowToyPcaParam", param = list(ncp = ncp)), envir = g)
    setMethod("paramInfo", "fastToyPcaParam", function(x, ...)
        declareParam("fast", "Fast", "A fast toy."), where = g)
    setMethod("paramInfo", "slowToyPcaParam", function(x, ...)
        declareParam("slow", spec = list(required = "iter")), where = g)
    remove_engines <- function() {
        for (cl in c("fastToyPcaParam", "slowToyPcaParam")) {
            methods::removeMethod("paramInfo", cl, where = g)
        }
        for (cl in c("childToyPcaParam", "fastToyPcaParam", "slowToyPcaParam",
            "toyPcaParam")) {
            methods::removeClass(cl, where = g)
        }
        rm(list = c("fastToyPcaParam", "slowToyPcaParam"), envir = g)
    }
    do.call(on.exit, list(quote(remove_engines()), add = TRUE), envir = env)
    assign("remove_engines", remove_engines, envir = env)
}

test_that("declareParam checks its fields", {
    expect_s3_class(declareParam("gram_eigen"), "paramDeclaration")
    expect_identical(declareParam("a")$label, "a")
    expect_error(declareParam("two words"), "one name")
    expect_error(declareParam(c("a", "b")), "one name")
    expect_error(declareParam("a", spec = 1), "`spec` must be a list")
})

test_that("declared classes are listed with their verb; inherited ones are not", {
    local_engines()
    d <- paramDeclarations("toyPcaParam")
    expect_setequal(d$class, c("fastToyPcaParam", "slowToyPcaParam"))
    expect_true(all(d$verb == "reduceData"))
    expect_identical(d$entry[d$class == "fastToyPcaParam"], "fastToyPcaParam")
    expect_identical(d$settings[d$class == "fastToyPcaParam"], "ncp")
    expect_identical(d$description[d$class == "fastToyPcaParam"],
        "A fast toy.")
    # the child inherits fastToyPcaParam's method but declares nothing
    expect_false("childToyPcaParam" %in% paramDeclarations()$class)
})

test_that("paramFrom makes the declared class by method name", {
    local_engines()
    p <- paramFrom("toyPcaParam", "fast", ncp = 3L)
    expect_s4_class(p, "fastToyPcaParam")
    expect_identical(p$ncp, 3L)
    expect_s4_class(paramFrom("toyPcaParam", ".GlobalEnv::fast"),
        "fastToyPcaParam")
    expect_error(paramFrom("toyPcaParam", "nope"), "no toyPcaParam method 'nope'")
})

test_that("a name declared twice needs a package, unless one is preferred", {
    local_engines()
    g <- globalenv()
    setClass("otherFastToyPcaParam", contains = "toyPcaParam", where = g)
    setMethod("paramInfo", "otherFastToyPcaParam", function(x, ...)
        declareParam("fast"), where = g)
    on.exit({
        methods::removeMethod("paramInfo", "otherFastToyPcaParam", where = g)
        methods::removeClass("otherFastToyPcaParam", where = g)
    }, add = TRUE)
    expect_error(paramFrom("toyPcaParam", "fast"), "declared by")
    # both are .GlobalEnv here, so a preferred package still leaves two
    expect_error(paramFrom("toyPcaParam", "fast", prefer = ".GlobalEnv"),
        "declared by")
    expect_true(any(grepl("also declared", validateParam("fastToyPcaParam"))))
})

test_that("validateParam passes a sound declaration and names problems", {
    local_engines()
    expect_identical(validateParam("fastToyPcaParam"), character())
    # `iter` has no default but is listed in spec$required
    expect_identical(validateParam("slowToyPcaParam"), character())
    expect_match(validateParam("childToyPcaParam"), "only inherits")
    expect_match(validateParam("toyPcaParam"), "virtual")
    expect_match(validateParam("noSuchParam"), "no class")

    g <- globalenv()
    setClass("leakyToyPcaParam", contains = "toyPcaParam", where = g)
    assign("leakyToyPcaParam", function(ncp = 10L, center = TRUE, extra = NULL)
        new("leakyToyPcaParam", param = list(ncp = ncp)), envir = g)
    setMethod("paramInfo", "leakyToyPcaParam", function(x, ...)
        declareParam("leaky"), where = g)
    on.exit({
        methods::removeMethod("paramInfo", "leakyToyPcaParam", where = g)
        methods::removeClass("leakyToyPcaParam", where = g)
        rm("leakyToyPcaParam", envir = g)
    }, add = TRUE)
    # `extra` defaults to NULL, which leaves no entry: not reported
    expect_identical(validateParam("leakyToyPcaParam"),
        "constructor arguments not kept in @param: center")
})

test_that("availableParams lists the loaded declarations with versions", {
    local_engines()
    d <- availableParams(packages = character())
    expect_true(all(c("fastToyPcaParam", "slowToyPcaParam") %in% d$class))
    expect_true("version" %in% names(d))
})

test_that("newParam keeps the constructor's arguments as they stand", {
    g <- globalenv()
    setClass("toyNewParam", contains = "analyzeParam", where = g)
    on.exit(methods::removeClass("toyNewParam", where = g), add = TRUE)
    ctor <- function(k = 10, order = c("a", "b"), seed = NULL, q, ...) {
        order <- match.arg(order)
        newParam("toyNewParam", k = as.integer(k))
    }
    p <- ctor()
    expect_s4_class(p, "toyNewParam")
    expect_identical(p[], list(k = 10L, order = "a"))
    # given arguments, the constructor's own `...`, and a NULL override
    p <- ctor(k = 3, order = "b", seed = 1L, q = 2, extra = TRUE)
    expect_identical(p[], list(k = 3L, order = "b", seed = 1L, q = 2,
        extra = TRUE))
    ctor2 <- function(k = 1) newParam("toyNewParam", k = NULL, other = "x")
    expect_identical(ctor2()[], list(other = "x"))
    expect_identical(newParam("toyNewParam", a = 1)[], list(a = 1))
    expect_error(newParam("toyNewParam", 1), "must be named")
    expect_error(ctor(1, "a", NULL, 1, 2), "`...` must be named")
    expect_error(newParam("numeric"), "extends no param family")
})

test_that("validateParam names settings the constructor does not take", {
    g <- globalenv()
    setClass("hiddenToyParam", contains = "processParam", where = g)
    assign("hiddenToyParam", function(...) {
        p <- new("hiddenToyParam", param = list(...))
        p$base <- p$base %||% 2
        p$offset <- p$offset %||% 1
        p
    }, envir = g)
    setMethod("paramInfo", "hiddenToyParam", function(x, ...)
        declareParam("hidden"), where = g)
    on.exit({
        methods::removeMethod("paramInfo", "hiddenToyParam", where = g)
        methods::removeClass("hiddenToyParam", where = g)
        rm("hiddenToyParam", envir = g)
    }, add = TRUE)
    expect_match(validateParam("hiddenToyParam"),
        "does not take as arguments: base, offset")
    # a derived value is not a hidden setting
    setMethod("paramInfo", "hiddenToyParam", function(x, ...)
        declareParam("hidden", spec = list(derived = c("base", "offset"))),
        where = g)
    expect_identical(validateParam("hiddenToyParam"), character())
})


# A family with internal constructors, reached through a family constructor
local_family <- function(env = parent.frame()) {
    g <- globalenv()
    setClass("toyNormParam", contains = c("VIRTUAL", "processParam"), where = g)
    setClass("logToyNormParam", contains = "toyNormParam", where = g)
    assign(".toy_log", function(base = 2, offset = 1, ...)
        newParam("logToyNormParam"), envir = g)
    assign("toyNorm", function(method = "log", ...)
        paramFrom("toyNormParam", method, ..., prefer = ".GlobalEnv"), envir = g)
    setMethod("paramInfo", "logToyNormParam", function(x, ...) declareParam(
        "log", "Log", constructor = .toy_log, entry = "toyNorm"), where = g)
    remove_family <- function() {
        methods::removeMethod("paramInfo", "logToyNormParam", where = g)
        methods::removeClass("logToyNormParam", where = g)
        methods::removeClass("toyNormParam", where = g)
        rm(list = c(".toy_log", "toyNorm"), envir = g)
    }
    do.call(on.exit, list(quote(remove_family()), add = TRUE), envir = env)
    assign("remove_family", remove_family, envir = env)
}

test_that("declareParam takes the constructor as a function", {
    expect_error(declareParam("a", constructor = "f"), "function itself")
    expect_error(declareParam("a", entry = c("a", "b")), "one function name")
})

test_that("a family constructor reaches an internal constructor", {
    local_family()
    d <- paramDeclarations("toyNormParam")
    expect_identical(d$entry, "toyNorm")
    expect_identical(d$settings, "base;offset")
    p <- toyNorm("log", base = 10)
    expect_s4_class(p, "logToyNormParam")
    expect_identical(p[], list(base = 10, offset = 1))
    expect_identical(validateParam("logToyNormParam"), character())
})

test_that("paramCall writes the entry with every setting", {
    local_family()
    expect_identical(paramCall(toyNorm("log", base = 10, extra = TRUE)),
        quote(toyNorm("log", base = 10, offset = 1, extra = TRUE)))
    local_engines()
    expect_identical(paramCall(fastToyPcaParam(3L)),
        quote(fastToyPcaParam(ncp = 3L)))
    setClass("undeclaredToyParam", contains = "analyzeParam",
        where = globalenv())
    on.exit(methods::removeClass("undeclaredToyParam", where = globalenv()),
        add = TRUE)
    expect_error(paramCall(new("undeclaredToyParam")), "no paramInfo")
})

test_that("validateParam checks that the entry reaches the class", {
    local_family()
    g <- globalenv()
    # an entry that does not reach the class
    assign("toyNormBroken", function(method, ...) NULL, envir = g)
    on.exit(rm("toyNormBroken", envir = g), add = TRUE)
    setMethod("paramInfo", "logToyNormParam", function(x, ...) declareParam(
        "log", constructor = .toy_log, entry = "toyNormBroken"), where = g)
    expect_match(validateParam("logToyNormParam"), "does not make")
    # no entry: the constructor must be the exported class-named function
    setMethod("paramInfo", "logToyNormParam", function(x, ...) declareParam(
        "log", constructor = .toy_log), where = g)
    expect_identical(validateParam("logToyNormParam"), character())
})

test_that("a qualified method names its package; a bare one stays loaded", {
    local_family()
    expect_s4_class(toyNorm(".GlobalEnv::log"), "logToyNormParam")
    expect_error(toyNorm("notAnInstalledPkg123::log"), "not installed")
    # the cache tells where an unloaded method is declared
    rows <- GiottoGenerics:::.param_cache_rows("fakepkg|1.0|lib", "fakepkg")
    rows$class <- "sqrtToyNormParam"
    rows$method <- "sqrt"
    rows$families <- "toyNormParam;processParam"
    GiottoGenerics:::.param_cache_write(rows)
    on.exit(unlink(GiottoGenerics:::.param_cache_file()), add = TRUE)
    expect_error(toyNorm("sqrt"), "declared by fakepkg")
    expect_error(toyNorm("cube"), "loaded: log")
})

test_that("availableParams keeps a package that declares nothing in its cache", {
    on.exit(unlink(GiottoGenerics:::.param_cache_file()), add = TRUE)
    d <- availableParams(packages = "methods")
    expect_true(all(c("version", "loaded") %in% names(d)))
    rows <- GiottoGenerics:::.param_cache_read()
    expect_true("methods" %in% rows$package)
    expect_true(all(is.na(rows$class[rows$package == "methods"])))
})
