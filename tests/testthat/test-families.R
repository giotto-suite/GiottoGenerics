families <- c(
    processParam = "processData", analyzeParam = "analyzeData",
    filterParam = "filterData", reduceParam = "reduceData",
    networkParam = "createNetwork", spatialDomainParam = "clusterData",
    spatAutoCorParam = "analyzeData", markersParam = "analyzeData",
    cccParam = "analyzeData"
)

test_that("the package imports nothing outside base R", {
    imp <- packageDescription("GiottoGenerics")$Imports
    pkgs <- trimws(sub("\\(.*", "", strsplit(imp, ",")[[1]]))
    expect_setequal(pkgs, c("methods", "utils"))
})

test_that("each verb generic dispatches on (x, param)", {
    for (g in unique(families)) {
        expect_true(methods::isGeneric(g, where = asNamespace("GiottoGenerics")))
        expect_identical(names(formals(g)), c("x", "param", "..."))
        expect_identical(methods::getGeneric(g)@signature, c("x", "param"))
    }
})

test_that("families are virtual and carry no method of their generic", {
    # an engine never inherits another engine's implementation
    for (cl in names(families)) {
        expect_true(methods::getClass(cl)@virtual)
        expect_false(methods::existsMethod(families[[cl]], c("ANY", cl)))
    }
    for (cl in c("spatAutoCorParam", "markersParam", "cccParam")) {
        expect_true(methods::extends(cl, "analyzeParam"))
    }
    expect_false(methods::extends("spatialDomainParam", "analyzeParam"))
})

test_that("an engine subclass gets the family's `$` accessors", {
    for (cl in names(families)) {
        toy <- paste0("toy_", cl)
        setClass(toy, contains = cl, where = globalenv())
        p <- new(toy, param = list(k = 3L))
        expect_identical(p$k, 3L)
        p$k <- 5L
        expect_identical(p$k, 5L)
        expect_identical(.DollarNames(p, ""), "k")
        methods::removeClass(toy, where = globalenv())
    }
})

test_that("`[` reads and replaces the whole list for every family", {
    for (cl in names(families)) {
        toy <- paste0("toy_", cl)
        setClass(toy, contains = cl, where = globalenv())
        p <- new(toy, param = list(a = 1))
        expect_identical(p[], list(a = 1))
        p[] <- list(b = 2)
        expect_identical(p$b, 2)
        methods::removeClass(toy, where = globalenv())
    }
})

test_that("a method on an engine dispatches through the generic", {
    setClass("toyReduceParam", contains = "reduceParam", where = globalenv())
    setMethod("reduceData", c("matrix", "toyReduceParam"),
        function(x, param, ...) list(d = param$k), where = globalenv())
    on.exit({
        methods::removeMethod("reduceData", c("matrix", "toyReduceParam"),
            where = globalenv())
        methods::removeClass("toyReduceParam", where = globalenv())
    })
    res <- reduceData(matrix(1), new("toyReduceParam", param = list(k = 2)))
    expect_identical(res, list(d = 2))
})
