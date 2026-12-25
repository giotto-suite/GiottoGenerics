# GiottoGenerics

The verb generics, param families and param declarations of the Giotto
suite, with no dependencies outside base R.

Giotto suite analyses dispatch on two things: the data (an in-memory matrix,
an on-disk store, a `giotto` object) and a param object that picks the
method. The generics are split by what they return:

| generic | returns | family |
|---|---|---|
| `processData()` | the same shape, transformed | `processParam` |
| `filterData()` | a selection of IDs to keep | `filterParam` |
| `reduceData()` | a decomposition or embedding | `reduceParam` |
| `clusterData()` | cluster assignments | `spatialDomainParam`, or `bluster::BlusterParam` |
| `analyzeData()` | computed values or summary statistics | `analyzeParam` (`spatAutoCorParam`, `markersParam`, `cccParam`) |
| `createNetwork()` | a network | `networkParam` |

The families are virtual classes with a `param` list slot, `$` / `[`
accessors and no methods of the generics.

## Adding a param class

A package adds a param class with a subclass of a family, a constructor that
takes every setting as an argument, a method for the family's generic, and a
declaration:

```r
setClass("myPcaParam", contains = "reduceParam")

myPcaParam <- function(ncp = 50L) {
    newParam("myPcaParam", ncp = as.integer(ncp))
}

setMethod("reduceData", c("matrix", "myPcaParam"), function(x, param, ...) {
    s <- svd(scale(x, scale = FALSE), nu = param$ncp, nv = param$ncp)
    list(u = s$u, d = s$d[seq_len(param$ncp)], v = s$v)
})

setMethod("paramInfo", "myPcaParam", function(x, ...) declareParam(
    method = "my_pca", label = "My PCA", description = "PCA by svd()."))
```

`newParam()` puts the constructor's arguments in the `param` list. The
declaration lets tools find the class: `paramDeclarations()` lists the
declared classes of loaded packages and `availableParams()` those of
installed ones; `paramFrom()` makes a param by family and method name;
`paramCall()` writes the call that makes a param again, with every setting.
`validateParam("myPcaParam")` checks the declaration.

A family with many classes can keep its constructors internal. The
declaration hands over the function itself and names the exported family
constructor that reaches it through `paramFrom()`:

```r
.norm_param_log <- function(base = 2, offset = 1, ...) newParam("logNormParam")
normParam <- function(method = "default", ...) {
    paramFrom("normParam", method, ..., prefer = "Giotto")
}
setMethod("paramInfo", "logNormParam", function(x, ...) declareParam(
    method = "log", label = "Log transform",
    constructor = .norm_param_log, entry = "normParam"))

paramCall(normParam("log", base = 10))
#> Giotto::normParam("log", base = 10, offset = 1)
```

Such packages import GiottoGenerics for the contract. GiottoClass does not
re-export it: these are an extension API, kept out of what `library(Giotto)`
attaches, so calls are written `GiottoGenerics::reduceData()`. GiottoClass
defines the methods on whole `giotto` objects, including writing results
back. Why the contract lives here is recorded in GiottoClass `adr/0020`.

## Installation

```r
pak::pak("giotto-suite/GiottoGenerics")
```
