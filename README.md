# GiottoGenerics

The verb generics and param families of the Giotto suite, with no
dependencies outside base R.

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

The families are virtual classes with a `param` list slot and no methods. A
package adds an engine with a subclass and a method:

```r
setClass("myPcaParam", contains = "reduceParam")
myPcaParam <- function(ncp = 50) new("myPcaParam", param = list(ncp = ncp))
setMethod("reduceData", c("matrix", "myPcaParam"), function(x, param, ...) {
    s <- svd(scale(x, scale = FALSE), nu = param$ncp, nv = param$ncp)
    list(u = s$u, d = s$d[seq_len(param$ncp)], v = s$v)
})
```

Such a package imports GiottoGenerics only. GiottoClass does not re-export
the generics: they are an extension API, kept out of what `library(Giotto)`
attaches. Call them as `GiottoGenerics::reduceData()`. GiottoClass defines the
methods on whole `giotto` objects, including writing results back.

## Installation

```r
pak::pak("giotto-suite/GiottoGenerics")
```
