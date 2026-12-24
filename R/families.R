# Param families ####
# Virtual classes only, with no methods of the generics, so that an engine
# never inherits another engine's implementation. A package joins a family by
# defining a concrete subclass and a method for the family's generic.

# ** processParam ####

#' @title Parameter Classes for Data Processing Operations
#' @name processParam-class
#' @aliases processParam
#' @description
#' Virtual family class for same-shape transforms such as normalization and
#' scaling. Packages defining processing methods create their own child
#' classes, passed alongside the data to process to [processData()].
#' @slot param list. Named parameters to use with the intended processing
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass processParam
setClass("processParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** analyzeParam ####

#' @title Parameter Classes for Data Analysis Operations
#' @name analyzeParam-class
#' @aliases analyzeParam
#' @description
#' Virtual family class for analyses that compute outputs or summary
#' statistics about the data. Packages defining analysis methods create their
#' own child classes, passed alongside the data to analyze to [analyzeData()].
#' [spatAutoCorParam-class], [markersParam-class] and [cccParam-class] are
#' families within it.
#' @slot param list. Named parameters to use with the intended analysis
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass analyzeParam
setClass("analyzeParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** filterParam ####

#' @title Parameter Classes for Data Filter Operations
#' @name filterParam-class
#' @aliases filterParam
#' @description
#' Virtual family class for filters. Packages defining filter methods create
#' their own child classes, passed alongside the data to filter to
#' [filterData()]. Filter methods return a selection (typically
#' `list(feats_keep, cells_keep)` of character IDs) rather than transformed
#' data, distinguishing them from [processData()].
#' @slot param list. Named parameters to use with the intended filter
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass filterParam
setClass("filterParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** reduceParam ####

#' @title Parameter Classes for Data Reduction Operations
#' @name reduceParam-class
#' @aliases reduceParam
#' @description
#' Virtual family class for dimensionality reduction and decomposition (PCA,
#' UMAP, tSNE, ...). Packages defining reduction methods create their own
#' child classes, passed alongside the data to reduce to [reduceData()].
#' Reduction methods return a decomposition (typically a list of
#' matrices/vectors such as `list(u, d, v, ...)`), distinguishing them from
#' [processData()] (same-shape transform), [analyzeData()] (summary stats),
#' and [filterData()] (selection).
#' @slot param list. Named parameters to use with the intended reduction
#' operation. These can be accessed and updated using the `$` operator.
#' @exportClass reduceParam
setClass("reduceParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** networkParam ####

#' @title Parameter Classes for Network Construction
#' @name networkParam-class
#' @description
#' Virtual family class for network construction (kNN, sNN, Delaunay, ...).
#' Packages defining network methods create their own child classes, passed
#' alongside the data to [createNetwork()]. Network constructors return a
#' graph (edges and optionally weights / distances), distinguishing them from
#' analysis-stage operations such as [processData()], [filterData()],
#' [reduceData()], and [analyzeData()].
#' @slot param list. Named parameters to use with the intended network
#' operation. Accessed and updated via the `$` operator.
#' @exportClass networkParam
setClass("networkParam", contains = "VIRTUAL", slots = list(param = "list"))

# ** spatAutoCorParam ####

#' @title Spatial autocorrelation parameter family
#' @name spatAutoCorParam-class
#' @description
#' Virtual family class for methods that test each feature for spatial
#' autocorrelation (spatially variable features). Each engine is a concrete
#' subclass with an [analyzeData()] method that returns a `data.table` with
#' one row per tested feature and at least the columns `feats`, `statistic`,
#' `p.value` and `adj.p.value`; engines may add their own columns. Giotto
#' provides Moran's I, Geary's C and binSpect (see `Giotto::spatAutoCorParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass spatAutoCorParam
setClass("spatAutoCorParam", contains = c("VIRTUAL", "analyzeParam"))

# ** markersParam ####

#' @title Marker feature parameter family
#' @name markersParam-class
#' @description
#' Virtual family class for methods that find marker features of groups of
#' cells. Each engine is a concrete subclass with an [analyzeData()] method.
#' The family has no shared result table yet: see each engine's help page.
#' Giotto provides scran and Gini markers (see `Giotto::markersParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass markersParam
setClass("markersParam", contains = c("VIRTUAL", "analyzeParam"))

# ** cccParam ####

#' @title Cell-cell communication parameter family
#' @name cccParam-class
#' @description
#' Virtual family class for methods that infer cell-cell communication
#' (ligand-receptor interactions between cell types). Each engine is a
#' concrete subclass with an [analyzeData()] method. The family has no shared
#' result table yet: see each engine's help page. Giotto provides lrmap (see
#' `Giotto::cccParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass cccParam
setClass("cccParam", contains = c("VIRTUAL", "analyzeParam"))

# ** spatialDomainParam ####

#' @title Spatial domain parameter family
#' @name spatialDomainParam-class
#' @description
#' Virtual family class for methods that find spatial domains: cluster labels
#' that use the cells' spatial neighbours (a spatial network or grid) as well
#' as their values. Each engine is a concrete subclass with a
#' [clusterData()] method that returns a `data.table` with the columns
#' `cell_ID` and `cluster`; to run from a `giotto` object, an engine also
#' defines `clusterData()` on `giotto`, which reads its inputs (values and
#' spatial network) and returns the same table. Unlike the
#' `bluster::BlusterParam` classes, which cluster the rows of a matrix, these
#' need the spatial context. Giotto provides HMRF (see `Giotto::hmrfParam()`).
#' @slot param list. Named parameters, accessed and updated with `$`.
#' @exportClass spatialDomainParam
setClass("spatialDomainParam", contains = "VIRTUAL",
    slots = list(param = "list"))
