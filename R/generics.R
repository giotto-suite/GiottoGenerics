# Verb generics ####
# Split by return contract (GiottoClass adr/0003): the generic a method is on
# says what it returns, whichever engine the param picks. Methods for a data
# representation and an algorithm are attached from the packages that know
# them; none are defined here.

#' @title Data Processing
#' @name processData
#' @description Generic for processing an object containing measured values
#' into the same shape: a matrix in, a matrix out. Methods for containers
#' such as a `giotto` object are defined where the container is, and say
#' there how they read their input and where the result goes.
#' @param x a data object
#' @param param a [processParam-class] inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns An object of the same class containing the processed values
#' @export
setGeneric("processData", function(x, param, ...) standardGeneric("processData"))

#' @title Data Clustering
#' @name clusterData
#' @description Generic for clustering data into groups. `param` picks the
#' method: a Bioconductor `bluster::BlusterParam` to cluster the rows of a
#' matrix, or a [spatialDomainParam-class] engine for methods that also use
#' the cells' spatial neighbours.
#' @param x a data object
#' @param param a param object naming the clustering method
#' @param ... additional arguments, for use in specific methods
#' @returns Clustering results. Exact outputs may depend on param settings
#' @export
setGeneric("clusterData", function(x, param, ...) standardGeneric("clusterData"))

#' @title Data Analysis
#' @name analyzeData
#' @description Generic for analyzing an object containing measured values,
#' producing computed outputs or summary statistics about the data rather than
#' transforming it. [spatAutoCorParam-class], [markersParam-class] and
#' [cccParam-class] are families of engines within it, each with its own
#' result.
#' @param x a data object
#' @param param a [analyzeParam-class] inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns A `data.table` of computed values or summary statistics
#' @export
setGeneric("analyzeData", function(x, param, ...) standardGeneric("analyzeData"))

#' @title Data Filter
#' @name filterData
#' @description Generic for filtering an object containing measured values,
#' producing a selection (typically a list of IDs to keep) rather than
#' transformed data or summary statistics.
#' @param x a data object
#' @param param a [filterParam-class] inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns A selection (typically a list of character ID vectors)
#' @export
setGeneric("filterData", function(x, param, ...) standardGeneric("filterData"))

#' @title Data Reduction
#' @name reduceData
#' @description Generic for reducing an object containing measured values
#' to a lower-dimensional decomposition or embedding (PCA, UMAP, tSNE,
#' ...), distinct from [processData()] (same-shape transform),
#' [analyzeData()] (summary stats), and [filterData()] (selection).
#' @param x a data object
#' @param param a [reduceParam-class] inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns A decomposition (typically a list of matrices/vectors,
#' e.g. `list(u, d, v, sdev, eigenvalues)` for PCA)
#' @export
setGeneric("reduceData", function(x, param, ...) standardGeneric("reduceData"))

#' @title Create a Network
#' @name createNetwork
#' @description Generic for constructing a network (graph) from
#' coordinates, features, or an embedding. Methods dispatch on the input
#' data class and a [networkParam-class]-inheriting object that selects
#' the algorithm (kNN, sNN, Delaunay, ...). Part of the `create<Noun>`
#' object-construction family. Distinct from analysis-stage operations
#' such as [processData()], [filterData()], [reduceData()], and
#' [analyzeData()].
#' @param x a data object
#' @param param a [networkParam-class]-inheriting object
#' @param ... additional arguments, for use in specific methods
#' @returns A network. Its concrete type depends on the method: a
#' `data.table` of edges, an `igraph`, or a store of edges on disk.
#' @export
setGeneric("createNetwork", function(x, param, ...) standardGeneric("createNetwork"))
