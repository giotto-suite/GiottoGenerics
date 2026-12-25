# GiottoGenerics 0.2.0

## new
- Param classes declare themselves with a `paramInfo()` method returning `declareParam()`: a method name for the family's selector, a label, a description and the constructor. `paramDeclarations()` lists the declarations of loaded packages, `availableParams()` those of installed packages, `paramFrom()` makes a param by family and method name, and `validateParam()` checks a declaration, including settings a constructor holds but does not take as arguments.
- A declaration can hand over an internal constructor as a function, with `entry` naming the exported family constructor that reaches it; `paramCall()` writes the call that makes a param, through that entry, with every setting. `paramFrom()` loads the package named in a qualified method, and `availableParams()` reads packages that are not loaded from a cache kept per version.
- `newParam()` makes a param object from its constructor's arguments, so a constructor no longer copies them into the `param` list one by one.
- Every param family has `x[]` and `x[] <- value` for the whole `param` list, as `processParam` had.

# GiottoGenerics 0.1.0

## new
- First release. Holds the verb generics (`processData()`, `filterData()`, `reduceData()`, `clusterData()`, `analyzeData()`, `createNetwork()`) and the param family classes with their `$` accessors, moved from GiottoClass, which no longer exports them. An engine package can extend a family by depending on GiottoGenerics alone.
