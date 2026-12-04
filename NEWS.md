# ospsuite (development version)

## Breaking changes

- In `dataSetsFromDataFrame()`, a column `outputPath` now fills `DataSet$outputPath`, which is stored as the meta data entry `OutputPath`. Previously, it was added as a meta data entry `outputPath`, so `ds$metaData$outputPath` now returns `NULL`; use `ds$outputPath` instead. Blank values in this column are ignored, and numbers are converted to text (#1821).

## New features

- `DataSet` has a new field `subjectCount` for the number of subjects from which aggregated observed data (mean values with a standard deviation or geometric standard deviation) are calculated. `loadDataSetsFromExcel()` reads it from a column `Subject count` of the Excel file when this column is mapped in the importer configuration (#2060, #2063).
- `dataSetToDataFrame()` and `dataSetToTibble()` return a new column `subjectCount`, and `dataSetsFromDataFrame()` reads this column back into `DataSet$subjectCount`. The meta data entry "Subject count" does not appear as an additional meta data column. The new column comes after `lloq`, so the meta data columns move one position to the right. `rbind()` of these data frames with data frames created by an earlier version fails because of the new column; use `dplyr::bind_rows()` instead (#2060).
- `DataCombined$toDataFrame()` and `calculateResiduals()` return a new column `subjectCount` with the number of subjects of each observed data set. It is `NA` for simulated data and for data sets without a number of subjects, and `DataCombined$setDataTransformations()` does not change it (#2060).
- `DataSet` has a new field `outputPath` for the path of the simulation output that the observed data belongs to. It is stored as the meta data entry `OutputPath`, which PK-Sim and MoBi version 13 or later use to map observed data automatically to the output with exactly this path. It is `NULL` when not set, and `print()` shows it when it is set. `loadDataSetsFromExcel()` reads it from a grouping column `OutputPath` (#1821).
- `dataSetsFromDataFrame()` reads `DataSet$outputPath` from the meta data column `OutputPath` returned by `dataSetToDataFrame()` or from a column `outputPath`. If both columns hold a path for a data set, `OutputPath` is used (#1821).
- `DataImporterConfiguration` has a new field `errorTypeColumn`, the name of a column of the Excel file that defines the error type (arithmetic or geometric standard deviation) of each data set. `loadDataSetsFromExcel()` accepts the values `ASD`, `ArithmeticStdDev` and `Arithmetic Standard Deviation` for an arithmetic standard deviation, and `GSD`, `GeometricStdDev` and `Geometric Standard Deviation` for a geometric standard deviation (not case-sensitive, spaces before and after a value are ignored). Data sets without a value in this column get the error type that is defined in the `$errorType` property of the `DataImporterConfiguration`. Unknown values, or more than one error type in one data set, make the import fail (#2066).

## Minor improvements and bug fixes

- `plotTimeProfile()` now assigns primary and secondary axes according to the selected units instead of the order of the input rows.
- `convertUnits()`, `calculateResiduals()` and the plot functions keep a `.rowId` column of the input data unchanged. Previously the unit conversion used this column for its internal row ordering: the rows were sorted by it instead of keeping the input order, and the column was removed.
- `convertUnits()`, `calculateResiduals()` and the plot functions now share the same internal unit selection and unit conversion. Consequently, all three produce the same units, dimensions and residuals for the same data: `convertUnits()` with data of several y dimensions now selects a target unit per dimension (concentration dimensions merged) instead of applying one y unit to all of them and failing; a user-specified `yUnit` is applied to the y dimension it belongs to, also when that dimension is reached through a conversion (e.g. a mass unit for molar data with a molecular weight); the `yDimension` column is updated only where the conversion crossed dimensions — a dimension that supports the target unit keeps its name; and the rows of the converted data keep their original order. `calculateResiduals()` selects the target units from all datasets, as the residual plot functions do, so the same data no longer gives residuals in different units, but only the pairable datasets are converted: unpaired datasets of another y dimension no longer make the call fail. Like the residual plot functions, `calculateResiduals()` raises an error when the pairable data contains more than one y dimension. Data without a `molWeight` column (e.g. raw plot data) is converted as long as no conversion between mass and molar units is required (#2049).
- `loadDataSetsFromExcel()` no longer fails with `System.NullReferenceException` for an importer configuration created with `DataImporterConfiguration$new()` whose naming pattern was never read or set. A new configuration now has the naming pattern `{Source}.{Sheet}` from the start (#2063).
- `DataSet` no longer offers the methods `get()`, `set()`, `call()`, `getStaticMethods()`, `getProperties()` and the other methods of `rSharp::NetObject`. These methods always failed with `System.NullReferenceException`, because a `DataSet` is not itself a .NET object. Use them on the underlying object instead, e.g. `dataSet$dataRepository$getProperties()` (#2076).
- Setting `errorUnit` of a `DataImporterConfiguration` created by `createImporterConfigurationForFile()` no longer fails with `attempt to apply non-function` when the error column has no dimension, for example when the error type was detected as geometric. The error column then gets the dimension of the measurement column (#2066).
- When `loadDataSetsFromExcel()` is called with the `sheets` argument and the import fails, for example because of an unknown error type, the sheets of the importer configuration are now restored. Previously the configuration kept the sheets from the `sheets` argument, so a later call without `sheets` loaded the wrong sheets (#2066).
- `loadDataSetsFromExcel()` now imports a geometric standard deviation whose unit is read from a column (`isMeasurementUnitFromColumn = TRUE`) as dimensionless values, as written in the file. Previously the import failed with `Wrong Dimension for GeometricStdDev` (#2075).
- `plotTimeProfile()` and the other plot functions based on `{ospsuite.plots}` accept a `yUnit` or `y2Unit` from a dimension that the data can be converted to. For example, simulated results in a molar concentration unit can now be plotted in a mass concentration unit such as `ng/l`, using the molecular weight of the molecule. Previously this failed with `Assertion on 'yUnit' failed: Must be element of set`. A unit that cannot be converted still gives an error (#2064).
- `StandardOntogeny` now includes `CES1` and `ABCB1` (P-gp), so these ontogenies can be selected via `MoleculeOntogeny` in `createIndividual()` / `createPopulation()`.
- `DataCombined$setDataTransformations()` no longer multiplies geometric standard deviations (`DataErrorType$GeometricStdDev`) by the y scale factor. A geometric standard deviation is a dimensionless factor, so geometric error bars in plots and the error weights that `{ospsuite.parameteridentification}` takes from `yErrorValues` now stay correct after scaling. When a y offset other than `0` is applied, each geometric standard deviation (GSD) is adjusted to `GSD^(y / (y + yOffset))`, where `y` is the y value before the transformation. This approximates the spread of the shifted values on the log scale. Where the raw or the shifted value is not positive, the GSD is set to `NA` with a warning. With a negative y scale factor, the sign of the values is reversed, so the GSD is set to `NA` with a warning as well. See `vignette("data-combined")` for the limits of this approximation (#2046).
- `DataCombined$setDataTransformations()` now transforms the LLOQ like the y values, `(lloq + yOffset) * yScaleFactor`. Previously the `lloq` column kept its raw value, so after a y offset or scale factor, LLOQ lines in plots were drawn at the wrong level and the `lloq` column in `toDataFrame()` and `calculateResiduals()` no longer matched the y values. With a negative y scale factor, the LLOQ is set to `NA` with a warning. An offset can make the LLOQ zero or negative. The value is kept, so values below the LLOQ stay below it, but a warning says that it cannot be shown on a log scale and that LLOQ-based censoring, e.g. in `{ospsuite.parameteridentification}`, is not defined for it. `toDataFrame()` returns the transformed LLOQ; the original LLOQ remains available as `DataSet$LLOQ` (#2046).

# ospsuite 13.0.1

## Breaking changes

- **.NET 10 runtime is now required** (previously .NET 8). The bundled assemblies in `inst/lib` target `net10.0`; on older runtimes the package fails to load with `System.Reflection.ReflectionTypeLoadException`. See the rSharp prerequisites links in the README for installation instructions on Windows and Linux.
- **rSharp 2.0.0 or later is now required.** Update it before installing ospsuite, for example with `pak::pak("Open-Systems-Pharmacology/rSharp")`.
- `createIndividual()` and `createPopulation()` will not work with models developed prior to version 13.
The reason is that in v13, the absorption model has been refined, adding new parameters.
To be able to use creation of individuals or populations with earlier models, the user has to re-create the models from snapshot with the latest PK-Sim version.
If no original PK-Sim project or snapshot are available, the user should use the latest version 12 of the R package.
- `SimulationRunOptions$checkForNegativeValues` field has been removed, as well as the `checkForNegativeValues` argument of `SimulationRunOptions$new()`. The property is now on `SolverSettings` and accessible via `simulation$solver$checkForNegativeValues`. Passing `checkForNegativeValues` to `SimulationRunOptions$new()` now fails with an `unused argument` error (#2010).
- The `{tlf}` package is no longer a dependency of `ospsuite` and has been removed entirely. All `{tlf}`-based plotting functions have been removed: `plotIndividualTimeProfile()`, `plotPopulationTimeProfile()`, `plotObservedVsSimulated()`, `plotResidualsVsTime()`, and `plotResidualsVsSimulated()`, along with the `DefaultPlotConfiguration` class and the re-exported `plotGrid()` and `PlotGridConfiguration`. Use the `{ospsuite.plots}`-based equivalents instead: `plotTimeProfile()`, `plotPredictedVsObserved()`, `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, and `plotQuantileQuantilePlot()` — see `vignette("plotting-with-ospsuite-plots")`, which is now the primary plotting guide. The `scaling = "identity"` alias of `addResidualColumn()` and `calculateResiduals()` is kept for backward compatibility with scripts that passed `tlf::Scaling$identity` (#1739).


## Major changes

- Added MoBi project support: load `.mbp3` projects, query modules, individuals, expression profiles, and simulations, and assemble simulations from project building blocks. New classes `MoBiProject`, `MoBiModule`, `SimulationConfiguration`, `MoleculesBuildingBlock`, and `IndividualBuildingBlock`, plus helpers for creating and saving Initial Conditions, Parameter Values, Individual, and Expression Profile building blocks. The main entry points are `loadMoBiProject()` to load a project, `loadModuleFromPKML()` and `loadBuildingBlockFromPKML()` to load modules and building blocks from `.pkml` files, and `createSimulationConfiguration()` followed by `createSimulations()` to assemble simulations from building blocks. New enums `BuildingBlockTypes`, `MoleculeType`, `IndividualDiseaseStates`, `MergeBehavior`, `PartitionCoefficientMethods`, `CellularPermeabilityMethods`, `ExpressionProfileCategories`, and `CalculationMethodCategories` support working with these objects. See `vignette("mobi-projects")` for an end-to-end walkthrough.

## Minor improvements and bug fixes

- A `Simulation` object now has a `population` field: assign a `Population` with `simulation$population <- myPopulation` to make it a population simulation, and read it back with `simulation$population`. Assigning `NULL` switches the simulation back to an individual simulation. The read-only `simulation$isPopulation` field reports whether a simulation will be run for a population. This is an alternative to passing `population` to `runSimulations()` (which continues to work unchanged) and makes it possible to run several population simulations in a single `runSimulations()` call. See `vignette("create-run-population")` (#1987).
- Added `createSimulations()` to create one or several simulations from a named list of `SimulationConfiguration` objects in a single call, which builds them in parallel. A configuration that cannot be created is reported as a warning and its entry in the returned list is `NULL`; pass `stopIfFails = TRUE` to raise an error instead (#2024).
- Added `loadSimulationsFromSnapshot()` to load simulations stored in a PK-Sim snapshot file as `Simulation` objects, optionally filtering by simulation name (#1929). Requesting a name that is not in the snapshot raises an error; pass `ignoreIfNotFound = TRUE` to return `NULL` for missing names instead. See `vignette("snapshots")` for an overview of the snapshot helpers. Note: MoBi snapshots are not yet supported.
- New functions `projectToSnapshot()` and `snapshotToProject()` convert between OSP project files and snapshots. `projectToSnapshot()` takes PK-Sim (`.pksim5`) and MoBi (`.mbp3`) project files and writes snapshot files (`.json`); `snapshotToProject()` takes PK-Sim and MoBi snapshot files (`.json`) and writes the matching project file (`.pksim5` or `.mbp3`). The application is detected from the file extension when converting a project and from the snapshot itself when converting a snapshot; the `application` argument overrides the detection, and a single call may mix files from both applications. Inputs that would be converted to the same output file, such as `model.pksim5` and `model.mbp3`, are rejected, as are inputs that share a file name, such as `snapshots/a/model.json` and `snapshots/b/model.json` (#1973, #1974).
- `runSimulationsFromSnapshot()` now raises an error when two input files share a name, for example `snapshots/a/model.json` and `snapshots/b/model.json`. All inputs are gathered into a single folder first, so previously the second file replaced the first and was silently processed in its place.
- `runSimulationsFromSnapshot()` now validates the `exportJSON` argument like the other export flags. Previously a non-logical value (e.g. `exportJSON = "TRUE"`) was silently treated as `FALSE` and no JSON was exported.
- Plotting wrappers based on `{ospsuite.plots}` now expose `watermark` and `watermarkFormat` as explicit function arguments (instead of only via `...`) in `plotTimeProfile()`, `plotPredictedVsObserved()`, `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, and `plotQuantileQuantilePlot()`. `plotTimeProfile()`, `plotPredictedVsObserved()` and `plotResidualsVsCovariate()` also expose `showLLOQ` (#2069).
- Simulations returned by `loadSimulationsFromSnapshot()` now carry their individual and module snapshots, so `saveSimulation()` writes a `.pkml` that can be converted back into a MoBi module. Previously these snapshots were empty because only PK-Sim's desktop export filled them (#2029).

# ospsuite 12.4.5

## Minor improvements and bug fixes

- `{ospsuite}` 12.4.x now requires `{rSharp}` 1.2.3 or older, which runs on .NET 8. Newer `{rSharp}` versions use .NET 10, with which `loadSimulation()` and the other functions that read or write observed data in `.pkml` files fail. If `library(ospsuite)` reports that a newer `{rSharp}` is installed, run `pak::pak("Open-Systems-Pharmacology/rSharp@v1.2.3")` or upgrade to `{ospsuite}` 13.

- `DataCombined$toDataFrame()` now returns the `name` and `group` columns as factors whose levels follow the order in which datasets (and groups) were added. As a result, plots built from `DataCombined` objects (`plotTimeProfile()`, `plotPredictedVsObserved()`, `plotResidualsVsCovariate()`, etc.) now display legend entries in the order `DataSet` and `SimulationResults` objects were added, rather than in alphabetical order. This also keeps `name`- and `group`-based legends consistent in observed-vs-predicted plots, where the two variables may otherwise diverge (#1241).

# ospsuite 12.4.4

## Minor improvements and bug fixes

- `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, and `plotQuantileQuantilePlot()` now include the data unit in the y-axis label for `residualScale = "linear"` (e.g. `"residuals [µmol/l]"`). For `"log"` and `"ratio"` scales the residuals are dimensionless and no unit is shown. An empty-string unit (dimensionless data such as fractions) no longer produces empty brackets `[]` in the label.

- `ospsuite` now installs and loads even when its native libraries or the .NET runtime cannot be initialised (for example on build machines that lack a compatible `libxml2` or the .NET runtime), instead of failing at load time. The reason is reported when the package is attached and raised with an actionable message on the first call into the .NET API. Vignette code that requires the runtime is only executed when it is available. Together this allows the package to be built, checked, and resolved as a dependency in environments without a working runtime.

- `library(ospsuite)` no longer changes the global `ggplot2` theme and geom defaults: the `{ospsuite.plots}`-based plotting functions (`plotTimeProfile()`, `plotPredictedVsObserved()`, `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, `plotQuantileQuantilePlot()`) now style each plot individually, and the styling of unrelated plots in the session is left untouched. As a consequence, the appearance of the deprecated `{tlf}`-based plotting functions may change slightly, since they no longer inherit the global theme (#1968).

- Added `isSupportedUnit()` and `validateIsNamedList()` helper functions to the exported API.

- Added `dataCombinedAciclovir`, a pre-built `DataCombined` object combining simulated and observed aciclovir data, exported for use in examples, vignettes, and tests.
- `loadDataSetsFromExcel()` now treats an empty `sheets` vector (`character(0)`) the same as `sheets = NULL`, falling back to the configuration/all-sheets logic instead of overriding with no sheets.
- `plotIndividualTimeProfile()` and `plotPopulationTimeProfile()` now produce a stable legend entry order when `showLegendPerDataset = TRUE`; previously the order of the dataset-name legend entries could vary between sessions.

- `convertSnapshot()` is soft-deprecated in favor of two dedicated functions: `snapshotToProject()` (snapshot `.json` -> project) and `projectToSnapshot()` (project -> snapshot `.json`). `convertSnapshot()` still works but issues a deprecation warning and will be removed in a future release.

# ospsuite 12.4.3

## Major changes

- Computational core libraries updated to match OSPS Version 12 update 3 release.

## Minor improvements and bug fixes

- `plotPredictedVsObserved()` and `plotResidualsVsCovariate()` gain a `showLegendPerDataset` argument (`"none"`, `"observed"`, `"all"`, default `"all"`) to differentiate observed datasets within a group by point shape, consistent with `plotTimeProfile()` (#1839).
- `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, and `plotQuantileQuantilePlot()` now compute residuals consistently with `calculateResiduals()`, producing `NaN` with a warning for zero or negative values on the log scale instead of extreme values (#1713).
- `plotTimeProfile()` now defaults to `showLegendPerDataset = "all"`, showing individual dataset names for both observed and simulated data by default (#1844).
- `DataSet$setValues()` and plotting functions (`plotTimeProfile()`, `plotPredictedVsObserved()`, `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, `plotQuantileQuantilePlot()`) now warn and replace negative `yErrorValues` with `NA` instead of silently accepting them (#1756).
- Fixed `plotPredictedVsObserved()` error bar mapping: when `predictedAxis = "x"`, error bars are now correctly placed on the y-axis (#1715).

# ospsuite 12.4.2

## Major changes

- Added five new plotting functions powered by `{ospsuite.plots}`: `plotTimeProfile()`, `plotPredictedVsObserved()`, `plotResidualsVsCovariate()`, `plotResidualsAsHistogram()`, and `plotQuantileQuantilePlot()`. These functions accept `DataCombined` objects or data frames and handle mixed error types and unit conversion directly, without requiring data preprocessing (#1652).
- The `{tlf}`-based plotting functions `plotIndividualTimeProfile()`, `plotPopulationTimeProfile()`, `plotObservedVsSimulated()`, `plotResidualsVsTime()`, and `plotResidualsVsSimulated()` are now soft-deprecated in favor of the `{ospsuite.plots}`-based equivalents and will be removed in version 14.0. (\#1739)

## Minor improvements and bug fixes

- Fixed `validateDimension()` error message not showing the actual dimension name (#1822).
- Plotting functions based on {ospsuite.plots} now produce a warning and return `NULL` when `DataCombined` has no plottable entries (#1709).
- Updated `{ospsuite.plots}` option key references to match camelCase naming convention (e.g., `watermarkEnabled`, `defaultPercentiles`) (\#1818).
- Added `addResidualColumn()` to unify residual computation across `calculateResiduals()` and the residual plot functions. Supports `"log"`, `"linear"` (or `"lin"`), and `"ratio"` scaling. For log scaling, zero or negative values now produce `NaN` with a warning instead of an epsilon-based approximation (\#1713).
- Plotting functions now document all passable `...` arguments via `@inheritDotParams`, improving IDE autocompletion for `plotPredictedVsObserved()` and `plotResidualsAsHistogram()` (\#1817).
- Added `dataSetsFromDataFrame()` function that creates a list of `DataSet` objects from a `data.frame` with the same structure as returned by `dataSetToDataFrame()`. This is the inverse operation of `dataSetToDataFrame()` and allows creating `DataSet` objects from data frames without requiring an Excel file. (\#1495)
- Added `populationFromDataFrame()` function to create a `Population` object from a data.frame, the reverse of `populationToDataFrame()`. If no `IndividualId` column is present, sequential IDs are automatically generated. (\#1807)
- `loadDataSetsFromExcel()` now accepts a `sheets` parameter to specify which sheets to load. When `sheets = NULL` (default), the function uses sheets defined in the importer configuration. If the configuration has no sheets defined, all sheets are loaded. When `sheets` is a character vector, those specific sheets are loaded, overriding any sheets in the configuration. The `importAllSheets` parameter is now deprecated and will be removed in version 14 (\#1760).
- `toDisplayUnit()` now accepts an optional `unit` parameter to specify the source unit of the values, consistent with `toUnit()` and `toBaseUnit()` functions. When not specified, values are assumed to be in base unit (maintaining backward compatibility). (\#1762)
- `addOutputs()` and `setOutputs()` now throw an error by default when the provided path is not found. This behavior can be disabled by setting `stopIfNotFound = FALSE` (\#1734).
- `ospUnits$Dimensionless$Unitless` and `ospUnits$Fraction$Unitless` now return an empty string `""` instead of the literal string `"Unitless"` (\#1754).
- Added read-only `valueOrigin` property to `Quantity` class (including `Parameter` and other derived classes) to access the value origin from the underlying .NET object. This is useful for generating automated reports that track parameter value provenance (\#1751).
- `createImporterConfigurationForFile()` now automatically sets the `sheets` attribute when a `sheet` parameter is provided, eliminating the need to manually set it before using `loadDataSetsFromExcel()` (\#1755).
- Fixed `getSteadyState()` to correctly apply `lowerThreshold` for both positive and negative values. The threshold now filters values in the interval `[-lowerThreshold, lowerThreshold]` instead of only values below the threshold (\#1792).
- `runSimulations()` now throws an error if any simulation has no output selections defined, instead of silently returning empty results. (#1404)
- `exportResultsToCSV()` now validates that the input is a single `SimulationResults` object and rejects lists of results, preventing downstream .NET interop failures (\#1752).

# ospsuite 12.4.1

## Breaking changes

- R version >=4.4 is required
- ospsuite.utils version >=1.10.0 is required
- This package no longer re-exports `%||%`. `ospsuite::%||%` will not work.

## Major changes

- Computational core libraries updated to match OSPS Version 12 update 2 release.

## Minor changes

- Using native operator `%||%` instead of importing from the `ospsuite.utils` package.

# ospsuite 12.4.0

## Major changes

- Added support for macOS (both Intel and Apple Silicon architectures). (\#1621)

## Deprecations

- `checkForNegativeValues` parameter in `SimulationRunOptions$new()` is deprecated. Use `sim$solver$checkForNegativeValues` instead.
The parameter is still accepted but will issue a deprecation warning. The property has moved from `SimulationRunOptions` to `SolverSettings`
to align with .NET binaries changes.

## Minor improvements and bug fixes

- Added optional `names` parameter to `dataSetToTibble()` function to support custom naming of datasets.
This is particularly useful when multiple datasets have the same original name.
The naming logic has been moved from the private `.dataSetToDataFrame()` method in `DataCombined`
to `dataSetToTibble()` for better code reuse and maintainability. (\#1627)

# ospsuite 12.3.2

## Minor improvements and bug fixes

- OSPSuite binaries were updated to match OSPSuite v12.1 release.

# ospsuite 12.3.1

## Minor improvements and bug fixes

- Fixed tests expectations for better compatibility with latest version of
  `{ospsuite.utils}` package. (\#1570)
- Revised "get started" (https://www.open-systems-pharmacology.org/OSPSuite-R/articles/ospsuite.html) documentation page to make it more accesible to new users. (\#1571)

# ospsuite 12.3.0

## Breaking changes

- `{ospsuite}` now requires `{ospsuite.utils}` version \>= 1.7.0.
- Classes `SimulationBatchRunValues` and `SimulationBatchOptions` are not exported any more.
  They should not be used directly.

## Major changes

- `DataImporterConfiguration` now supports getting and setting of the Lower Limit
  of Quantification (LLOQ) column name via
  a new field `lloqColumn`. If the column name is not set (value `NULL`), LLOQ values
  will be imported from the measurement column if values are written in the form '< xxx' (e.g., '<0.001').
  Otherwise, the values will be imported from the specified column (\#722)

## Minor improvements and bug fixes

- Added `showLegendPerDataset` parameter to `plotIndividualTimeProfile()` and `plotPopulationTimeProfile()` to optionally display separate legend entries for each dataset. This is experimental.
- Improved print outputs for all classes
- Classes do not inherit from the deprecated `Printable` class from the `{ospsuite.utils}` package.
- Print methods for all classes are now implemented using the `ospPrint\*` functions
  introduced in version 1.6.2. of the `{ospsuite.utils}` package.
- `ParameterRange$printValue()` is deprecated. Use `getPrintValue()` in conjunction with a print method of your choice.
- Private method `Quantity$printQuantity()` removed. `Quantity$printValue()` and `Quantity$printQuantityValue()` are
  deprecated. Use `getPrintValue()` in conjunction with a print method of your choice.
- `SnapshotParameter$printValue()` is deprecated. Use `getPrintValue()` in conjunction with a print method of your choice.
- Added snapshot tests for all print methods.
- `calculateResiduals()` for `DataCombined` now supports full pairwise residual
  computation between multiple observed and simulated datasets within a group.
- The `name` property of a `Simulation` can now be changed (#1245)
- `calculateResiduals` now handles single-point simulated datasets via direct
  x-value matching instead of interpolation. Unmatched observed x-values return
  `NA` (#1559).

# ospsuite 12.2.0

## Major Changes

- New `runSimulationsFromSnapshot()` to run simulations from `.json` snapshots files,
- New `convertSnapshot()` to convert project snapshots between `.json` and `.pksim5` files.
- New `getMolWeightFor()` to retrieve molecular weight for molecule of `Quantity`.

# ospsuite 12.1.0

## Major Changes

- The package fully supports Linux.
- The package loses dependency `{rClr}` and gains `{rSharp}`.
- The package does not require a local installation of PK-Sim any more. All required
  dependencies are shipped with the package.

# ospsuite 12.0.0

## Breaking Changes

- The single argument of the `getBaseUnit()` function is now named
  `quantityOrDimension` (was `dimension` previously). It can now use objects
  of class `Quantity` as inputs, to be consistent with the `toBaseUnit()`
  function.

## Major Changes

- The package gains `{openxlsx}` and `{lifecycle}` dependencies.
- Added a function `getSteadyState()` to calculate steady state values for
  simulations. This function is of particular use for models of endogenous
  substrates, where changing a parameter value (e.g., the production rate)
  will change the steady-state values of the substrate. The steady-state is
  considered to be the last values of the molecules amounts and state variable
  parameters in the simulation with sufficiently long simulation time, i.e.,
  where the rates of the processes do not (significantly) change. The
  steady-state is NOT analytically calculated or estimated in any other way
  than simulating for the given time.
- Added a function `exportSteadyStateToXLS()` to export steady state values
  calculated for one simulation using the `getSteadyState()` to an Excel file
  that can be imported in MoBi.
- Lower limit of quantification (LLOQ) is plotted as dotted lines for
  `plotIndividualTimeProfile()` and `plotPopulationTimeProfile()`.
- `plotPopulationTimeProfile()` provides two new aggregations methods:
  `arithmetic` and `geometric` average and the ability to chose the number of
  standard deviations to display around the mean through the `nsd` argument.
- Function `calculateResiduals()` uses natural logarithm (`log()`) when
  calculating residuals with `scaling = "log"` as opposed to `log10()` as it
  was done before. This also affects figures created by
  `plotObservedVsSimulated()`, `plotResidualsVsSimulated()`, and
  `plotResidualsVsTime()`. (\#1091, \#1087).
- `plotPopulationTimeProfile()` has a new `aggregation` argument that allow
  the user to choose between quantiles, arithmetic and geometric aggregations
  of y.

## Minor improvements and bug fixes

- Named `Simulation` lists can be passed to `runSimulations()` so that the
  results are returned as a named list using the same names instead of the
  simulation id. If no name is provided, the simulation id is used as before.
  (\#1383)
- The order of columns of the data frame returned by
  `DataCombined$toDataFrame()` has changed.
- `DataCombined$toDataFrame()`
  shows the data in the order as the data sets were added and not
  alphabetically sorted.
- `DataCombined$removeGroupAssignment()` does not show a warning if specified name is
  not present in the `DataCombined`.
- `DataCombined$removeGroupAssignment()`
  does not produce an error if specified names are not unique.
- Fixed Passing font size options from plotConfiguration objects to tlf
  objects (\#1198)
- Legend now have transparent background by default and can be customized
  through new `DefaultPlotConfiguration` fields (\#1216)
- `plotObsVsPred()` now have foldDistance argument set to `NULL` by default
  (previously 2). The function will not add any fold lines on the plot by
  default but display identity line. Set this argument to `FALSE` to not draw
  any lines.
- `DefaultPlotConfiguration` has a new setting: `displayLLOQ` (default TRUE)
  to control plotting of LLOQ lines.
- `DefaultPlotConfiguration`'s `xLimits` and `yLimits` arguments are
  deprecated and replaced by `xAxisLimits` and `yAxisLimits`. Use them to zoom
  in the plot while preserving all data points. Use `xValuesLimits` and
  `yValuesLimits` to filter out data point outside of these range. More
  detailed explanations in the
  [ggplot2 coord_cartesian documentation](https://ggplot2.tidyverse.org/reference/coord_cartesian.html#ref-examples).
- `addSimulationResults` and `addDataSets` methods of the `DataCombined` class
  now support an optional `silent` argument which silences the checks for data
  set names. If you expect to replace data sets in `DataCombined` objects
  repeatedly, consider switching the parameter from the default `FALSE` value
  to `TRUE`.
- `simulationResultsToDataFrame()` is faster than before (\#1317, @Felixmil).
- `DataCombined` gets a new method `setDataTypes()` to change data types
  (observed or simulated) for existing data sets. This method is useful when
  you want to enforce a certain data type, e.g., for adding artificial data
  set as simulated results.
- New function `setOutputs()` to change outputs of `SimulationBatch` objects.
  It combines `clearOutputs()` and `setOutputs()` in one function.
- New simulations life cycle flowcharts in the
  `vignette("efficient-calculations")` vignette.
- New internal function `.setEndSimulationTime()` to set the end time of the
  simulation. The function will either extend or shorten the simulation time to the specified end time.
- Using `runSimulation()` is now soft deprecated in favor of `runSimulations()`.

# ospsuite 11.1.197

## Major Changes

- Adds new visualization functions:
  - `plotObservedVsSimulated()` for observed versus simulated data scatter plot.
  - `plotResidualsVsTime()` for time versus residuals data scatter plot.
  - `plotResidualsVsSimulated()` for simulated versus residuals data scatter plot.

- Adds new helper functions to work with `DataCombined` objects:
  - `convertUnits()` to convert datasets in `DataCombined` to common units.
  - `calculateResiduals()` to calculate residuals for datasets in `DataCombined`.

- The class `SimulationBatch` gets a new property `id`.

- The output of `runSimulationBatches()` is now a named list with names being
  the ids of `SimulationBatch`.

- `calculateResiduals()` now uses `log(base = 10)` for calculation of
  residuals in logarithmic scale instead if `log(base = exp(1))`
- `calculateResiduals()` does also return residuals for entries where
  simulated or observed value is 0 in logarithmic scale. These values were
  ignored in previous versions. If the observed or simulated value is zero or
  negative, it is replaced by an arbitrary small value
  `getOSPSuiteSetting("LOG_SAFE_EPSILON")` (1e-20 by default).

## Minor improvements and bug fixes

- `SimulationBatch$addRunValues()` will throw an error when any start value is
  `NaN`.
- `SimulatioBatch` gets methods `getVariableParameters()` and
  `getVariableMolecules()` that return list of parameter resp. molecule paths
  that are defined variable.

# ospsuite 11.0.123

## Breaking changes

- Signature for `toUnit` function has changed. `molWeight` is now the fifth,
  while `sourceUnit` is the fourth parameter (\#837).

- `DataImporterConfiguration`: fields `timeUnitFromColumn` and
  `measurementUnitFromColumn` are renamed to `isTimeUnitFromColumn` and
  `isMeasurementUnitFromColumn`

- The constructor for `DataImporterConfiguration` does not accept a path to a
  configuration file any more. Use the function
  `loadDataImporterConfiguration()` to create a configuration object from a
  file.

- The constructor for `DataSet` objects requires a `name` argument.

- All `validate*()` helper functions and `"%||%"` infix operators are no
  longer exported. Please have a look at the new utility package, from which
  these functions are now exported:
  <https://www.open-systems-pharmacology.org/OSPSuite.RUtils/>.

- The `pkAnalysesAsDataFrame()` function changes column data types for
  `QuantityPath`, `Parameter`, and `Unit` from `factor` to `character`
  (\#673).

## Major Changes

- Adds new `DataCombined` class that combines observed data (`DataSet`) and
  simulated data (`SimulationResults`) into a single object. Especially
  important is the `$toDataFrame()` method of this object that returns a data
  frame containing combined data from observed and simulated data, which can
  be further used for visualizations or other analysis.

- Adds new visualization functions:

- `plotIndividualTimeProfile()` and `plotPopulationTimeProfile()` to create
  time-profile plots.

- Adds a new class `DefaultPlotConfiguration` to provide plot configurations
  for plotting functions.

- Adds `simulationResultsToDataFrame()` function to convert
  `SimulationResults` objects into a data frame.

- All `*ToDataFrame()` functions also get `*ToTibble()` variants to extract a
  tibble data frame instead of a classical data frame.

- Following functions are marked for deprecation and will be removed in future
  releases:
  - `pkAnalysesAsDataFrame()` is now `pkAnalysesToDataFrame()`
  - `populationAsDataFrame()` is now `populationToDataFrame()`

# ospsuite 10.0

Version compatible with the OSPSuite V10.

## Major Changes

- Enable Batch Simulation Run (\#444).
- Export of population to CSV (\#423).
- Support aging data for population calculation (\#295).
- Enums to look up units and dimensions (\#478).
- Support R4 (\#531).
- extend setParameterValuesByPath function (\#541).
- DataSet: load from PKML (\#575).
- Efficient calculations, see [this
  vignette](https://www.open-systems-pharmacology.org/OSPSuite-R/articles/efficient-calculations.html).

## Minor improvements and bug fixes

- Cannot calculate PK-Parameters of a population when one individual
  simulation failed (\#436).
- Usability issue when creating a population (\#473).
- Unnecessary Debug output in some plot tasks (\#503).
- uniqueEntities: Error when passing only one entity (\#515).
- R-Toolbox bug? getAllParametersMatching(). (\#428).
- Add CL parameter to the list of StandardPKPArameters (\#582).
- toBaseUnit and toUnit should support null as input (and return null).
  (\#583).
- ospsuite::toBaseUnit should be case insensitive (\#614).
- Integer variables not handled by some functions (\#553).

# ospsuite 9.0

- Version compatible with the OSPSuite V9.
- Initial Release


<!-- Section Template

## Breaking changes

## Major changes

## Minor improvements and bug fixes

-->
