tolerance <- 0.0001

# load the simulation
sim <- loadSimulation(
  aciclovirSimulationPath,
  loadFromCache = TRUE,
  addToCache = TRUE
)
simData <- withr::with_tempdir({
  df <- dplyr::tibble(
    IndividualId = c(0, 0, 0, 0),
    `Time [min]` = c(0, 2, 4, 5),
    `Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood) [µmol/l]` = c(
      0,
      4,
      8,
      0
    )
  )
  readr::write_csv(df, "SimResults.csv")
  importResultsFromCSV(sim, "SimResults.csv")
})
obsData <- DataSet$new(name = "Observed")
obsData$setValues(
  xValues = c(0, 1, 3, 3.5, 4, 5, 6),
  yValues = c(0, 1.9, 6.1, 7, 8.2, 1, 0)
)
obsData$xUnit <- "min"
obsData$yDimension <- ospDimensions$`Concentration (molar)`
obsData$LLOQ <- 0.02
myDC <- DataCombined$new()
myDC$addSimulationResults(simData, groups = "myGroup")
myDC$addDataSets(obsData, groups = "myGroup")

test_that("NULL passed to the calculateResiduals function is an error", {
  expect_error(calculateResiduals(NULL))
})

test_that("An empty dataCombined object passed to the calculateResiduals function results in an error", {
  expect_error(calculateResiduals(DataCombined$new()))
})

test_that("calculateResiduals returns expected columns", {
  expected_column_names <- c(
    "group",
    "name",
    "nameSimulated",
    "xValues",
    "xUnit",
    "xDimension",
    "yValuesObserved",
    "yUnit",
    "yDimension",
    "yErrorValues",
    "yErrorType",
    "yErrorUnit",
    "lloq",
    "subjectCount",
    "yValuesSimulated",
    "residualValues"
  )

  expect_setequal(
    expected_column_names,
    colnames(calculateResiduals(myDC, scaling = "lin"))
  )
})

test_that("DataCombined objects keep LLOQ data passed from underlying DataSet objects", {
  expect_identical(
    myDC$toDataFrame()$lloq,
    c(rep(as.numeric(NA), nrow(df)), rep(0.02, length(obsData$yValues))),
    tolerance = tolerance
  )
})

test_that("calculateResiduals function keeps passes lloq data through", {
  expect_equal(
    calculateResiduals(myDC, scaling = "lin")$lloq,
    rep(0.02, 6),
    tolerance = tolerance
  )
})

test_that("calculateResiduals returns a correct vector of linear residuals on example data", {
  expect_equal(
    as.vector(calculateResiduals(myDC, scaling = "lin")$residualValues),
    c(0, 0.1000000, -0.0999999, 0.0, -0.1999998, -1),
    tolerance = 1e-5
  )
})

test_that("calculateResiduals returns a correct vector of log residuals on example data", {
  expect_warning(
    pairedData <-
      calculateResiduals(myDC, scaling = "log"),
    regexp = "NaN"
  )

  # Only rows where both observed and simulated are strictly positive remain.
  # t=0 (sim=0, obs=0) and t=5 (sim=0, obs=1) are excluded.
  expect_equal(nrow(pairedData), 4)

  # For strictly positive values, log() and logSafe() agree.
  expectedResiduals <- log(pairedData$yValuesSimulated) -
    log(pairedData$yValuesObserved)

  expect_equal(
    as.vector(pairedData$residualValues),
    expectedResiduals,
    tolerance = 1e-5
  )
})

test_that("calculateResiduals computes all observed, simulated data pairs correctly", {
  myDC$addSimulationResults(
    simData,
    groups = "myGroup",
    names = "secondSimResults"
  )
  residuals <- calculateResiduals(myDC, scaling = "lin")

  expect_setequal(
    residuals$nameSimulated,
    c(
      "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)",
      "secondSimResults"
    )
  )

  expect_equal(
    as.vector(residuals$residualValues),
    rep(c(0, 0.1000000, -0.0999999, 0.0, -0.1999998, -1), 2),
    tolerance = 1e-5
  )
})

test_that("calculateResiduals handles single-point observed and simulated datasets correctly", {
  myDataSet <- DataSet$new("myDataSet")
  myDataSet$setValues(1, 1)

  simDataSet <- DataSet$new("simDataSet")
  simDataSet$setValues(1, 1)

  myDC <- DataCombined$new()
  myDC$addDataSets(c(myDataSet, simDataSet), groups = "myGroup")
  myDC$setDataTypes(
    c("myDataSet", "simDataSet"),
    dataTypes = c("observed", "simulated")
  )

  residuals <- calculateResiduals(myDC, scaling = "lin")

  expect_equal(as.vector(residuals$residualValues), 0, tolerance = 1e-5)
})

test_that("calculateResiduals drops points when simulated dataset contains a single point with non-matching x-value", {
  myDataSet <- DataSet$new("myDataSet")
  myDataSet$setValues(1, 1)

  simDataSet <- DataSet$new("simDataSet")
  simDataSet$setValues(2, 2)

  myDC <- DataCombined$new()
  myDC$addDataSets(c(myDataSet, simDataSet), groups = "myGroup")
  myDC$setDataTypes(
    c("myDataSet", "simDataSet"),
    dataTypes = c("observed", "simulated")
  )

  residuals <- calculateResiduals(myDC, scaling = 'lin')

  expect_equal(nrow(residuals), 0)
})

# addResidualColumn ----------------

test_that("addResidualColumn adds linear residuals correctly", {
  paired <- data.frame(
    yValuesObserved = c(1, 2, 4),
    yValuesSimulated = c(1.1, 1.9, 3.8)
  )
  result <- addResidualColumn(paired, scaling = "linear")
  expect_equal(
    as.vector(result$residualValues),
    c(0.1, -0.1, -0.2),
    tolerance = 1e-6
  )
})

test_that("addResidualColumn adds log residuals correctly for positive values", {
  paired <- data.frame(
    yValuesObserved = c(1, 2, 4),
    yValuesSimulated = c(1.1, 1.9, 3.8)
  )
  result <- addResidualColumn(paired, scaling = "log")
  expected <- log(c(1.1, 1.9, 3.8)) - log(c(1, 2, 4))
  expect_equal(as.vector(result$residualValues), expected, tolerance = 1e-6)
})

test_that("addResidualColumn sets NaN and warns for log of zero values", {
  paired <- data.frame(
    yValuesObserved = c(0, 1, 2),
    yValuesSimulated = c(1, 0, 2)
  )
  expect_warning(
    result <- addResidualColumn(paired, scaling = "log"),
    regexp = messages$residualsLogNonPositive(2),
    fixed = TRUE
  )
  expect_true(is.nan(result$residualValues[1]))
  expect_true(is.nan(result$residualValues[2]))
  expect_equal(result$residualValues[3], log(2) - log(2), tolerance = 1e-6)
})

test_that("addResidualColumn sets NaN and warns for ratio with non-positive predicted values", {
  paired <- data.frame(
    yValuesObserved = c(3, 1, 2),
    yValuesSimulated = c(1, 0, -1)
  )
  expect_warning(
    result <- addResidualColumn(paired, scaling = "ratio"),
    regexp = messages$residualsRatioPredNonPositive(2),
    fixed = TRUE
  )
  expect_true(is.nan(result$residualValues[2]))
  expect_true(is.nan(result$residualValues[3]))
})


test_that("addResidualColumn adds ratio residuals correctly", {
  paired <- data.frame(
    yValuesObserved = c(2, 4, 8),
    yValuesSimulated = c(1, 2, 4)
  )
  result <- addResidualColumn(paired, scaling = "ratio")
  expect_equal(as.vector(result$residualValues), c(2, 2, 2), tolerance = 1e-6)
})

test_that("addResidualColumn supports 'lin' alias for linear scaling", {
  paired <- data.frame(
    yValuesObserved = c(1, 2),
    yValuesSimulated = c(2, 4)
  )
  result <- addResidualColumn(paired, scaling = "lin")
  expect_equal(as.vector(result$residualValues), c(1, 2))
})

test_that("addResidualColumn errors when observed column is missing", {
  paired <- data.frame(yValuesSimulated = c(1, 2))
  expect_error(
    addResidualColumn(paired, observed = "yValuesObserved", scaling = "log"),
    regexp = "Column.*yValuesObserved.*not found"
  )
})

test_that("addResidualColumn errors when predicted column is missing", {
  paired <- data.frame(yValuesObserved = c(1, 2))
  expect_error(
    addResidualColumn(paired, predicted = "yValuesSimulated", scaling = "log"),
    regexp = "Column.*yValuesSimulated.*not found"
  )
})

test_that("addResidualColumn respects custom column names", {
  paired <- data.frame(obs = c(1, 2), pred = c(1.1, 1.9))
  result <- addResidualColumn(
    paired,
    observed = "obs",
    predicted = "pred",
    residuals = "res",
    scaling = "linear"
  )
  expect_true("res" %in% names(result))
  expect_equal(as.vector(result$res), c(0.1, -0.1), tolerance = 1e-6)
})

test_that("subjectCount is passed to toDataFrame and calculateResiduals and not transformed", {
  aggregatedData <- DataSet$new(name = "Aggregated")
  aggregatedData$setValues(
    xValues = c(1, 3, 4),
    yValues = c(1.9, 6.1, 8.2),
    yErrorValues = c(0.2, 0.6, 0.8)
  )
  aggregatedData$xUnit <- "min"
  aggregatedData$yDimension <- ospDimensions$`Concentration (molar)`
  aggregatedData$subjectCount <- 12

  dataCombined <- DataCombined$new()
  dataCombined$addSimulationResults(simData, groups = "myGroup")
  dataCombined$addDataSets(aggregatedData, groups = "myGroup")
  dataCombined$setDataTransformations(
    forNames = "Aggregated",
    yOffsets = 1,
    yScaleFactors = 2
  )

  df <- dataCombined$toDataFrame()
  expect_identical(
    df$subjectCount,
    ifelse(df$dataType == "observed", 12L, NA_integer_)
  )

  residuals <- calculateResiduals(dataCombined, scaling = "lin")
  expect_identical(residuals$subjectCount, rep(12L, 3))
})

test_that("subjectCount is NA for an observed data set without a number of subjects", {
  aggregatedData <- DataSet$new(name = "Aggregated")
  aggregatedData$setValues(xValues = c(1, 3), yValues = c(1.9, 6.1))
  aggregatedData$xUnit <- "min"
  aggregatedData$yDimension <- ospDimensions$`Concentration (molar)`
  aggregatedData$subjectCount <- 12
  individualData <- DataSet$new(name = "Individual")
  individualData$setValues(xValues = c(2, 4), yValues = c(4.2, 8.1))
  individualData$xUnit <- "min"
  individualData$yDimension <- ospDimensions$`Concentration (molar)`

  dataCombined <- DataCombined$new()
  dataCombined$addSimulationResults(simData, groups = "myGroup")
  dataCombined$addDataSets(
    list(aggregatedData, individualData),
    groups = "myGroup"
  )

  df <- dataCombined$toDataFrame()
  observed <- df[df$dataType == "observed", ]
  expect_identical(
    observed$subjectCount,
    ifelse(observed$name == "Aggregated", 12L, NA_integer_)
  )

  residuals <- calculateResiduals(dataCombined, scaling = "lin")
  expect_identical(
    residuals$subjectCount,
    ifelse(residuals$name == "Aggregated", 12L, NA_integer_)
  )
})

test_that("toDataFrame has a subjectCount column with NA when only simulated data are added", {
  dataCombined <- DataCombined$new()
  dataCombined$addSimulationResults(simData)
  expect_identical(
    dataCombined$toDataFrame()$subjectCount,
    rep(NA_integer_, 4)
  )
})

test_that("calculateResiduals gives NA subjectCount for a DataCombined saved without this column", {
  dataCombined <- DataCombined$new()
  dataCombined$addSimulationResults(simData, groups = "myGroup")
  dataCombined$addDataSets(obsData, groups = "myGroup")
  # A `DataCombined` saved with an earlier version, e.g. with `saveRDS()`, has
  # no `subjectCount` column in its stored data
  private <- dataCombined$.__enclos_env__$private
  private$.dataCombined$subjectCount <- NULL
  private$.dataFrameCache <- NULL

  residuals <- calculateResiduals(dataCombined, scaling = "lin")

  expect_identical(
    residuals$subjectCount,
    rep(NA_integer_, nrow(residuals))
  )
})

test_that("calculateResiduals selects the units from all datasets, like the residual plots", {
  # paired observed dataset in mg/l
  obsPaired <- DataSet$new(name = "ObsPaired")
  obsPaired$setValues(xValues = c(2, 4), yValues = c(10, 20))
  obsPaired$xUnit <- "min"
  obsPaired$yDimension <- ospDimensions$`Concentration (mass)`
  obsPaired$yUnit <- "mg/l"

  # two unpaired observed datasets in µg/l, which outvote the paired dataset
  # in the unit selection but are dropped before the residuals are computed
  makeUnpaired <- function(name) {
    dataSet <- DataSet$new(name = name)
    dataSet$setValues(xValues = c(0, 1), yValues = c(100, 200))
    dataSet$xUnit <- "min"
    dataSet$yDimension <- ospDimensions$`Concentration (mass)`
    dataSet$yUnit <- "µg/l"
    dataSet
  }

  myDC2 <- DataCombined$new()
  myDC2$addSimulationResults(simData, groups = "myGroup")
  myDC2$addDataSets(
    list(obsPaired, makeUnpaired("ObsUnpaired1"), makeUnpaired("ObsUnpaired2")),
    groups = list("myGroup", NA, NA)
  )

  residuals <- suppressMessages(calculateResiduals(myDC2, scaling = "lin"))

  expect_identical(unique(residuals$yUnit), "µg/l")
  expect_identical(unique(residuals$yDimension), "Concentration (mass)")

  # the residual plot functions must select the units the same way and
  # therefore compute the same residuals
  plotData <- suppressMessages(ospsuite:::.validateAndConvertData(
    plotData = myDC2,
    predictedIsNeeded = TRUE,
    scaling = "lin"
  ))
  expect_identical(unique(plotData$yUnit), "µg/l")
  expect_equal(
    sort(plotData$residualValues),
    sort(residuals$residualValues),
    tolerance = tolerance
  )
})

test_that("calculateResiduals ignores unpaired datasets of another y dimension", {
  # the fraction simulation of the fixture is unpaired: it must not fail the
  # conversion or the single-dimension check, only the residuals of the
  # paired concentration group are computed
  residuals <- suppressMessages(
    calculateResiduals(manyObsSimDCWithFraction(), scaling = "lin")
  )

  expect_identical(unique(residuals$yDimension), "Concentration (mass)")
  expect_true(all(residuals$group == "Aciclovir PVB"))
})

test_that("calculateResiduals errors when the pairable data contains more than one y dimension", {
  # pairing the fraction simulation with an observed fraction dataset leaves
  # two pairable y dimensions: the concentration dimensions are merged, but
  # the fraction dimension cannot be converted to a concentration unit
  fractionObs <- DataSet$new(name = "Fraction observed")
  fractionObs$setValues(xValues = c(1, 2), yValues = c(0.1, 0.2))
  fractionObs$xUnit <- "min"
  fractionObs$yDimension <- ospDimensions$Fraction

  myDCFraction <- manyObsSimDCWithFraction()
  myDCFraction$addDataSets(fractionObs, groups = "Aciclovir Urine")

  expect_error(
    suppressMessages(calculateResiduals(myDCFraction, scaling = "lin")),
    "too many yDimensions"
  )
})

