# loadDataSetFromPKML

defaultDataSetFile <- system.file(
  "extdata",
  "CompiledDataSet.xlsx",
  package = "ospsuite"
)

test_that("It can load a valid observed data file and create a DataSet object", {
  file <- getTestDataFilePath("obs_data.pkml")
  dataSet <- loadDataSetFromPKML(file)

  expect_true(isOfType(dataSet, "DataSet"))
})


test_that("It correctly gets the yValues column for a certain type of DataRepository", {
  file <- getTestDataFilePath("obs_data.pkml")
  dataSet <- loadDataSetFromPKML(file)

  expect_equal(dataSet$yDimension, ospDimensions$`Concentration (mass)`)
})

# dataSetToDataFrame

dataSetName <- "NewDataSet"
dataSet <- DataSet$new(name = dataSetName)

test_that("It can convert an empty data set", {
  expect_equal(
    dataSetToDataFrame(dataSet),
    data.frame(
      name = character(0),
      xValues = numeric(0),
      yValues = numeric(0),
      yErrorValues = numeric(0),
      xDimension = character(0),
      xUnit = character(0),
      yDimension = character(0),
      yUnit = character(0),
      yErrorType = character(0),
      yErrorUnit = character(0),
      molWeight = numeric(0),
      lloq = numeric(0),
      subjectCount = integer(0),
      stringsAsFactors = FALSE
    )
  )
})

test_that("It can convert a data set with xValues and yValues set by setValues, other fields are default", {
  dataSet$setValues(xValues = c(1, 2, 3, 4, 5), yValues = c(10, 20, 30, 40, 50))
  expect_equal(
    dataSetToDataFrame(dataSet),
    data.frame(
      name = rep(dataSetName, 5),
      xValues = dataSet$xValues,
      yValues = dataSet$yValues,
      yErrorValues = rep(NA_real_, 5),
      xDimension = rep(dataSet$xDimension, 5),
      xUnit = rep(dataSet$xUnit, 5),
      yDimension = rep(dataSet$yDimension, 5),
      yUnit = rep(dataSet$yUnit, 5),
      yErrorType = rep(NA_character_, 5),
      yErrorUnit = rep(NA_character_, 5),
      molWeight = rep(NA_real_, 5),
      lloq = rep(NA_real_, 5),
      subjectCount = rep(NA_integer_, 5),
      stringsAsFactors = FALSE
    )
  )
})

test_that("It can convert a data set with only non-empty fields, except for metaData", {
  dataSet$setValues(
    xValues = c(1, 2, 3, 4, 5),
    yValues = c(10, 20, 30, 40, 50),
    yErrorValues = c(0, 1, 2, 3, 0)
  )
  dataSet$name <- "Data1"
  dataSet$molWeight <- 123
  dataSet$LLOQ <- 0.2
  expect_equal(
    dataSetToDataFrame(dataSet),
    data.frame(
      name = rep(dataSet$name, 5),
      xValues = dataSet$xValues,
      yValues = dataSet$yValues,
      yErrorValues = dataSet$yErrorValues,
      xDimension = rep(dataSet$xDimension, 5),
      xUnit = rep(dataSet$xUnit, 5),
      yDimension = rep(dataSet$yDimension, 5),
      yUnit = rep(dataSet$yUnit, 5),
      yErrorType = rep(dataSet$yErrorType, 5),
      yErrorUnit = rep(dataSet$yErrorUnit, 5),
      molWeight = rep(dataSet$molWeight, 5),
      lloq = rep(dataSet$LLOQ, 5),
      subjectCount = rep(NA_integer_, 5),
      stringsAsFactors = FALSE
    )
  )
})

test_that("It can convert a data set with metaData", {
  dataSet$addMetaData("Organ", "Blood")
  expect_equal(
    dataSetToDataFrame(dataSet),
    data.frame(
      name = rep(dataSet$name, 5),
      xValues = dataSet$xValues,
      yValues = dataSet$yValues,
      yErrorValues = dataSet$yErrorValues,
      xDimension = rep(dataSet$xDimension, 5),
      xUnit = rep(dataSet$xUnit, 5),
      yDimension = rep(dataSet$yDimension, 5),
      yUnit = rep(dataSet$yUnit, 5),
      yErrorType = rep(dataSet$yErrorType, 5),
      yErrorUnit = rep(dataSet$yErrorUnit, 5),
      molWeight = rep(dataSet$molWeight, 5),
      lloq = rep(dataSet$LLOQ, 5),
      subjectCount = rep(NA_integer_, 5),
      Organ = rep("Blood", 5),
      stringsAsFactors = FALSE
    )
  )
})

test_that("It can convert a list of data sets", {
  dataSet2 <- DataSet$new(name = "SecondDataSet")
  dataSet2$setValues(xValues = c(6, 7, 8), yValues = c(11, 21, 31))
  dataSet2$molWeight <- 456
  dataSet2$addMetaData("Compartment", "Plasma")

  expect_equal(
    dataSetToDataFrame(list(dataSet, dataSet2)),
    data.frame(
      name = c(rep(dataSet$name, 5), rep("SecondDataSet", 3)),
      xValues = c(dataSet$xValues, dataSet2$xValues),
      yValues = c(dataSet$yValues, dataSet2$yValues),
      yErrorValues = c(dataSet$yErrorValues, rep(NA, 3)),
      xDimension = c(rep(dataSet$xDimension, 5), rep(dataSet2$xDimension, 3)),
      xUnit = c(rep(dataSet$xUnit, 5), rep(dataSet2$xUnit, 3)),
      yDimension = c(rep(dataSet$yDimension, 5), rep(dataSet2$yDimension, 3)),
      yUnit = c(rep(dataSet$yUnit, 5), rep(dataSet2$yUnit, 3)),
      yErrorType = c(rep(dataSet$yErrorType, 5), rep(NA_character_, 3)),
      yErrorUnit = c(rep(dataSet$yErrorUnit, 5), rep(NA_character_, 3)),
      molWeight = c(rep(dataSet$molWeight, 5), rep(dataSet2$molWeight, 3)),
      lloq = c(rep(dataSet$LLOQ, 5), rep(NA, 3)),
      subjectCount = rep(NA_integer_, 8),
      Organ = c(rep("Blood", 5), rep(NA, 3)),
      Compartment = c(rep(NA, 5), rep("Plasma", 3)),
      stringsAsFactors = FALSE
    )
  )
})

# saveDataSetToPKML

obsDataFile <- getTestDataFilePath("obs_data.pkml")

xValues <- c(
  1.79999995231628,
  4.86999988555908,
  10.1999998092651,
  30,
  60,
  120,
  240
)
yValues <- c(
  0.00100999997254547,
  0.000830000013163357,
  0.00073000000488932,
  0.000279999995411728,
  0.000119999996051057,
  3.0499998360245E-05,
  5.9299999806417E-06
)
yError <- c(
  1.15000000278087,
  1.08999995518388,
  1.12999998691521,
  1.21999994462385,
  1.4099999816608,
  1.18000002657936,
  1.48000003719062
)
metaData <- list(
  Source = "C:\\temp\\RanorexTestData\\ObservedData.xlsx",
  Sheet = "Tabelle1",
  DoubleValue = 5,
  StringValues = "hello",
  IntegerValue = 4
)

test_that("it can save the data set as pkml", {
  dataSet <- loadDataSetFromPKML(obsDataFile)
  filePath <- getTestDataFilePath("obs_data_save.pkml")

  saveDataSetToPKML(dataSet = dataSet, filePath = filePath)
  # load the saved file and check everything is correct
  dataSet <- loadDataSetFromPKML(filePath)

  expect_equal(dataSet$xValues, xValues)
  expect_equal(dataSet$yValues, yValues)
  expect_equal(dataSet$yErrorValues, yError)
  expect_equal(dataSet$metaData, metaData)
  expect_equal(dataSet$name, "ObservedData")
  expect_equal(dataSet$xDimension, ospDimensions$Time)
  expect_equal(dataSet$xUnit, ospUnits$Time$min)
  expect_equal(dataSet$yDimension, ospDimensions$`Concentration (mass)`)
  expect_equal(dataSet$yUnit, "mg/l")
  expect_equal(dataSet$yErrorType, DataErrorType$ArithmeticStdDev)
  expect_equal(dataSet$yErrorUnit, "mg/l")
  expect_equal(dataSet$yErrorValues, yError)

  # remove the temp file
  capture.output(file.remove(filePath))
})

# loadDataSetsFromExcel
configurationPath <- getTestDataFilePath(
  "dataImporterConfiguration_noSheets.xml"
)
xlsFilePath <- getTestDataFilePath("CompiledDataSet_oneSheet.xlsx")
importerConfiguration <- loadDataImporterConfiguration(configurationPath)

test_that("it loads all sheets when no sheets in configuration and sheets = NULL (new default behavior)", {
  # This test validates the new default behavior: when sheets = NULL and
  # no sheets are defined in configuration, all sheets should be loaded
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = xlsFilePath,
    importerConfigurationOrPath = importerConfiguration,
    sheets = NULL
  )
  expect_true(isOfType(dataSets, "DataSet"))
  expect_equal(length(dataSets), 4)
})

test_that("it can load when loading from file with one sheet without sheet definition in configuration and importAllSheets == TRUE", {
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = xlsFilePath,
    importerConfigurationOrPath = importerConfiguration,
    importAllSheets = TRUE
  )
  expect_true(isOfType(dataSets, "DataSet"))
  expect_equal(length(dataSets), 4)
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = xlsFilePath,
    importerConfigurationOrPath = configurationPath,
    importAllSheets = TRUE
  )
  expect_true(isOfType(dataSets, "DataSet"))
  expect_equal(length(dataSets), 4)
})

test_that("it can convert DataSets loaded from excel to data.frame", {
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = xlsFilePath,
    importerConfigurationOrPath = importerConfiguration,
    importAllSheets = TRUE
  )
  dataSetsFrame <- dataSetToDataFrame(dataSets)
  expect_equal(
    names(dataSetsFrame),
    c(
      "name",
      "xValues",
      "yValues",
      "yErrorValues",
      "xDimension",
      "xUnit",
      "yDimension",
      "yUnit",
      "yErrorType",
      "yErrorUnit",
      "molWeight",
      "lloq",
      "subjectCount",
      "Sheet",
      "Study Id",
      "Organ",
      "Compartment",
      "Species",
      "Gender",
      "Molecule",
      "Route",
      "Subject Id",
      "Dose"
    )
  )
})

# dataSetToTibble

dataSetName <- "NewDataSet"
dataSet <- DataSet$new(name = dataSetName)

test_that("It can convert an empty data set", {
  expect_equal(
    dataSetToTibble(dataSet),
    dplyr::tibble(
      name = character(0),
      xValues = numeric(0),
      yValues = numeric(0),
      yErrorValues = numeric(0),
      xDimension = character(0),
      xUnit = character(0),
      yDimension = character(0),
      yUnit = character(0),
      yErrorType = character(0),
      yErrorUnit = character(0),
      molWeight = numeric(0),
      lloq = numeric(0),
      subjectCount = integer(0)
    )
  )
})

# Tests for the new names parameter in dataSetToTibble
test_that("dataSetToTibble works with custom names for single dataset", {
  ds1 <- DataSet$new(name = "Original")
  ds1$setValues(xValues = c(1, 2), yValues = c(10, 20))

  result <- dataSetToTibble(ds1, names = "Custom")

  expect_equal(unique(result$name), "Custom")
  expect_equal(nrow(result), 2)
})

test_that("dataSetToTibble works with custom names for multiple datasets", {
  ds1 <- DataSet$new(name = "Dataset1")
  ds1$setValues(xValues = c(1, 2), yValues = c(10, 20))

  ds2 <- DataSet$new(name = "Dataset2")
  ds2$setValues(xValues = c(3, 4), yValues = c(30, 40))

  result <- dataSetToTibble(list(ds1, ds2), names = c("Study1", "Study2"))

  expect_equal(sort(unique(result$name)), c("Study1", "Study2"))
  expect_equal(nrow(result), 4)
  expect_equal(result$name[1:2], c("Study1", "Study1"))
  expect_equal(result$name[3:4], c("Study2", "Study2"))
})

test_that("dataSetToTibble handles datasets with duplicate names", {
  ds1 <- DataSet$new(name = "SameName")
  ds1$setValues(xValues = c(1, 2), yValues = c(10, 20))

  ds2 <- DataSet$new(name = "SameName")
  ds2$setValues(xValues = c(3, 4), yValues = c(30, 40))

  # Without custom names, both have same name
  result_no_rename <- dataSetToTibble(list(ds1, ds2))
  expect_equal(unique(result_no_rename$name), "SameName")

  # With custom names, they get renamed properly
  result_renamed <- dataSetToTibble(
    list(ds1, ds2),
    names = c("First", "Second")
  )
  expect_equal(sort(unique(result_renamed$name)), c("First", "Second"))
  expect_equal(result_renamed$name[1:2], c("First", "First"))
  expect_equal(result_renamed$name[3:4], c("Second", "Second"))
})

test_that("dataSetToTibble with NULL names parameter (backward compatibility)", {
  ds1 <- DataSet$new(name = "TestData")
  ds1$setValues(xValues = c(1, 2), yValues = c(10, 20))

  # NULL names should work exactly as before
  result <- dataSetToTibble(ds1, names = NULL)
  expect_equal(unique(result$name), "TestData")

  # No names parameter should also work
  result2 <- dataSetToTibble(ds1)
  expect_identical(result, result2)
})

test_that("dataSetToTibble errors when names length doesn't match datasets", {
  ds1 <- DataSet$new(name = "Data1")
  ds1$setValues(xValues = c(1, 2), yValues = c(10, 20))

  ds2 <- DataSet$new(name = "Data2")
  ds2$setValues(xValues = c(3, 4), yValues = c(30, 40))

  # Too few names
  expect_error(
    dataSetToTibble(list(ds1, ds2), names = c("OnlyOne")),
    "Length of 'names' \\(1\\) must match number of datasets \\(2\\)"
  )

  # Too many names
  expect_error(
    dataSetToTibble(list(ds1, ds2), names = c("One", "Two", "Three")),
    "Length of 'names' \\(3\\) must match number of datasets \\(2\\)"
  )
})

test_that("dataSetToTibble handles empty datasets with custom names", {
  ds1 <- DataSet$new(name = "Empty1")
  ds2 <- DataSet$new(name = "Empty2")

  result <- dataSetToTibble(list(ds1, ds2), names = c("Custom1", "Custom2"))

  # Should return empty tibble but with no rows
  expect_equal(nrow(result), 0)
  expect_s3_class(result, "tbl_df")
})

test_that("dataSetToTibble handles mixed empty and non-empty datasets", {
  ds1 <- DataSet$new(name = "Empty")

  ds2 <- DataSet$new(name = "NotEmpty")
  ds2$setValues(xValues = c(1, 2), yValues = c(10, 20))

  ds3 <- DataSet$new(name = "AlsoEmpty")

  result <- dataSetToTibble(
    list(ds1, ds2, ds3),
    names = c("FirstEmpty", "HasData", "SecondEmpty")
  )

  # Only the non-empty dataset should contribute rows
  expect_equal(nrow(result), 2)
  expect_equal(unique(result$name), "HasData")
  expect_equal(result$xValues, c(1, 2))
})

test_that("dataSetToTibble preserves data integrity with custom names", {
  ds1 <- DataSet$new(name = "Original")
  ds1$setValues(
    xValues = c(1, 2, 3),
    yValues = c(10, 20, 30),
    yErrorValues = c(1, 2, 3)
  )

  result <- dataSetToTibble(ds1, names = "Renamed")

  # Check that only the name changed, all other data preserved
  expect_equal(result$name, rep("Renamed", 3))
  expect_equal(result$xValues, c(1, 2, 3))
  expect_equal(result$yValues, c(10, 20, 30), tolerance = 1e-6)
  expect_equal(result$yErrorValues, c(1, 2, 3), tolerance = 1e-6)
})

# Tests for new sheets parameter in loadDataSetsFromExcel

test_that("it uses configuration sheets when sheets = NULL and sheets are in configuration", {
  # Create configuration with specific sheet
  importConfig <- createImporterConfigurationForFile(
    filePath = defaultDataSetFile,
    sheet = "TestSheet_1"
  )

  # sheets = NULL should use configuration sheets
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = defaultDataSetFile,
    importerConfigurationOrPath = importConfig,
    sheets = NULL
  )

  # Should load data from TestSheet_1
  expect_true(length(dataSets) > 0)
  expect_true(isOfType(dataSets, "DataSet"))
})

test_that("it overrides configuration sheets when sheets parameter is provided", {
  # Create configuration with one sheet
  importConfig <- createImporterConfigurationForFile(
    filePath = defaultDataSetFile,
    sheet = "TestSheet_1"
  )

  # Override with different sheet
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = defaultDataSetFile,
    importerConfigurationOrPath = importConfig,
    sheets = "TestSheet_1_withMW"
  )

  # Should load data from TestSheet_1_withMW, not TestSheet_1
  expect_true(length(dataSets) > 0)
  expect_true(isOfType(dataSets, "DataSet"))
})

test_that("it can load multiple sheets using sheets parameter", {
  # Create configuration without specific sheets
  importConfig <- createImporterConfigurationForFile(
    filePath = defaultDataSetFile,
    sheet = "TestSheet_1"
  )

  # Load multiple specific sheets
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = defaultDataSetFile,
    importerConfigurationOrPath = importConfig,
    sheets = c("TestSheet_1", "TestSheet_1_withMW")
  )

  # Should load data from both sheets
  expect_true(length(dataSets) > 0)
  expect_true(isOfType(dataSets, "DataSet"))
})

test_that("it preserves configuration sheets after using sheets parameter", {
  # Create configuration with specific sheet
  importConfig <- createImporterConfigurationForFile(
    filePath = defaultDataSetFile,
    sheet = "TestSheet_1"
  )

  originalSheets <- importConfig$sheets

  # Use sheets parameter to override
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = defaultDataSetFile,
    importerConfigurationOrPath = importConfig,
    sheets = "TestSheet_1_withMW"
  )

  # Configuration sheets should be unchanged
  expect_equal(importConfig$sheets, originalSheets)
})

test_that("it treats an empty sheets vector the same as sheets = NULL", {
  # Configuration with a specific sheet; an empty character vector must NOT
  # override it with no sheets, but fall back to the configuration sheets
  # exactly as `sheets = NULL` does.
  importConfig <- createImporterConfigurationForFile(
    filePath = defaultDataSetFile,
    sheet = "TestSheet_1"
  )

  fromNull <- loadDataSetsFromExcel(
    xlsFilePath = defaultDataSetFile,
    importerConfigurationOrPath = importConfig,
    sheets = NULL
  )
  fromEmpty <- loadDataSetsFromExcel(
    xlsFilePath = defaultDataSetFile,
    importerConfigurationOrPath = importConfig,
    sheets = character(0)
  )

  # Empty vector loads the configuration sheet, identically to sheets = NULL
  expect_true(length(fromEmpty) > 0)
  expect_true(isOfType(fromEmpty, "DataSet"))
  expect_equal(names(fromEmpty), names(fromNull))
})

test_that("importAllSheets parameter is deprecated", {
  # setup.R silences lifecycle warnings globally; re-enable locally so the
  # deprecation warning is emitted and captured by the snapshot.
  withr::local_options(lifecycle_verbosity = "warning")

  xlsPath <- getTestDataFilePath("CompiledDataSet_oneSheet.xlsx")
  configPath <- getTestDataFilePath("dataImporterConfiguration_noSheets.xml")

  # Test that using importAllSheets = TRUE triggers deprecation warning
  expect_snapshot({
    dataSets <- loadDataSetsFromExcel(
      xlsFilePath = xlsPath,
      importerConfigurationOrPath = configPath,
      importAllSheets = TRUE
    )
  })
})

# dataSetsFromDataFrame

test_that("dataSetsFromDataFrame errors when input is not a data.frame", {
  expect_error(dataSetsFromDataFrame("not a data frame"))
})
test_that("dataSetsFromDataFrame errors when required columns are missing", {
  df <- data.frame(xValues = 1, yValues = 2)
  expect_error(
    dataSetsFromDataFrame(df),
    regexp = "1 required column is missing from the data.frame.*name"
  )
})

test_that("dataSetsFromDataFrame errors when name column contains NA", {
  df <- data.frame(
    name = c("ValidName", NA_character_),
    xValues = c(1, 2),
    yValues = c(10, 20),
    stringsAsFactors = FALSE
  )
  expect_error(
    dataSetsFromDataFrame(df),
    regexp = "The.*name.*column must not contain NA or empty string values"
  )
})

test_that("dataSetsFromDataFrame errors when name column contains empty strings", {
  df <- data.frame(
    name = c("ValidName", ""),
    xValues = c(1, 2),
    yValues = c(10, 20),
    stringsAsFactors = FALSE
  )
  expect_error(
    dataSetsFromDataFrame(df),
    regexp = "The.*name.*column must not contain NA or empty string values"
  )
})

test_that("dataSetsFromDataFrame can create a DataSet from minimal data.frame", {
  df <- data.frame(
    name = "MyData",
    xValues = c(1, 2, 3),
    yValues = c(10, 20, 30),
    stringsAsFactors = FALSE
  )
  dataSets <- dataSetsFromDataFrame(df)
  expect_equal(length(dataSets), 1)
  expect_true(isOfType(dataSets, "DataSet"))
  expect_equal(dataSets[["MyData"]]$name, "MyData")
  expect_equal(dataSets[["MyData"]]$xValues, c(1, 2, 3))
  expect_equal(dataSets[["MyData"]]$yValues, c(10, 20, 30), tolerance = 1e-6)
})

test_that("dataSetsFromDataFrame round-trips dataSetToDataFrame", {
  ds <- DataSet$new(name = "RoundTrip")
  ds$setValues(
    xValues = c(1, 2, 3),
    yValues = c(10, 20, 30),
    yErrorValues = c(1, 2, 3)
  )
  ds$molWeight <- 123
  ds$LLOQ <- 0.5
  ds$addMetaData("Organ", "Blood")

  df <- dataSetToDataFrame(ds)
  dataSets <- dataSetsFromDataFrame(df)

  restored <- dataSets[["RoundTrip"]]
  expect_equal(restored$name, ds$name)
  expect_equal(restored$xValues, ds$xValues)
  expect_equal(restored$yValues, ds$yValues)
  expect_equal(restored$yErrorValues, ds$yErrorValues)
  expect_equal(restored$xDimension, ds$xDimension)
  expect_equal(restored$xUnit, ds$xUnit)
  expect_equal(restored$yDimension, ds$yDimension)
  expect_equal(restored$yUnit, ds$yUnit)
  expect_equal(restored$yErrorType, ds$yErrorType)
  expect_equal(restored$yErrorUnit, ds$yErrorUnit)
  expect_equal(restored$molWeight, ds$molWeight)
  expect_equal(restored$LLOQ, ds$LLOQ)
  expect_equal(restored$metaData[["Organ"]], ds$metaData[["Organ"]])
})

test_that("dataSetsFromDataFrame creates multiple DataSets from a data.frame", {
  df <- data.frame(
    name = c("DataA", "DataA", "DataB"),
    xValues = c(1, 2, 3),
    yValues = c(10, 20, 30),
    stringsAsFactors = FALSE
  )
  dataSets <- dataSetsFromDataFrame(df)
  expect_equal(length(dataSets), 2)
  expect_equal(sort(names(dataSets)), c("DataA", "DataB"))
  expect_equal(dataSets[["DataA"]]$xValues, c(1, 2))
  expect_equal(dataSets[["DataB"]]$xValues, c(3))
})

test_that("dataSetsFromDataFrame handles NA yErrorValues as absent error", {
  df <- data.frame(
    name = "NoError",
    xValues = c(1, 2),
    yValues = c(10, 20),
    yErrorValues = c(NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )
  dataSets <- dataSetsFromDataFrame(df)
  expect_null(dataSets[["NoError"]]$yErrorValues)
})

test_that("dataSetsFromDataFrame round-trips DataSets loaded from Excel", {
  xlsPath <- getTestDataFilePath("CompiledDataSet_oneSheet.xlsx")
  configPath <- getTestDataFilePath("dataImporterConfiguration_noSheets.xml")
  originalDataSets <- loadDataSetsFromExcel(
    xlsFilePath = xlsPath,
    importerConfigurationOrPath = configPath
  )
  df <- dataSetToDataFrame(originalDataSets)
  restoredDataSets <- dataSetsFromDataFrame(df)

  expect_equal(length(restoredDataSets), length(originalDataSets))
  for (dsName in names(originalDataSets)) {
    orig <- originalDataSets[[dsName]]
    restored <- restoredDataSets[[dsName]]
    expect_equal(restored$xValues, orig$xValues, tolerance = 1e-6)
    expect_equal(restored$yValues, orig$yValues, tolerance = 1e-6)
    expect_equal(restored$xDimension, orig$xDimension)
    expect_equal(restored$xUnit, orig$xUnit)
    expect_equal(restored$yDimension, orig$yDimension)
    expect_equal(restored$yUnit, orig$yUnit)
  }
})

# Regression test for the OSPSuite-R `inst/lib` allow-list audit (issue #1945).
# `ExtendedNumerics.BigDecimal.dll` was dropped from `inst/lib` because
# OSPSuite's NPOI usage never enters NPOI's `DataFormatter` — the only NPOI
# code path that requires BigDecimal. `ExcelReader.cs` reads numeric cells via
# `cellValue.NumberValue.ToString()` (raw double, .NET's `Double.ToString()`),
# never `cell.GetCellValueAsString()` or `DataFormatter.FormatCellValue(...)`.
#
# Fixture `CompiledDataSet_highPrecisionFormat.xlsx` is a copy of
# `CompiledDataSet_oneSheet.xlsx` with a custom number format
# (`"0.000000000000000"` — 15 explicit decimal positions) overlaid on its
# numeric cells. The format string requests scale-aware decimal display, which
# is what enrolls NPOI's `DataFormatter` in the BigDecimal-using
# `InternalDecimalFormatWithScale` path. The trigger is the format string
# itself, not the magnitude of any value: even `0.1` stored as binary64
# (actually `0.1000000000000000055511…`) needs BigDecimal to display
# faithfully to 15 places.
#
# If a future refactor of `ExcelReader.cs` introduces a `DataFormatter` /
# formatted-string-conversion call (e.g. someone changes the numeric path to
# use `cell.ToString()` instead of `cellValue.NumberValue.ToString()`), this
# test will fail with `System.IO.FileNotFoundException: Could not load file
# or assembly 'ExtendedNumerics.BigDecimal'`.
#
# To regenerate the fixture (if `CompiledDataSet_oneSheet.xlsx` ever changes
# shape), run from the repo root:
#
#   wb <- openxlsx::loadWorkbook("tests/data/CompiledDataSet_oneSheet.xlsx")
#   openxlsx::addStyle(wb, 1,
#     openxlsx::createStyle(numFmt = "0.000000000000000"),
#     rows = seq_len(1000), cols = seq_len(50),
#     gridExpand = TRUE, stack = TRUE)
#   openxlsx::saveWorkbook(wb,
#     "tests/data/CompiledDataSet_highPrecisionFormat.xlsx", overwrite = TRUE)

test_that("Excel cells with high-precision custom number formats load without ExtendedNumerics.BigDecimal", {
  xlsPath <- getTestDataFilePath("CompiledDataSet_highPrecisionFormat.xlsx")
  configPath <- getTestDataFilePath("dataImporterConfiguration_noSheets.xml")

  expect_no_error({
    dataSets <- loadDataSetsFromExcel(
      xlsFilePath = xlsPath,
      importerConfigurationOrPath = configPath
    )
  })

  # Sanity: the format overlay didn't accidentally invalidate the workbook.
  expect_gt(length(dataSets), 0)
})

# subjectCount

test_that("dataSetToDataFrame adds the subjectCount column and no duplicate meta data column", {
  dataSetAggregated <- DataSet$new(name = "Aggregated")
  dataSetAggregated$setValues(xValues = c(1, 2), yValues = c(10, 20))
  dataSetAggregated$subjectCount <- 12
  dataSetAggregated$addMetaData("Organ", "Blood")
  dataSetIndividual <- DataSet$new(name = "Individual")
  dataSetIndividual$setValues(xValues = c(1, 2, 3), yValues = c(5, 6, 7))

  df <- dataSetToDataFrame(list(dataSetAggregated, dataSetIndividual))

  expect_identical(df$subjectCount, c(12L, 12L, NA, NA, NA))
  expect_identical(sum(names(df) == "subjectCount"), 1L)
  expect_false("Subject count" %in% names(df))
  expect_identical(df$Organ, c("Blood", "Blood", NA, NA, NA))
  expect_identical(
    dataSetToTibble(list(dataSetAggregated, dataSetIndividual))$subjectCount,
    c(12L, 12L, NA, NA, NA)
  )
})

test_that("dataSetToDataFrame gives NA with a warning for a stored subjectCount that is not a whole number", {
  dataSet <- DataSet$new(name = "Aggregated")
  dataSet$setValues(xValues = c(1, 2), yValues = c(10, 20))
  dataSet$dataRepository$addMetaData("Subject count", "twelve")

  expect_warning(
    df <- dataSetToDataFrame(dataSet),
    regexp = "not a positive whole number"
  )
  expect_identical(df$subjectCount, c(NA_integer_, NA_integer_))
  expect_false("twelve" %in% unlist(df))
})

test_that("dataSetsFromDataFrame round-trips subjectCount", {
  ds <- DataSet$new(name = "Aggregated")
  ds$setValues(
    xValues = c(1, 2, 3),
    yValues = c(10, 20, 30),
    yErrorValues = c(1, 2, 3)
  )
  ds$subjectCount <- 12

  restored <- dataSetsFromDataFrame(dataSetToDataFrame(ds))[["Aggregated"]]

  expect_identical(restored$subjectCount, 12L)
  expect_identical(restored$metaData, ds$metaData)
})

test_that("dataSetsFromDataFrame reads subjectCount from a plain data.frame", {
  df <- data.frame(
    name = c("Study A", "Study A", "Study B", "Study B"),
    xValues = c(0, 1, 0, 1),
    yValues = c(0, 10, 0, 5),
    subjectCount = c(12, 12, NA, NA)
  )
  dataSets <- dataSetsFromDataFrame(df)
  expect_identical(dataSets[["Study A"]]$subjectCount, 12L)
  expect_null(dataSets[["Study B"]]$subjectCount)
})

test_that("dataSetsFromDataFrame reads subjectCount stored as text", {
  df <- data.frame(
    name = c("Study A", "Study A"),
    xValues = c(0, 1),
    yValues = c(0, 10),
    subjectCount = c("12", "12")
  )
  dataSets <- dataSetsFromDataFrame(df)
  expect_identical(dataSets[["Study A"]]$subjectCount, 12L)
})

test_that("dataSetsFromDataFrame throws an error for an invalid subjectCount", {
  df <- data.frame(
    name = c("Study A", "Study A"),
    xValues = c(0, 1),
    yValues = c(0, 10),
    subjectCount = c(2.5, 2.5)
  )
  expect_error(
    dataSetsFromDataFrame(df),
    regexp = "must be one positive whole number"
  )
})

# The column `Subject count` of `CompiledDataSet_oneSheet.xlsx` is 12 for study
# ID01 and 8 for study ID02. It is only read when added as a grouping column or
# mapped to the meta data entry `Subject count`.
# `CompiledDataSet_invalidSubjectCount.xlsx` is a copy in which it is 0 for
# study ID02.

# Copy of the Excel file `fileName` of the test data in which the header
# `Subject count` is renamed to `N`. The sheet and all other cells are kept.
# The copy is deleted when the calling test ends.
copyWithSubjectCountColumnN <- function(fileName, env = parent.frame()) {
  filePath <- withr::local_tempfile(fileext = ".xlsx", .local_envir = env)
  workbook <- openxlsx::loadWorkbook(getTestDataFilePath(fileName))
  sheet <- openxlsx::sheets(workbook)[[1]]
  header <- unlist(openxlsx::readWorkbook(
    workbook,
    sheet = sheet,
    rows = 1,
    colNames = FALSE,
    skipEmptyCols = FALSE
  ))
  openxlsx::writeData(
    workbook,
    sheet = sheet,
    x = "N",
    startCol = which(header == "Subject count"),
    startRow = 1
  )
  openxlsx::saveWorkbook(workbook, filePath)
  filePath
}

test_that("loadDataSetsFromExcel reads subjectCount from a grouping column", {
  importerConfiguration <- loadDataImporterConfiguration(
    getTestDataFilePath("dataImporterConfiguration_noSheets.xml")
  )
  importerConfiguration$addGroupingColumn("Subject count")

  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = getTestDataFilePath("CompiledDataSet_oneSheet.xlsx"),
    importerConfigurationOrPath = importerConfiguration
  )

  studyIds <- vapply(dataSets, \(x) x$metaData[["Study Id"]], character(1))
  subjectCounts <- vapply(dataSets, \(x) x$subjectCount, integer(1))
  expect_identical(length(dataSets), 4L)
  expect_identical(subjectCounts, ifelse(studyIds == "ID01", 12L, 8L))
})

test_that("loadDataSetsFromExcel fails for a subject count that is not a positive whole number", {
  importerConfiguration <- loadDataImporterConfiguration(
    getTestDataFilePath("dataImporterConfiguration_noSheets.xml")
  )
  importerConfiguration$addGroupingColumn("Subject count")

  expect_error(
    loadDataSetsFromExcel(
      xlsFilePath = getTestDataFilePath(
        "CompiledDataSet_invalidSubjectCount.xlsx"
      ),
      importerConfigurationOrPath = importerConfiguration
    ),
    regexp = "ImporterParsingException"
  )

  # The same values in a column with another name are not checked
  importerConfiguration$removeGroupingColumn("Subject count")
  expect_no_error(
    loadDataSetsFromExcel(
      xlsFilePath = getTestDataFilePath(
        "CompiledDataSet_invalidSubjectCount.xlsx"
      ),
      importerConfigurationOrPath = importerConfiguration
    )
  )
})

test_that("loadDataSetsFromExcel reads subjectCount from a column mapped to the meta data entry Subject count", {
  importerConfiguration <- loadDataImporterConfiguration(
    getTestDataFilePath("dataImporterConfiguration_noSheets.xml")
  )
  importerConfiguration$addMetaDataColumn("N", "Subject count")
  # The names of the data sets do not contain the file name
  importerConfiguration$namingPattern <- "{Study Id}.{Subject Id}"

  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = copyWithSubjectCountColumnN("CompiledDataSet_oneSheet.xlsx"),
    importerConfigurationOrPath = importerConfiguration
  )

  studyIds <- vapply(dataSets, \(x) x$metaData[["Study Id"]], character(1))
  subjectCounts <- vapply(dataSets, \(x) x$subjectCount, integer(1))
  expect_identical(length(dataSets), 4L)
  expect_identical(subjectCounts, ifelse(studyIds == "ID01", 12L, 8L))
  for (dataSet in dataSets) {
    expect_true("Subject count" %in% names(dataSet$metaData))
    expect_false("N" %in% names(dataSet$metaData))
  }

  # The copy has the same data as the original file
  importerConfiguration$removeMetaDataColumn("Subject count")
  importerConfiguration$addGroupingColumn("Subject count")
  originalDataSets <- loadDataSetsFromExcel(
    xlsFilePath = getTestDataFilePath("CompiledDataSet_oneSheet.xlsx"),
    importerConfigurationOrPath = importerConfiguration
  )
  sortedMetaData <- function(dataSet) {
    dataSet$metaData[order(names(dataSet$metaData))]
  }
  expect_identical(names(dataSets), names(originalDataSets))
  for (name in names(dataSets)) {
    expect_identical(dataSets[[name]]$xValues, originalDataSets[[name]]$xValues)
    expect_identical(dataSets[[name]]$yValues, originalDataSets[[name]]$yValues)
    expect_identical(
      sortedMetaData(dataSets[[name]]),
      sortedMetaData(originalDataSets[[name]])
    )
  }
})

test_that("loadDataSetsFromExcel fails for an invalid subject count in a column mapped to the meta data entry Subject count", {
  importerConfiguration <- loadDataImporterConfiguration(
    getTestDataFilePath("dataImporterConfiguration_noSheets.xml")
  )
  importerConfiguration$addMetaDataColumn("N", "Subject count")

  expect_error(
    loadDataSetsFromExcel(
      xlsFilePath = copyWithSubjectCountColumnN(
        "CompiledDataSet_invalidSubjectCount.xlsx"
      ),
      importerConfigurationOrPath = importerConfiguration
    ),
    regexp = "ImporterParsingException"
  )
})

test_that("dataSetsFromDataFrame round-trips outputPath of dataSetToDataFrame", {
  outputPath <- "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
  ds <- DataSet$new(name = "RoundTrip")
  ds$setValues(xValues = c(1, 2, 3), yValues = c(10, 20, 30))
  ds$outputPath <- outputPath

  df <- dataSetToDataFrame(ds)
  expect_identical(unique(df$OutputPath), outputPath)

  restored <- dataSetsFromDataFrame(df)[["RoundTrip"]]
  expect_identical(restored$outputPath, outputPath)
})

test_that("dataSetsFromDataFrame reads outputPath from a column outputPath", {
  df <- data.frame(
    name = c("A", "A", "B"),
    xValues = c(1, 2, 1),
    yValues = c(10, 20, 30),
    outputPath = c("X|Y", "X|Y", NA)
  )
  dataSets <- dataSetsFromDataFrame(df)
  expect_identical(dataSets[["A"]]$outputPath, "X|Y")
  expect_null(dataSets[["A"]]$metaData[["outputPath"]])
  expect_null(dataSets[["B"]]$outputPath)
})

test_that("dataSetsFromDataFrame uses the column OutputPath if both hold a path", {
  df <- data.frame(
    name = c("A", "B", "C"),
    xValues = 1,
    yValues = 10,
    outputPath = "Organism|Liver|Plasma",
    OutputPath = c("Organism|Kidney|Plasma", NA, " ")
  )
  dataSets <- dataSetsFromDataFrame(df)
  outputPaths <- lapply(dataSets, \(x) x$outputPath)
  # A missing or blank `OutputPath` does not hide the path in `outputPath`
  expect_identical(
    outputPaths,
    list(
      A = "Organism|Kidney|Plasma",
      B = "Organism|Liver|Plasma",
      C = "Organism|Liver|Plasma"
    )
  )
})

test_that("dataSetsFromDataFrame ignores conflicting outputPath values if OutputPath is used", {
  df <- data.frame(
    name = "A",
    xValues = c(1, 2),
    yValues = c(10, 20),
    outputPath = c("Organism|Liver|Plasma", "Organism|Lung|Plasma"),
    OutputPath = "Organism|Kidney|Plasma"
  )
  expect_identical(
    dataSetsFromDataFrame(df)[["A"]]$outputPath,
    "Organism|Kidney|Plasma"
  )
})

test_that("dataSetsFromDataFrame throws an error for conflicting values in the column it uses", {
  df <- data.frame(
    name = "A",
    xValues = c(1, 2),
    yValues = c(10, 20),
    OutputPath = c("Organism|Kidney|Plasma", "Organism|Lung|Plasma")
  )
  expect_snapshot(error = TRUE, dataSetsFromDataFrame(df))
})

test_that("dataSetsFromDataFrame converts numbers in both output path columns to text", {
  base <- data.frame(name = "A", xValues = 1, yValues = 10)
  # Without scientific notation, which would be "1e+05"
  expect_identical(
    dataSetsFromDataFrame(cbind(base, outputPath = 100000))[["A"]]$outputPath,
    "100000"
  )
  expect_identical(
    dataSetsFromDataFrame(cbind(base, OutputPath = 100000))[["A"]]$outputPath,
    "100000"
  )
})

test_that(".outputPathAsText writes numbers in full and keeps missing values", {
  expect_identical(
    .outputPathAsText(c(100000, 1.5, 0.123456789, NA)),
    c("100000", "1.5", "0.123456789", NA)
  )
  expect_identical(.outputPathAsText(factor("A|B")), "A|B")
})

test_that("loadDataSetsFromExcel reads outputPath from a grouping column OutputPath", {
  importerConfiguration <- loadDataImporterConfiguration(
    getTestDataFilePath("dataImporterConfiguration_noSheets.xml")
  )
  importerConfiguration$addGroupingColumn("OutputPath")

  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = getTestDataFilePath("CompiledDataSet_oneSheet.xlsx"),
    importerConfigurationOrPath = importerConfiguration
  )

  # The file has an output path for study ID01 and empty cells for ID02
  studyIds <- vapply(dataSets, \(x) x$metaData[["Study Id"]], character(1))
  outputPaths <- lapply(dataSets, \(x) x$outputPath)
  expected <- lapply(studyIds, \(id) {
    if (id == "ID01") {
      "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
    }
  })
  expect_identical(length(dataSets), 4L)
  expect_identical(outputPaths, expected)
})
