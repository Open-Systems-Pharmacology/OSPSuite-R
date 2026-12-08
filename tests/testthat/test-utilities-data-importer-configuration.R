# createImporterConfigurationForFile
filePath <- system.file(
  "extdata",
  "CompiledDataSet.xlsx",
  package = "ospsuite"
)

test_that("It can create a DataImporterConfiguration from a XLS file", {
  importerConfiguration <- createImporterConfigurationForFile(
    filePath = filePath,
    sheet = "TestSheet_1"
  )
  expect_equal(importerConfiguration$timeColumn, "Time [h]")
  expect_equal(importerConfiguration$errorColumn, "Error [ng/ml]")
  expect_equal(
    importerConfiguration$measurementColumn,
    "Concentration (mass)[ng/ml]"
  )
  expect_equal(importerConfiguration$errorType, DataErrorType$ArithmeticStdDev)
  expect_equal(importerConfiguration$errorUnit, "ng/ml")
  expect_equal(
    importerConfiguration$measurementDimension,
    ospDimensions$`Concentration (mass)`
  )
  expect_equal(importerConfiguration$measurementUnit, "ng/ml")
  expect_equal(importerConfiguration$isMeasurementUnitFromColumn, FALSE)
  expect_equal(importerConfiguration$timeUnit, ospUnits$Time$h)
  expect_equal(importerConfiguration$isTimeUnitFromColumn, FALSE)
  expect_equal(importerConfiguration$sheets, "TestSheet_1")
})

test_that("It can create a DataImporterConfiguration from a XLS file when dimensions and units can not be retrieved, they can be set afterwards", {
  importerConfiguration <- createImporterConfigurationForFile(
    filePath = filePath,
    sheet = "DefaultConfig"
  )
  expect_equal(importerConfiguration$timeColumn, "Time")
  expect_equal(importerConfiguration$errorColumn, "Error")
  expect_equal(importerConfiguration$measurementColumn, "Measurement")
  expect_equal(importerConfiguration$errorType, DataErrorType$GeometricStdDev)
  expect_equal(importerConfiguration$errorUnit, "?")
  expect_equal(importerConfiguration$measurementDimension, NULL)
  expect_equal(importerConfiguration$measurementUnit, "?")
  expect_equal(importerConfiguration$isMeasurementUnitFromColumn, FALSE)
  expect_equal(importerConfiguration$timeUnit, ospUnits$Time$h)
  expect_equal(importerConfiguration$isTimeUnitFromColumn, FALSE)
  expect_equal(importerConfiguration$sheets, "DefaultConfig")

  importerConfiguration$measurementDimension <- ospDimensions$Hertz
  importerConfiguration$measurementUnit <- ospUnits$Hertz$`1/s`
  expect_equal(importerConfiguration$measurementDimension, ospDimensions$Hertz)
  expect_equal(importerConfiguration$measurementUnit, ospUnits$Hertz$`1/s`)
})

test_that("It throws an error when the file sheet has wrong format", {
  expect_error(createImporterConfigurationForFile(filePath, "MetaInfo"))
})

test_that("It can load data sets from excel using configuration with sheet specified", {
  importerConfiguration <- createImporterConfigurationForFile(
    filePath = filePath,
    sheet = "TestSheet_1"
  )
  # Verify sheet was automatically set
  expect_equal(importerConfiguration$sheets, "TestSheet_1")

  # Load data using the configuration
  dataSets <- loadDataSetsFromExcel(
    xlsFilePath = filePath,
    importerConfigurationOrPath = importerConfiguration,
    importAllSheets = FALSE
  )

  # Verify data was loaded
  expect_true(length(dataSets) > 0)
  expect_true(isOfType(dataSets[[1]], "DataSet"))
})

# DataImporterConfiguration from file

test_that("it can load a data importer configuration", {
  configurationPath <- system.file(
    "extdata",
    "dataImporterConfiguration.xml",
    package = "ospsuite"
  )
  importerConfiguration <- loadDataImporterConfiguration(configurationPath)
  expect_equal(importerConfiguration$timeColumn, "Time [h]")
  expect_equal(importerConfiguration$errorColumn, "Error [ng/ml]")
  expect_equal(
    importerConfiguration$measurementColumn,
    "Concentration (mass)[ng/ml]"
  )
  expect_equal(importerConfiguration$errorType, DataErrorType$ArithmeticStdDev)
  expect_equal(importerConfiguration$errorUnit, "ng/ml")
  expect_equal(
    importerConfiguration$measurementDimension,
    ospDimensions$`Concentration (mass)`
  )
  expect_equal(importerConfiguration$measurementUnit, "ng/ml")
  expect_equal(importerConfiguration$isMeasurementUnitFromColumn, FALSE)
  expect_equal(importerConfiguration$timeUnit, ospUnits$Time$h)
  expect_equal(importerConfiguration$isTimeUnitFromColumn, FALSE)
  # All 10 columns that group the data sets are mapped to a meta data entry
  expect_equal(importerConfiguration$groupingColumns, character())
  expect_equal(length(importerConfiguration$metaDataColumns), 10)
  expect_equal(importerConfiguration$sheets, character())
})

test_that("it can load a data importer configuration with units from columns", {
  configurationPath <- getTestDataFilePath(
    "dataImporterConfiguration_UnitFromColumn.xml"
  )
  importerConfiguration <- loadDataImporterConfiguration(configurationPath)
  expect_equal(importerConfiguration$timeColumn, "Time [h]")
  expect_equal(importerConfiguration$errorColumn, "Error [ng/ml]")
  expect_equal(
    importerConfiguration$measurementColumn,
    "Concentration (mass)[ng/ml]"
  )
  expect_equal(importerConfiguration$errorType, DataErrorType$ArithmeticStdDev)
  expect_equal(importerConfiguration$errorUnit, "measurementUnit")
  expect_equal(importerConfiguration$measurementDimension, NULL)
  expect_equal(importerConfiguration$measurementUnit, "measurementUnit")
  expect_equal(importerConfiguration$isMeasurementUnitFromColumn, TRUE)
  expect_equal(importerConfiguration$timeUnit, "TimeUnit")
  expect_equal(importerConfiguration$isTimeUnitFromColumn, TRUE)
  # 10 of the 11 columns that group the data sets are mapped to a meta data
  # entry
  expect_equal(importerConfiguration$groupingColumns, "Group Id")
  expect_equal(length(importerConfiguration$metaDataColumns), 10)
  expect_equal(
    importerConfiguration$sheets,
    c("UnitsFromColumn", "UnitsFromColumn_secondSheet")
  )
})
