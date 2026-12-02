#' Loads data (typically observed data) from a PKML file and creates a `DataSet` from it.
#' The pkml files are typically exported from PK-Sim or MoBi.
#'
#' @param filePath Full path of pkml file containing the observed data to load
#'
#' @examples
#' filePath <- system.file("extdata", "ObsDataAciclovir_1.pkml", package = "ospsuite")
#'
#' obsData <- loadDataSetFromPKML(filePath)
#' @export
loadDataSetFromPKML <- function(filePath) {
  dataRepository <- .loadDataRepositoryFromPKML(filePath)
  return(DataSet$new(dataRepository = dataRepository))
}

#' Save the `DataSet` to pkml
#' @details Save the `DataSet` to a pkml file that can be loaded by MoBi
#'
#' @param dataSet The `DataSet` object
#' @param filePath Path where the pkml file will be created
#' @export
#'
#' @examples
#' \dontrun{
#' dataSet <- DataSet$new(name = "NewDataSet")
#' dataSet$setValues(xValues = c(1, 2, 3, 4, 5), yValues = c(10, 20, 30, 40, 50))
#' dataSet$saveToPKML(filePath = "../ObsData.pkml")
#' }
saveDataSetToPKML <- function(dataSet, filePath) {
  validateIsString(filePath)
  validateIsOfType(dataSet, "DataSet")
  filePath <- path.expand(filePath)
  dataRepositoryTask <- .getCoreTaskFromCache("DataRepositoryTask")
  dataRepositoryTask$call(
    "SaveDataRepository",
    dataSet$dataRepository,
    filePath
  )
}

#' Converts a list of `DataSet` objects to a data.frame
#'
#' @param dataSets A list of `DataSet` objects or a single `DataSet`
#'
#' @return
#'
#' DataSet objects as data.frame with columns name, xValues, yValues,
#' yErrorValues, xDimension, xUnit, yDimension, yUnit, yErrorType, yErrorUnit,
#' molWeight, lloq, subjectCount, and a column for each meta data that is
#' present in any `DataSet`.
#'
#' @export
dataSetToDataFrame <- function(dataSets) {
  dataSets <- c(dataSets)
  validateIsOfType(dataSets, "DataSet")

  obsData <- data.frame(
    name = .makeDataFrameColumn(dataSets, "name"),
    xValues = .makeDataFrameColumn(dataSets, "xValues"),
    yValues = .makeDataFrameColumn(dataSets, "yValues"),
    yErrorValues = .makeDataFrameColumn(dataSets, "yErrorValues"),
    xDimension = .makeDataFrameColumn(dataSets, "xDimension"),
    xUnit = .makeDataFrameColumn(dataSets, "xUnit"),
    yDimension = .makeDataFrameColumn(dataSets, "yDimension"),
    yUnit = .makeDataFrameColumn(dataSets, "yUnit"),
    yErrorType = .makeDataFrameColumn(dataSets, "yErrorType"),
    yErrorUnit = .makeDataFrameColumn(dataSets, "yErrorUnit"),
    molWeight = .makeDataFrameColumn(dataSets, "molWeight"),
    lloq = .makeDataFrameColumn(dataSets, "LLOQ"),
    subjectCount = .makeDataFrameColumn(dataSets, "subjectCount"),
    stringsAsFactors = FALSE
  )

  # add one column for each metaData that is present in any DataSet. The
  # number of subjects is stored as meta data, but already has its own column.
  metaDataNames <- unique(unlist(
    lapply(dataSets, \(x) names(x$metaData)),
    use.names = F
  ))
  for (name in setdiff(metaDataNames, .subjectCountMetaDataName)) {
    obsData[[name]] <- .makeDataFrameColumn(
      dataSets,
      "metaData",
      metaDataName = name
    )
  }

  # consistently return a (classical) data frame
  return(obsData)
}

#' Create a vector of the right length for a certain property of a `DataSet`
#'
#' @param dataSets A list of `dataSet` objects or a single `dataSet`.
#' @param property The property to create the vector for.
#' @param metaDataName The name of the metaData to create the vector for.
#'
#' @return A vector of length corresponding to dataSet$xValues containing the property values.
#'
#' @keywords internal
.makeDataFrameColumn <- function(dataSets, property, metaDataName = NULL) {
  unlist(
    # unlist to return a vector containing all dataSets data
    lapply(
      dataSets,
      function(dataSet) {
        # Get the property only once, as getting it can be expensive (values
        # and `subjectCount` are read from .NET)
        value <- dataSet[[property]]
        if (!is.null(metaDataName)) {
          value <- value[[metaDataName]]
        }
        len <- length(value)

        if (len == 0) {
          # If property is empty, return NA vector of xValues length
          if (property %in% c("yErrorType", "yErrorUnit")) {
            rep(NA_character_, length(dataSet$xValues))
          } else if (property == "subjectCount") {
            rep(NA_integer_, length(dataSet$xValues))
          } else {
            rep(NA_real_, length(dataSet$xValues))
          }
        } else if (len == 1) {
          # if property is a single value, return value vector of xValues length
          rep(value, length(dataSet$xValues))
        } else {
          # if property is a vector, return it directly
          value
        }
      }
    ),
    use.names = FALSE
  )
}


#' @rdname dataSetToDataFrame
#' @param names Optional character vector of custom names to assign to the datasets.
#'   If provided, must have the same length as the number of DataSet objects.
#'   This allows renaming datasets, which is particularly useful when multiple
#'   datasets have the same original name.
#' @examples
#' # Create datasets with duplicate names
#' ds1 <- DataSet$new(name = "Obs")
#' ds1$setValues(xValues = c(1, 2), yValues = c(10, 20))
#'
#' ds2 <- DataSet$new(name = "Obs")
#' ds2$setValues(xValues = c(3, 4), yValues = c(30, 40))
#'
#' # Convert to tibble with custom names
#' tibble_data <- dataSetToTibble(list(ds1, ds2), names = c("Study1", "Study2"))
#' unique(tibble_data$name) # Returns c("Study1", "Study2")
#'
#' @export
dataSetToTibble <- function(dataSets, names = NULL) {
  # Store the original dataSets before conversion for naming logic
  # Ensure originalDataSets is always a list/vector for consistent handling
  originalDataSets <- c(dataSets)

  obsData <- dataSetToDataFrame(dataSets)

  # Apply custom naming if provided
  if (!is.null(names)) {
    # Get the original dataset names from the input
    # Handle case where dataset might not have a name property
    original_names <- vapply(
      originalDataSets,
      function(ds) {
        if (!is.null(ds$name)) {
          return(ds$name)
        } else {
          return("")
        }
      },
      character(1)
    )

    # Validate names length matches number of datasets
    if (length(names) != length(original_names)) {
      stop(sprintf(
        "Length of 'names' (%d) must match number of datasets (%d)",
        length(names),
        length(original_names)
      ))
    }

    # Vectorized renaming using rep() for better performance
    n_rows_per_dataset <- vapply(
      originalDataSets,
      function(ds) length(ds$xValues),
      integer(1)
    )
    obsData$name <- rep(names, times = n_rows_per_dataset)
  }

  # consistently return a tibble data frame
  return(dplyr::as_tibble(obsData))
}

#' Load data sets from excel
#'
#' @details Load observed data from an excel file using an importer configuration
#'
#' The values of all grouping columns of the configuration are added to the
#' meta data of the loaded data sets. The values of a column that is mapped to
#' a meta data entry (see `DataImporterConfiguration$metaDataColumns`) are
#' stored under the name of this entry.
#'
#' To read the number of subjects of aggregated data (`DataSet$subjectCount`),
#' the column that holds it must be mapped to the meta data entry
#' `Subject count`, e.g. with
#' `importerConfiguration$addMetaDataColumn("N", "Subject count")`. A grouping
#' column named `Subject count` also works.
#' `createImporterConfigurationForFile()` maps a column named `Subject count`
#' automatically. If the configuration has a grouping column `Subject count`,
#' for example from a configuration that was created with an earlier version
#' of ospsuite, and the file has no column with this name, the import fails.
#' Remove this grouping column with
#' `importerConfiguration$removeGroupingColumn("Subject count")`. The same
#' holds for a column that is mapped to a meta data entry; remove the mapping
#' with `importerConfiguration$removeMetaDataColumn()`.
#'
#' A grouping column `OutputPath` fills `DataSet$outputPath`, the path of the
#' simulation output that each data set belongs to.
#'
#' @param xlsFilePath Path to the excel file with the data
#' @param importerConfigurationOrPath An object of type `DataImporterConfiguration` that is valid
#'  for the excel file or a path to a XML file with stored configuration
#' @param importAllSheets `r lifecycle::badge("deprecated")` If `FALSE` (default), only sheets specified in the
#' `importerConfiguration` or in the `sheets` parameter will be loaded. If `TRUE`,
#' an attempt to load all sheets is performed. If any sheet does not comply with the
#' configuration, an error is thrown. When set to `TRUE`, this parameter takes priority
#' over the `sheets` parameter and configuration sheets.
#'
#' **Deprecated**: Use `sheets = NULL` instead. This parameter will be removed in version 14.
#' @param sheets Character vector of sheet names to load, or `NULL` (default).
#' An empty character vector (`character(0)`) is treated the same as `NULL`.
#' If `NULL` and `importAllSheets` is `FALSE`, the sheets defined in the `importerConfiguration` will be used.
#' If the configuration has no sheets defined and `sheets` is `NULL` and `importAllSheets` is `FALSE`, all sheets
#' will be loaded. If a character vector is provided, only the specified sheets
#' will be loaded, overriding any sheets defined in the `importerConfiguration` (unless `importAllSheets = TRUE`).
#'
#' @return A named set of `DataSet` objects. The naming is defined by the property
#' `importerConfiguration$namingPattern`.
#' @export
#'
#' @examples
#'
#' xlsFilePath <- system.file(
#'   "extdata", "CompiledDataSet.xlsx",
#'   package = "ospsuite"
#' )
#'
#' # When sheet is specified, it is automatically added to the configuration
#' importerConfiguration <- createImporterConfigurationForFile(
#'   xlsFilePath,
#'   sheet = "TestSheet_1"
#' )
#'
#' dataSets <- loadDataSetsFromExcel(
#'   xlsFilePath = xlsFilePath,
#'   importerConfigurationOrPath = importerConfiguration
#' )
#'
#' # Load specific sheets using the sheets parameter
#' dataSets <- loadDataSetsFromExcel(
#'   xlsFilePath = xlsFilePath,
#'   importerConfigurationOrPath = importerConfiguration,
#'   sheets = c("TestSheet_1", "TestSheet_2")
#' )
#'
#' \dontrun{
#' # Load all sheets by setting sheets to NULL and no sheets in configuration
#' importerConfiguration <- createImporterConfigurationForFile(xlsFilePath)
#' dataSets <- loadDataSetsFromExcel(
#'   xlsFilePath = xlsFilePath,
#'   importerConfigurationOrPath = importerConfiguration,
#'   sheets = NULL
#' )
#' }
loadDataSetsFromExcel <- function(
  xlsFilePath,
  importerConfigurationOrPath,
  importAllSheets = FALSE,
  sheets = NULL
) {
  validateIsString(xlsFilePath)
  importerConfiguration <- importerConfigurationOrPath
  if (is.character(importerConfigurationOrPath)) {
    importerConfiguration <- loadDataImporterConfiguration(
      importerConfigurationOrPath
    )
  }
  validateIsOfType(importerConfiguration, "DataImporterConfiguration")

  # Deprecation warning for importAllSheets parameter
  if (!missing(importAllSheets) && importAllSheets != FALSE) {
    lifecycle::deprecate_soft(
      when = "12.4.2",
      what = "loadDataSetsFromExcel(importAllSheets)",
      with = "loadDataSetsFromExcel(sheets)",
      details = "Use `sheets = NULL` to load all sheets. This parameter will be removed in version 14."
    )
  }

  validateIsLogical(importAllSheets)

  # Treat an empty character vector the same as `NULL` so it falls back to the
  # configuration/all-sheets logic instead of overriding with no sheets.
  if (!is.null(sheets) && length(sheets) == 0) {
    sheets <- NULL
  }

  # Validate sheets parameter
  if (!is.null(sheets)) {
    validateIsString(sheets)
  }

  # Determine which sheets to use and whether to import all
  # Priority: importAllSheets > sheets parameter > configuration sheets
  if (importAllSheets) {
    # If importAllSheets is TRUE, import all sheets
    shouldImportAll <- TRUE
  } else if (!is.null(sheets)) {
    # If sheets parameter is provided, use it and override configuration
    # Store original sheets from configuration and restore them on exit, also
    # when the import fails
    originalSheets <- importerConfiguration$sheets
    on.exit(importerConfiguration$sheets <- originalSheets, add = TRUE)
    importerConfiguration$sheets <- sheets
    shouldImportAll <- FALSE
  } else {
    # Use sheets from configuration
    # If configuration has no sheets defined, import all
    configSheets <- importerConfiguration$sheets
    shouldImportAll <- length(configSheets) == 0
  }

  dataImporterTask <- .getCoreTaskFromCache("DataImporterTask")
  dataImporterTask$set("IgnoreSheetNamesAtImport", shouldImportAll)
  dataRepositories <- dataImporterTask$call(
    "ImportExcelFromConfiguration",
    importerConfiguration,
    xlsFilePath
  )

  dataSets <- lapply(dataRepositories, function(x) {
    repository <- DataRepository$new(x)
    DataSet$new(dataRepository = repository)
  })
  names(dataSets) <- lapply(dataSets, function(x) {
    x$name
  })

  return(dataSets)
}

#' Creates a list of `DataSet` objects from a `data.frame`
#'
#' @details Creates `DataSet` objects from a `data.frame` with the same structure
#' as returned by [dataSetToDataFrame()]. Each unique value in the `name` column
#' results in one `DataSet` object.
#' Any columns beyond the standard columns (`name`, `xValues`, `yValues`,
#' `yErrorValues`, `xDimension`, `xUnit`, `yDimension`, `yUnit`, `yErrorType`,
#' `yErrorUnit`, `molWeight`, `lloq`, `subjectCount`) will be added as meta
#' data. A column `OutputPath` (as returned by [dataSetToDataFrame()]) or
#' `outputPath` fills `DataSet$outputPath`. Numbers in these columns are
#' converted to text. If both columns hold a path for a data set, `OutputPath`
#' is used. Because of this, a column `outputPath` is never added as meta data.
#'
#' @param data A `data.frame` with at minimum the columns `name`, `xValues`,
#'   and `yValues`. Optional standard columns: `yErrorValues`, `xDimension`,
#'   `xUnit`, `yDimension`, `yUnit`, `yErrorType`, `yErrorUnit`, `molWeight`,
#'   `lloq`, `subjectCount`. Any additional columns are treated as meta data
#'   entries.
#'
#' @return A named list of `DataSet` objects, named by the `name` column.
#' @export
#'
#' @examples
#' dataSet <- DataSet$new(name = "MyData")
#' dataSet$setValues(xValues = c(1, 2, 3), yValues = c(10, 20, 30))
#' df <- dataSetToDataFrame(dataSet)
#' dataSets <- dataSetsFromDataFrame(df)
dataSetsFromDataFrame <- function(data) {
  validateIsOfType(data, "data.frame")

  # Validate required columns
  requiredCols <- c("name", "xValues", "yValues")
  missingCols <- setdiff(requiredCols, names(data))
  if (length(missingCols) > 0) {
    stop(messages$errorMissingColumns(missingCols))
  }

  # Standard columns that correspond to DataSet properties
  standardCols <- c(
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
    .outputPathColumns
  )

  # Columns that are treated as meta data
  metaDataCols <- setdiff(names(data), standardCols)

  # Validate that all name values are non-NA and non-empty
  if (any(is.na(data$name) | data$name == "")) {
    stop(messages$errorInvalidDataSetNames())
  }

  # Create one DataSet per unique name
  dataSetNames <- unique(data$name)

  dataSets <- lapply(dataSetNames, function(dsName) {
    subset <- data[data$name == dsName, ]
    # With `outputPath = TRUE`, the values are converted to text and blank
    # paths are ignored like missing values
    .getSingleNonNaValue <- function(columnName, outputPath = FALSE) {
      vals <- subset[[columnName]]
      if (outputPath) {
        vals <- .outputPathAsText(vals)
        vals <- vals[!is.na(vals) & !.isBlankOutputPath(vals)]
      }
      vals <- unique(vals)
      vals <- vals[!is.na(vals)]
      if (length(vals) > 1) {
        stop(
          sprintf(
            "Column '%s' has conflicting values within dataset '%s'.",
            columnName,
            dsName
          )
        )
      }
      if (length(vals) == 1) {
        return(vals[[1]])
      }
      # Return NULL when no values are set
      NULL
    }
    ds <- DataSet$new(name = dsName)

    if ("xDimension" %in% names(data)) {
      val <- .getSingleNonNaValue("xDimension")
      if (!is.null(val)) ds$xDimension <- val
    }
    if ("xUnit" %in% names(data)) {
      val <- .getSingleNonNaValue("xUnit")
      if (!is.null(val)) {
        ds$xUnit <- val
      }
    }
    if ("yDimension" %in% names(data)) {
      val <- .getSingleNonNaValue("yDimension")
      if (!is.null(val)) ds$yDimension <- val
    }
    if ("yUnit" %in% names(data)) {
      val <- .getSingleNonNaValue("yUnit")
      if (!is.null(val)) ds$yUnit <- val
    }

    # Determine yErrorValues (NULL if column absent or all NA)
    yErrorValues <- NULL
    if ("yErrorValues" %in% names(data) && !all(is.na(subset$yErrorValues))) {
      yErrorValues <- subset$yErrorValues
    }

    # Set xValues, yValues, and optional yErrorValues
    ds$setValues(
      xValues = subset$xValues,
      yValues = subset$yValues,
      yErrorValues = yErrorValues
    )

    # Set error type and unit AFTER setValues (error column must exist first)
    if (!is.null(yErrorValues)) {
      if ("yErrorType" %in% names(data)) {
        val <- .getSingleNonNaValue("yErrorType")
        if (!is.null(val)) {
          ds$yErrorType <- val
        }
      }
      if ("yErrorUnit" %in% names(data)) {
        val <- .getSingleNonNaValue("yErrorUnit")
        if (!is.null(val)) {
          ds$yErrorUnit <- val
        }
      }
    }

    # Set molWeight
    if ("molWeight" %in% names(data)) {
      val <- .getSingleNonNaValue("molWeight")
      if (!is.null(val)) ds$molWeight <- val
    }

    # Set LLOQ
    if ("lloq" %in% names(data)) {
      val <- .getSingleNonNaValue("lloq")
      if (!is.null(val)) ds$LLOQ <- val
    }

    # Set number of subjects
    if ("subjectCount" %in% names(data)) {
      val <- .getSingleNonNaValue("subjectCount")
      if (!is.null(val)) ds$subjectCount <- val
    }

    # Set output path. The column `OutputPath`, as returned by
    # `dataSetToDataFrame()`, is used first. The column `outputPath` is read
    # only if `OutputPath` holds no path for this data set, so conflicting
    # values in a column that is not used do not cause an error.
    for (col in intersect(.outputPathColumns, names(data))) {
      val <- .getSingleNonNaValue(col, outputPath = TRUE)
      if (!is.null(val)) {
        ds$outputPath <- val
        break
      }
    }

    # Add meta data from extra columns
    for (col in metaDataCols) {
      val <- .getSingleNonNaValue(col)
      if (!is.null(val)) ds$addMetaData(col, val)
    }

    return(ds)
  })

  names(dataSets) <- dataSetNames
  return(dataSets)
}

# Name of the meta data entry that stores `DataSet$subjectCount`. This is the
# standard meta data entry of observed data in OSPSuite.Core
# (`Constants.ObservedData.SUBJECT_COUNT`), shown in PK-Sim and MoBi.
.subjectCountMetaDataName <- "Subject count"

# Names of the standard meta data entries of observed data in OSPSuite.Core
# (`DefaultMetaDataCategoriesForObservedData()`), in the same order.
# `addMetaDataColumn()` and `removeMetaDataColumn()` check the name against this
# list, because .NET ignores an unknown name when a mapping is removed. A test
# compares this list with the one of .NET.
.observedDataMetaDataNames <- c(
  "Species",
  "Organ",
  "Compartment",
  "Molecule",
  "Molecular Weight",
  "Study Id",
  "Subject Id",
  "Gender",
  "Dose",
  "Route",
  .subjectCountMetaDataName
)

# Name of the meta data entry that stores `DataSet$outputPath`. PK-Sim and
# MoBi use this entry to map observed data to a simulation output.
.outputPathMetaDataName <- "OutputPath"

# Columns of `dataSetsFromDataFrame()` that fill `DataSet$outputPath`, in the
# order in which they are used
.outputPathColumns <- c(.outputPathMetaDataName, "outputPath")

#' Convert output paths to text
#'
#' Factors are used by their labels. Numbers are written without scientific
#' notation, e.g. `100000` as `"100000"` and not as `"1e+05"`, so that they can
#' match an output path. Missing values stay missing.
#'
#' @param value Vector of output paths.
#' @return A character vector of the same length.
#' @keywords internal
#' @noRd
.outputPathAsText <- function(value) {
  if (is.numeric(value)) {
    text <- vapply(
      value,
      \(x) format(x, scientific = FALSE, trim = TRUE, digits = 15),
      character(1)
    )
    text[is.na(value)] <- NA_character_
    return(unname(text))
  }
  as.character(value)
}

#' Check if an output path is blank
#'
#' PK-Sim and MoBi treat an `OutputPath` entry that is empty or contains only
#' white space as not set (`string.IsNullOrWhiteSpace()` in .NET). Unicode
#' white space such as a non-breaking space counts as white space, too.
#'
#' @param value Character vector of output paths.
#' @return A logical vector, `TRUE` where the path is blank.
#' @keywords internal
#' @noRd
.isBlankOutputPath <- function(value) {
  !nzchar(trimws(value, whitespace = "[\\h\\v]"))
}

#' Check if a value is a valid number of subjects
#'
#' @param value Value to check.
#'
#' @return `TRUE` if `value` is one positive whole number, `FALSE` otherwise.
#'
#' @keywords internal
#' @noRd
.isValidSubjectCount <- function(value) {
  is.numeric(value) &&
    length(value) == 1 &&
    is.finite(value) &&
    value >= 1 &&
    value <= .Machine$integer.max &&
    value == round(value)
}

#' Parse a value given for the number of subjects
#'
#' @param value A number, or text that contains only digits. Spaces around the
#'   digits are ignored, e.g. from an Excel cell. Other text, e.g. `"1e1"`,
#'   `"0x0C"` or `"n=24"`, is not accepted.
#'
#' @return The number of subjects as numeric, or `NA_real_` if `value` is not
#'   one positive whole number.
#'
#' @keywords internal
#' @noRd
.parseSubjectCount <- function(value) {
  if (is.factor(value)) {
    value <- as.character(value)
  }
  if (is.character(value)) {
    if (length(value) != 1 || is.na(value)) {
      return(NA_real_)
    }
    value <- trimws(value)
    if (!grepl("^[0-9]+$", value)) {
      return(NA_real_)
    }
    value <- as.numeric(value)
  }
  if (!.isValidSubjectCount(value)) {
    return(NA_real_)
  }
  as.numeric(value)
}

#' Read the number of subjects of a data repository through .NET
#'
#' @param dataRepository The `DataRepository` of a `DataSet`.
#' @param dataSetName Name of the data set, used in the warning.
#'
#' @return The number of subjects as integer, or `NULL` if the data set has no
#'   or an empty meta data entry "Subject count". If the stored entry is not a
#'   positive whole number, e.g. because it was added with
#'   `DataRepository$addMetaData()`, a warning is shown and `NULL` is returned.
#'
#' @keywords internal
#' @noRd
.subjectCountFromDataRepository <- function(dataRepository, dataSetName) {
  # .NET returns `NULL` for a missing or empty entry, so the meta data is only
  # read for the warning
  dataRepositoryTask <- .getCoreTaskFromCache("DataRepositoryTask")
  tryCatch(
    dataRepositoryTask$call("GetSubjectCount", dataRepository),
    error = function(e) {
      # .NET throws an `OSPSuiteException` only for an invalid stored value
      if (!grepl("OSPSuiteException", conditionMessage(e), fixed = TRUE)) {
        stop(e)
      }
      warning(
        messages$warningInvalidSubjectCount(
          dataSetName,
          dataRepository$metaData[[.subjectCountMetaDataName]]
        ),
        call. = FALSE
      )
      NULL
    }
  )
}
