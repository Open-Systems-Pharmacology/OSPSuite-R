#' Convert datasets in `DataCombined` to common units
#'
#' @description
#'
#' When multiple (observed and/or simulated) datasets are present in a data
#' frame, they are likely to have different units. This function helps to
#' convert them to a common unit specified by the user.
#'
#' This is especially helpful while plotting since the quantities from different
#' datasets to be plotted on the X-and Y-axis need to have same units to be
#' meaningfully compared.
#'
#' @note
#'
#' Molecular weight is **required** for the conversion between certain
#' dimensions (`Amount`, `Mass`, `Concentration (molar)`, and `Concentration
#' (mass)`). Therefore, if molecular weight is missing for these dimension, the
#' unit conversion will fail.
#'
#' @return A data frame with measurement columns transformed to have common units.
#'
#' @param dataCombined A single instance of `DataCombined` class.
#' @param xUnit,yUnit Target units for `xValues` and `yValues`, respectively. If
#'   not specified (`NULL`), the most frequent unit in the respective column is
#'   selected, preferring observed data over simulated data. `yUnit` is
#'   applied to the y dimension it belongs to; when it belongs to none of them
#'   (e.g. a mass unit for molar data, reachable through a conversion), it is
#'   applied to the first y dimension (concentration dimensions first, see
#'   details). The remaining y dimensions keep their most frequent unit. For
#'   available dimensions and units, see `ospsuite::ospDimensions` and
#'   `ospsuite::ospUnits`, respectively.
#'
#' @return
#'
#' In the returned tibble data frame, the following columns will always be present:
#'
#' name - group - dataType - xValues - xDimension - xUnit - yValues -
#' yErrorValues - yDimension - yUnit - yErrorType - yErrorUnit - molWeight -
#' subjectCount
#'
#' All datasets of a y dimension share one unit. If the data contains several
#' y dimensions that cannot be converted into each other (`Concentration
#' (mass)` and `Concentration (molar)` are merged into one dimension), the
#' `yUnit` and `yDimension` columns contain one entry per dimension.
#'
#' @details
#'
#' The unit selection and conversion are carried out by the same internal
#' functions that the plot functions use, so `convertUnits()` returns the data
#' in the units the plots display. A conversion between mass-based and molar
#' concentration units requires the molecular weight; the `yDimension` column
#' is updated only where the conversion crossed dimensions. The rows of the
#' returned data frame keep their original order.
#'
#' @family data-combined
#'
#' @examples
#' # simulated data
#' simFilePath <- system.file("extdata", "Aciclovir.pkml", package = "ospsuite")
#' sim <- loadSimulation(simFilePath)
#' simResults <- runSimulations(sim)[[1]]
#' outputPath <- "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)"
#'
#' # observed data
#' obsData <- lapply(
#'   c("ObsDataAciclovir_1.pkml", "ObsDataAciclovir_2.pkml", "ObsDataAciclovir_3.pkml"),
#'   function(x) loadDataSetFromPKML(system.file("extdata", x, package = "ospsuite"))
#' )
#' names(obsData) <- lapply(obsData, function(x) x$name)
#'
#'
#' # Create a new instance of `DataCombined` class
#' myDataCombined <- DataCombined$new()
#'
#' # Add simulated results
#' myDataCombined$addSimulationResults(
#'   simulationResults = simResults,
#'   quantitiesOrPaths = outputPath,
#'   groups = "Aciclovir PVB"
#' )
#'
#' # Add observed data set
#' myDataCombined$addDataSets(obsData$`Vergin 1995.Iv`, groups = "Aciclovir PVB")
#'
#' convertUnits(
#'   myDataCombined,
#'   xUnit = ospUnits$Time$s,
#'   yUnit = ospUnits$`Concentration [mass]`$`µg/l`
#' )
#'
#' @export
convertUnits <- function(dataCombined, xUnit = NULL, yUnit = NULL) {
  .validateScalarDataCombined(dataCombined)

  # Extract combined data frame
  combinedData <- dataCombined$toDataFrame()

  # Return early if there is no data to convert
  if (is.null(combinedData) || nrow(combinedData) == 0L) {
    return(combinedData)
  }

  # Getting all datasets to have the same units with the same unit conversion
  # that the plotting functions use, so that the result matches what they
  # display
  return(.unitConverter(data = combinedData, xUnit = xUnit, yUnit = yUnit))
}

#' Add a residual column to paired observed/predicted data
#'
#' @description
#' Calculates residuals between observed and predicted values and adds them as
#' a new column to the provided data frame or data table. The calculation
#' supports three scaling methods: `"log"`, `"linear"` (alias `"lin"`), and
#' `"ratio"`.
#'
#' @details
#' ## Scaling Methods
#'
#' - **`"linear"` / `"lin"`**: Absolute residuals as
#'   \eqn{residual = predicted - observed}.
#' - **`"log"`**: Log-scale residuals as
#'   \eqn{residual = \log(predicted) - \log(observed)}.
#'   Data points where the observed or predicted value is zero or negative
#'   produce undefined logarithms; these are set to `NaN` and a warning is
#'   issued reporting the number of such points.
#' - **`"ratio"`**: Ratio of observed to predicted as
#'   \eqn{residual = observed / predicted}.
#'   A warning is issued when predicted values are zero or negative.
#'
#' @param pairedData A `data.frame` or `data.table` containing paired observed
#'   and predicted values. The columns specified by `observed` and `predicted`
#'   must exist.
#' @param observed A string specifying the column name for observed values.
#'   Default is `"yValuesObserved"`.
#' @param predicted A string specifying the column name for predicted
#'   (simulated) values. Default is `"yValuesSimulated"`.
#' @param residuals A string specifying the name for the new residuals column
#'   to be added. Default is `"residualValues"`.
#' @param scaling A character string specifying the scaling method.  One of
#'   `"log"` (default), `"linear"` (or `"lin"` / `"identity"`), or `"ratio"`.
#'
#' @return The input `pairedData` with an additional column named according to
#'   the `residuals` argument.  The column carries a `"label"` attribute
#'   describing how residuals were computed (e.g.
#'   `"residuals\nlog(predicted) - log(observed)"`), which can be used as a
#'   y-axis label in plots.
#'
#' @family data-combined
#'
#' @examples
#' \dontrun{
#' paired <- data.frame(
#'   yValuesObserved  = c(1, 2, 4),
#'   yValuesSimulated = c(1.1, 1.9, 3.8)
#' )
#' addResidualColumn(paired, scaling = "log")
#' addResidualColumn(paired, scaling = "linear")
#' addResidualColumn(paired, scaling = "ratio")
#' }
#'
#' @export
addResidualColumn <- function(
  pairedData,
  observed = "yValuesObserved",
  predicted = "yValuesSimulated",
  residuals = "residualValues",
  scaling = "log"
) {
  validateIsOfType(pairedData, "data.frame", nullAllowed = FALSE)
  validateIsString(observed)
  validateIsString(predicted)
  validateIsString(residuals)

  scaling <- match.arg(
    scaling,
    choices = c("log", "linear", "lin", "identity", "ratio")
  )

  if (!observed %in% names(pairedData)) {
    stop(messages$residualsColumnNotFound(observed))
  }
  if (!predicted %in% names(pairedData)) {
    stop(messages$residualsColumnNotFound(predicted))
  }

  obsVals <- pairedData[[observed]]
  predVals <- pairedData[[predicted]]

  # `identity` is kept as an alias of `linear` for backward compatibility with
  # scripts written for the removed tlf-based plot functions
  if (scaling %in% c("linear", "lin", "identity")) {
    residualVals <- predVals - obsVals
    label <- "residuals\npredicted - observed"
  } else if (scaling == "log") {
    nonPositive <- (!is.na(obsVals) & obsVals <= 0) |
      (!is.na(predVals) & predVals <= 0)
    nNonPositive <- sum(nonPositive, na.rm = TRUE)
    logObs <- log(obsVals)
    logPred <- log(predVals)
    residualVals <- logPred - logObs
    residualVals[nonPositive] <- NaN
    if (nNonPositive > 0) {
      warning(messages$residualsLogNonPositive(nNonPositive))
    }
    label <- "residuals\nlog(predicted) - log(observed)"
  } else {
    # ratio
    nonPositivePred <- !is.na(predVals) & predVals <= 0
    nNonPositive <- sum(nonPositivePred, na.rm = TRUE)
    residualVals <- obsVals / predVals
    residualVals[nonPositivePred] <- NaN
    if (nNonPositive > 0) {
      warning(messages$residualsRatioPredNonPositive(nNonPositive))
    }
    label <- "residuals\nobserved / predicted"
  }

  pairedData[[residuals]] <- residualVals
  attr(pairedData[[residuals]], "label") <- label

  return(pairedData)
}

#' Calculate residuals for datasets in `DataCombined`
#'
#' @description
#' Computes residuals between observed and simulated datasets by interpolating
#' simulated values to observed time points and calculating the difference
#' according to the specified scaling method.
#'
#' @details
#' ## Algorithm Overview
#'
#' The function performs the following steps to calculate residuals:
#'
#' 1. **Unit Harmonization**: All datasets are converted to common units
#'    (specified by `xUnit` and `yUnit` parameters) to ensure consistent
#'    calculations. The units are selected from all datasets with the same
#'    internal unit selection that the residual plot functions use, so both
#'    produce residuals in the same units for the same data; only the pairable
#'    datasets are converted and checked. Residuals are only meaningful for a
#'    single y dimension; if the pairable data contains more than one y
#'    dimension (after merging the concentration dimensions `Concentration
#'    (mass)` and `Concentration (molar)`), an error is raised.
#'
#' 2. **Data Validation and Pairing**: For each group in the data, the function
#'    pairs observed datasets with simulated datasets. Any unpaired datasets
#'    (observed without corresponding simulated or vice versa) are removed.
#'
#' 3. **Interpolation**: For each observed-simulated pair, the function uses
#'    linear interpolation to estimate simulated values at the exact time points
#'    where observations exist:
#'    - With 2+ simulated points: Linear interpolation via `stats::approx()`
#'    - With 1 simulated point: Direct matching for identical x-values only
#'    - With 0 simulated points: All residuals set to NA
#'
#' 4. **Residual Calculation**: Residuals are computed based on the scaling method:
#'    - **Linear scaling** (`"lin"` / `"linear"`):
#'      \deqn{residual = y_{simulated} - y_{observed}}
#'    - **Logarithmic scaling** (`"log"`):
#'      \deqn{residual = \log(y_{simulated}) - \log(y_{observed})}
#'      Data points where the observed or predicted value is zero or negative
#'      produce undefined logarithms.  These residuals are set to `NaN` and a
#'      warning is emitted reporting the number of such points.  The affected
#'      rows are excluded from the returned data frame.
#'    - **Ratio scaling** (`"ratio"`):
#'      \deqn{residual = y_{observed} / y_{simulated}}
#'
#' ## Important Notes
#'
#' - Residuals can only be computed when both observed and simulated data exist
#'   for the same group
#' - Interpolation does not extrapolate beyond the range of simulated data
#'   (returns NA for observed points outside simulated time range)
#' - NA and NaN residual values are automatically filtered from the output
#' - When multiple observed/simulated datasets exist in a group, all possible
#'   pairs are evaluated
#'
#' @param dataCombined A single instance of `DataCombined` class containing both
#'   observed and simulated datasets to be compared.
#' @param scaling A character specifying the scaling method for residual
#'   calculation.  Accepted values are `"lin"` / `"linear"` for linear residuals
#'   (simulated - observed), `"log"` for logarithmic residuals
#'   (log(simulated) - log(observed)), or `"ratio"` for the ratio of observed
#'   to simulated (observed / simulated).
#' @param xUnit,yUnit Target units for `xValues` and `yValues`, respectively. If
#'   not specified (`NULL`), the most frequent unit in the respective column is
#'   selected, preferring observed data over simulated data, and `yUnit`
#'   replaces the unit of the (single) y dimension. For available dimensions
#'   and units, see `ospsuite::ospDimensions` and `ospsuite::ospUnits`.
#'
#' @return
#' A tibble (data frame) containing paired observed-simulated data with calculated
#' residuals. The following columns will be present:
#'
#' \describe{
#'   \item{group}{Grouping identifier from the original DataCombined object}
#'   \item{name}{Name of the observed dataset}
#'   \item{nameSimulated}{Name of the paired simulated dataset}
#'   \item{xValues}{X-axis values (typically time points) from observed data}
#'   \item{xUnit}{Unit of x-values after harmonization}
#'   \item{xDimension}{Dimension of x-values (e.g., "Time")}
#'   \item{yValuesObserved}{Observed y-values at each x-point}
#'   \item{yValuesSimulated}{Simulated y-values interpolated to observed x-points}
#'   \item{residualValues}{Calculated residuals (method depends on scaling parameter)}
#'   \item{yUnit}{Unit of y-values after harmonization}
#'   \item{yDimension}{Dimension of y-values (e.g., "Concentration")}
#'   \item{yErrorValues}{Error values from observed data (if available)}
#'   \item{yErrorType}{Type of error (e.g., "SD", "SE")}
#'   \item{yErrorUnit}{Unit of error values}
#'   \item{lloq}{Lower limit of quantification (if available)}
#'   \item{subjectCount}{Number of subjects of the observed dataset (`NA` if
#'   not set)}
#' }
#'
#' Returns `NULL` with a warning if no pairable datasets are found.
#'
#' @family data-combined
#'
#' @examples
#' calculateResiduals(dataCombinedAciclovir, scaling = "linear")
#' @export
calculateResiduals <- function(
  dataCombined,
  scaling,
  xUnit = NULL,
  yUnit = NULL
) {
  nameSimulated <- NULL

  .validateScalarDataCombined(dataCombined)

  combinedData <- dataCombined$toDataFrame()

  # Getting all datasets to have the same units with the same unit conversion
  # that the residual plot functions use. The target units are selected from
  # *all* datasets — so that the residuals are computed in the same units as
  # in the plots — but only the pairable datasets are converted and checked:
  # the others are removed below anyways, and they may belong to other y
  # dimensions or miss the molecular weight required to convert them.
  combinedData <- .convertPairableDataToUnits(
    data = combinedData,
    xUnit = xUnit,
    yUnit = yUnit
  )

  # Return early if there are no pair-able datasets present
  if (nrow(combinedData) == 0L) {
    warning(messages$residualsCanNotBeComputed())
    return(NULL)
  }

  # Create observed versus simulated paired data using interpolation for each
  # grouping level and combine the resulting data frames in a row-wise manner.
  #
  # Both of these routines will be carried out by `dplyr::group_modify()`.
  pairedData <- combinedData |>
    dplyr::group_by(group) |>
    dplyr::group_modify(.f = ~ .extractResidualsToTibble(.x, scaling)) |>
    dplyr::ungroup() |>
    dplyr::relocate(group, name, nameSimulated)

  return(pairedData)
}

#' Created observed versus simulated paired data
#'
#' @param data A data frame from `DataCombined$toDataFrame()`, which has been
#'   further tidied using `.convertPairableDataToUnits()` (unit selection from
#'   all datasets, removal of the unpairable datasets and unit conversion).
#'
#' @keywords internal
.extractResidualsToTibble <- function(data, scaling) {
  # The number of subjects is missing in plot data not created by
  # `DataCombined` and in `DataCombined` objects saved with an earlier version
  if (!"subjectCount" %in% colnames(data)) {
    data$subjectCount <- NA_integer_
  }

  observedList <- split(dplyr::filter(data, dataType == "observed"), ~name)
  simulatedList <- split(dplyr::filter(data, dataType == "simulated"), ~name)

  obsSimPairs <- tidyr::expand_grid(
    observedName = names(observedList),
    simulatedName = names(simulatedList)
  )

  resultList <- vector("list", nrow(obsSimPairs))

  for (i in seq_len(nrow(obsSimPairs))) {
    observedName <- obsSimPairs$observedName[[i]]
    simulatedName <- obsSimPairs$simulatedName[[i]]

    observedData <- observedList[[observedName]]
    simulatedData <- simulatedList[[simulatedName]]

    # If available, error values will be useful for plotting error bars in the
    # scatter plot. Even if not available, add missing values to be consistent.
    if ("yErrorValues" %in% colnames(data)) {
      yErrorValues <- data$yErrorValues[data$dataType == "observed"]
    } else {
      yErrorValues <- rep(NA_real_, nrow(observedData))
    }

    # Most of the columns in the observed data frame should also be included in
    # the paired data frame for completeness.
    pairedData <- dplyr::select(
      observedData,
      # Identifier column
      name,
      # Everything related to the X-variable
      "xValues",
      "xUnit",
      "xDimension",
      dplyr::matches("^x"),
      # Everything related to the Y-variable
      "yValuesObserved" = "yValues",
      "yUnit",
      "yDimension",
      dplyr::matches("^y"),
      # lower limit of quantification
      "lloq",
      # number of subjects
      "subjectCount"
    )

    pairedData$nameSimulated <- simulatedName

    # Add predicted values

    # Interpolation with stats::approx requires at least 2 simulated points.
    # With 2 or more points, perform linear interpolation.
    if (nrow(simulatedData) >= 2) {
      # `rule = 1` returning NA for any observed points outside the simulated x-range
      interpolatedYValues <- stats::approx(
        x = simulatedData$xValues,
        y = simulatedData$yValues,
        xout = observedData$xValues,
        rule = 1
      )$y
    } else if (nrow(simulatedData) == 1) {
      # With exactly 1 simulated point, assign the simulated yValue to observed xValues that exactly match the simulated xValue.
      interpolatedYValues <- ifelse(
        observedData$xValues == simulatedData$xValues,
        simulatedData$yValues,
        NA_real_
      )
    } else {
      # No simulated data points: all interpolated values should be NA.
      interpolatedYValues <- rep(NA_real_, length(observedData$xValues))
    }

    pairedData$yValuesSimulated <- interpolatedYValues

    # Residual computation uses addResidualColumn, which handles log/linear/ratio
    # scaling. For log scaling, zero or negative values produce NaN with a warning.
    pairedData <- addResidualColumn(
      pairedData,
      observed = "yValuesObserved",
      predicted = "yValuesSimulated",
      residuals = "residualValues",
      scaling = scaling
    )

    # some residual values might turn out to be NA/NaN (for example, when
    # extrapolating or when log of zero/negative values is undefined)
    # they are not returned in the output tibble
    resultList[[i]] <- dplyr::filter(pairedData, !is.na(residualValues))
  }

  return(rbindlist(resultList))
}

#' Remove unpairable datasets for computing residuals
#'
#' @description
#'
#' Computing residuals by definition requires that data should be in pairs, i.e.
#' for every simulated dataset in a given group, there should also be a
#' corresponding observed dataset.
#'
#' To this end, current function removes the following datasets:
#'
#' - Datasets which haven't been assigned to any group.
#' - Datasets that are not part of a pair (i.e. a simulated dataset without
#'   observed dataset partner, and vice versa).
#'
#' @param data A data frame returned by `DataCombined$toDataFrame()`.
#'
#' @examples
#'
#' df <- dplyr::tribble(
#'   ~name, ~dataType, ~group,
#'   "Sim1", "Simulated", "GroupA",
#'   "Sim2", "Simulated", "GroupA",
#'   "Obs1", "Observed", "GroupB",
#'   "Obs2", "Observed", "GroupB",
#'   "Sim3", "Simulated", "GroupC",
#'   "Obs3", "Observed", "GroupC",
#'   "Sim4", "Simulated", "GroupD",
#'   "Obs4", "Observed", "GroupD",
#'   "Obs5", "Observed", "GroupD",
#'   "Sim5", "Simulated", "GroupE",
#'   "Sim6", "Simulated", "GroupE",
#'   "Obs7", "Observed", "GroupE",
#'   "Sim7", "Simulated", "GroupF",
#'   "Sim8", "Simulated", "GroupF",
#'   "Obs8", "Observed", "GroupF",
#'   "Obs9", "Observed", "GroupF",
#'   "Sim9", "Simulated", NA,
#'   "Obs10", "Observed", NA
#' )
#'
#' # original
#' df
#'
#' # transformed
#' ospsuite:::.removeUnpairableDatasets(df)
#'
#' @keywords internal
.removeUnpairableDatasets <- function(data) {
  # Record original dataset names before filtering
  originalDatasets <- unique(data$name)

  # Remove datasets that don't belong to any group.
  data <- dplyr::filter(data, !is.na(group))

  # Remove groups (and the datasets therein) with only one type (either only
  # observed or only simulated) of dataset.
  data <- data |>
    dplyr::group_by(group) |>
    dplyr::filter(length(unique(dataType)) > 1L) |>
    dplyr::ungroup()

  # Compare to find which datasets were removed
  finalDatasets <- unique(data$name)

  # Inform the user about which (if any) datasets were removed.
  if (length(finalDatasets) < length(originalDatasets)) {
    missingDatasets <- originalDatasets[!originalDatasets %in% finalDatasets]

    message(messages$printMultipleEntries(
      header = messages$unpairableDatasetsRemoved(),
      entries = missingDatasets
    ))
  }

  return(data)
}

#' Validate that single instance of `DataCombined`
#'
#' @examples
#' ospsuite:::.validateScalarDataCombined(DataCombined$new()) # okay
#' # ospsuite:::.validateScalarDataCombined(list(DataCombined$new(), DataCombined$new())) # error
#'
#' @keywords internal
.validateScalarDataCombined <- function(dataCombined) {
  validateIsOfType(dataCombined, "DataCombined")
  validateIsSameLength(objectCount(dataCombined), 1L)
}


#' Validate arguments provided as vectors
#'
#' @details
#'
#' Cleaning an argument provided as (atomic or generic) vector involves:
#'
#' - Checking that it is of expected length.
#' - Checking for `NULL` or other special constants (`NaN`, `Inf`, `NA` of the
#'   wrong type) and standardizing them to `NA` of desired data type.
#' - Checking that each element in the vector is of expected data type.
#' - Making sure that an atomic vector is always returned, irrespective of if
#'   the input was a list or an atomic vector.
#'
#' @param arg A vector of arguments.
#' @param expectedLength An integer to denote the expected length of the vector.
#' @inheritParams ospsuite.utils::validateIsOfType
#'
#' @return
#' An atomic vector of desired data type.
#'
#' @examples
#' ospsuite:::.cleanVectorArgs(list(1, 2, NA, NULL), 4L, "numeric")
#' @keywords internal
.cleanVectorArgs <- function(arg = NULL, expectedLength = NULL, type) {
  # Return early if no argument was specified
  if (is.null(arg)) {
    return(NULL)
  }

  # Check that the argument is not empty
  validateIsNotEmpty(arg)

  # validate the length of vector arguments
  if (!is.null(expectedLength)) {
    validateIsOfLength(arg, expectedLength)
  }

  # convert `NULL`s or logical `NA`s to `NA` of required type

  # Note that `purrr::map()` will return a list
  arg <- purrr::map(arg, function(x) toMissingOfType(x, type))

  # validate the type of arguments

  # `nullAllowed = TRUE` is necessary because `NULL` in vector arguments is
  # used to specify no change for the corresponding dataset
  validateIsOfType(arg, type, nullAllowed = TRUE)

  # arguments are still in a list
  # flatten them to an atomic vector of required type
  arg <- flattenList(arg, type)

  return(arg)
}
