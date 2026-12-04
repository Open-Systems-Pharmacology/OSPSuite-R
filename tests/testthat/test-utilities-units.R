# toUni

sim <- loadTestSimulation("simple", loadFromCache = TRUE)
volumePath <- toPathString(c("Organism", "Liver", "Volume"))
par <- getParameter(volumePath, sim)

test_that("It can convert from a value in base unit to a target unit", {
  expect_equal(toUnit(par, 1, "ml"), 1000)
  expect_equal(toUnit(par, 1, "l"), 1)
})

test_that("It can convert from a value in base unit to a target unit with different case", {
  expect_equal(toUnit(par, 1, "mL"), 1000)
  expect_equal(toUnit(par, 1, "L"), 1)
})

test_that("it can convert values given as integer", {
  expect_equal(toUnit("Time", as.integer(c(60, 120, 180)), "h"), c(1, 2, 3))
})

test_that("It can convert NULL in base unit to NULL", {
  expect_null(toUnit(par, NULL, "ml"))
  expect_identical(toUnit(par, c(NULL, NULL), "ml"), c(NULL, NULL))
})

test_that("It can convert NA in base unit to NA", {
  expect_equal(toUnit(par, NA, "ml"), NA)
  expect_identical(toUnit(par, c(NA, NA), "ml"), c(NA, NA))
})


test_that("It can convert from one given value in base unit to a target unit when the molweight is defined as NA but not required", {
  expect_equal(toUnit(par, 1, "ml", molWeight = NULL), 1000)
  expect_equal(toUnit(par, 1, "l", molWeight = NA), 1)
})

test_that("It can convert from a value in base unit to a target unit using the dimension name", {
  expect_equal(toUnit(par$dimension, 1, "ml"), 1000)
})

test_that("It can convert from a value in mass to a value in mol using a molweight parameter", {
  molWeight <- 50 # 50kg/umol
  expect_equal(toUnit("Amount", 10, "kg", molWeight = molWeight), 500)
})

test_that("It can convert from an array of values in base unit to a target unit", {
  expect_equal(toUnit(par, c(1, 2, 3), "ml"), c(1000, 2000, 3000))
})

test_that("It throws an exception when converting to a unit that is not suppored", {
  expect_error(toUnit(par, 1000, "kg"))
})

test_that("It does not change the value of the quantity when converting to another unit", {
  oldVal <- par$value
  toUnit(par, 2, "ml")
  expect_equal(par$value, oldVal)
})

test_that("It can convert from a value in a non-base unit to another unit", {
  expect_equal(
    toUnit(
      quantityOrDimension = ospDimensions$Amount,
      values = 1,
      targetUnit = "mol",
      sourceUnit = "pmol"
    ),
    1e-12
  )
})

test_that("It can convert from Concentration (molar) to Concentration (mass)", {
  expect_equal(
    toUnit(
      quantityOrDimension = ospDimensions$`Concentration (molar)`,
      values = 1,
      targetUnit = "mg/dl",
      sourceUnit = "pmol/l",
      molWeight = 180,
      molWeightUnit = "g/mol"
    ),
    1.8e-8
  )
})

# toBaseUnit
test_that("It can convert from one given value in a unit to a base unit", {
  expect_equal(toBaseUnit(par, 1000, "ml"), 1)
  expect_equal(toBaseUnit(par, 100, "l"), 100)
})

test_that("It can convert from one given value in a unit to a base unit when the molweight is defined as NA but not required", {
  expect_equal(toBaseUnit(par, 1000, "ml", molWeight = NULL), 1)
  expect_equal(toBaseUnit(par, 100, "l", molWeight = NA), 100)
})

test_that("It can convert from a value in mass to a value in mol using a molweight parameter", {
  molWeight <- 50 # 50kg/umol
  expect_equal(toBaseUnit("Amount", 500, "kg", molWeight), 10)
})

test_that("it can convert values given as integer", {
  expect_equal(toBaseUnit("Time", as.integer(c(1, 2, 3)), "h"), c(60, 120, 180))
})

test_that("It can convert from an array of values in a unit to base unit", {
  expect_equal(toBaseUnit(par, c(1000, 2000, 3000), "ml"), c(1, 2, 3))
})

test_that("It throws an exception when converting to a unit that is not suppored", {
  expect_error(toBaseUnit(par, 1000, "kg"))
})

test_that("It can convert NULL in unit to NULL", {
  expect_null(toBaseUnit(par, NULL, "ml"))
  expect_identical(toBaseUnit(par, c(NULL, NULL), "ml"), c(NULL, NULL))
})

test_that("It can convert NA in unit to NA", {
  expect_equal(toBaseUnit(par, NA, "ml"), NA)
  expect_identical(toBaseUnit(par, c(NA, NA), "ml"), c(NA, NA))
})

test_that("It can convert from an array of values with NULL entrues in a unit to base unit", {
  expect_equal(
    toBaseUnit(par, c(1000, 2000, 3000, NULL), "ml"),
    c(1, 2, 3, NULL)
  )
})

test_that("It does not change the value of the quantity when converting to another unit", {
  oldValue <- par$value
  toBaseUnit(par, 2000, "ml")
  expect_equal(par$value, oldValue)
})

test_that("µtants are converted to the right unicode", {
  mu1 <- rawToChar(as.raw(c(0xce, 0xbc)))
  mu2 <- rawToChar(as.raw(c(0xc2, 0xb5)))
  mu3 <- rawToChar(as.raw(0xb5))
  unit1 <- paste0(mu1, "g/", mu1, "L")
  unit2 <- paste0(mu2, "g/", mu1, "L")
  unit3 <- paste0(mu3, "g/", mu1, "L")

  expected <- paste0(ospsuiteEnv$muSymbol, "g/", ospsuiteEnv$muSymbol, "L")

  expect_identical(object = .encodeUnit(unit1), expected)
  expect_identical(object = .encodeUnit(unit2), expected)
  expect_identical(object = .encodeUnit(unit3), expected)
})

# toDisplayUnit

test_that("It can convert from a value in base unit to display unit", {
  expect_equal(toDisplayUnit(par, 1), 1)
})

test_that("It can convert from a value in a non-base unit to display unit", {
  expect_equal(toDisplayUnit(par, 1000, "ml"), 1)
})

test_that("It can convert from an array of values in a non-base unit to display unit", {
  expect_equal(toDisplayUnit(par, c(1000, 2000, 3000), "ml"), c(1, 2, 3))
})

# allAvailableDimensions
test_that("It should be able to return the name of all dimensions defined in the system", {
  expect_gt(length(allAvailableDimensions()), 0)
})

# getDimensionForUnit

test_that("It can return the expected dimension for a given unit", {
  expect_equal(getDimensionForUnit("mg"), "Mass")
})

test_that("It returns null if the dimension is not found for the unit", {
  expect_null(getDimensionForUnit("toto"))
})

# getUnitsForDimension

test_that("It can return the expected dimension for a given unit", {
  expect_equal(
    getUnitsForDimension("Mass"),
    c("kg", "g", "mg", .encodeUnit("µg"), "ng", "pg")
  )
})


test_that("It can return an enum of dimensions.", {
  expect_true(.getDimensionsEnum()[["Mass"]] == "Mass")
})

test_that("It can return the expected set of units for a given dimension", {
  expect_true("kg" %in% .getUnitsEnum()[["Mass"]])
})

test_that("It throws an error if the dimension is not found", {
  expect_error(getUnitsForDimension("toto"))
})

# hasDimension
test_that("It returns true for an existing dimension, false otherwise", {
  expect_true(hasDimension("Amount"))
  expect_false(hasDimension("NotADimension"))
})

# validateDimension
test_that("It returns NULL when the dimension exists, or throws an error otherwise", {
  expect_null(validateDimension("Amount"))
  expect_error(
    validateDimension("NotADimension"),
    regexp = "NotADimension"
  )
})

# hasUnit
test_that("It returns true for an existing unit in the dimension, false otherwise", {
  expect_true(hasUnit(unit = .encodeUnit("µmol"), dimension = "Amount"))
  expect_false(hasUnit(unit = "g", "Amount"))
})

# validateUnit
test_that("It returns NULL when the unit exists in the dimension, or throws an error otherwise", {
  expect_null(validateUnit(unit = .encodeUnit("µmol"), dimension = "Amount"))
  expect_error(
    validateUnit(unit = "g", dimension = "Amount"),
    regexp = messages$errorUnitNotSupported("g", "Amount")
  )
})

# getBaseUnit
test_that("It returns the correct base unit when supplied with dimension", {
  expect_equal(getBaseUnit(quantityOrDimension = "Amount"), .encodeUnit("µmol"))
})
test_that("It returns the correct base unit when supplied with quantity", {
  expect_equal(
    getBaseUnit(getQuantity(
      "Organism|Liver|A",
      sim
    )),
    .encodeUnit("µmol")
  )
})


# .unitConverter -------------------------------------------

# .unitConverter

# small data frame to illustrate the conversion
df <- dplyr::tibble(
  xValues = c(15, 30, 60),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(0.25, 45, 78),
  yUnit = c("", "%", "%"),
  yDimension = "Fraction",
  molWeight = 10
)

# also contains error columns
dfError <- dplyr::tibble(
  xValues = c(15, 30, 60),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(0.25, 45, 78),
  yUnit = c("", "%", "%"),
  yDimension = "Fraction",
  yErrorValues = c(0.01, 5, 8),
  yErrorUnit = c("", "%", "%"),
  molWeight = 10
)

# early return  -------------------

dfEarly <- dplyr::tibble(
  xValues = c(15, 30, 60),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(25, 45, 78),
  yUnit = "%",
  yDimension = "Fraction",
  molWeight = 10
)

test_that("returns early if there are only unique units and arguments are `NULL`", {
  expect_equal(dfEarly, .unitConverter(dfEarly))
})

# default conversion -------------------

dfConvert <- .unitConverter(df)

test_that("defaults for .unitConverter update xValues column as expected", {
  expect_equal(dfConvert$xValues, df$xValues)
})

test_that("defaults for .unitConverter update yValues column as expected", {
  expect_equal(dfConvert$yValues[1] / 100, df$yValues[1])
  expect_equal(dfConvert$yValues[2:3], df$yValues[2:3])
})

test_that("defaults for .unitConverter update xUnit and yUnit column as expected", {
  expect_equal(unique(dfConvert$xUnit), "min")
  expect_equal(unique(dfConvert$yUnit), "%")
})

test_that("defaults for .unitConverter leaves dimension columns untouched", {
  expect_equal(unique(dfConvert$xDimension), "Time")
  expect_equal(unique(dfConvert$yDimension), "Fraction")
})

test_that("defaults for .unitConverter leaves molWeight columns untouched", {
  expect_equal(dfConvert$molWeight, df$molWeight)
})

test_that("defaults for .unitConverter don't introduce yUnitError column if not present", {
  expect_false("yErrorUnit" %in% names(dfConvert))
})

# only `xUnit` -------------------

dfXConvert <- .unitConverter(df, xUnit = ospUnits$Time$h)

test_that(".unitConverter converts xValues column as expected", {
  expect_equal(dfXConvert$xValues, df$xValues / 60) # 1 hour = 60 minutes
})

test_that(".unitConverter updates xUnit column as expected", {
  expect_equal(unique(dfXConvert$xUnit), ospUnits$Time$h)
})

# only `yUnit` -------------------

dfYConvert <- .unitConverter(df, yUnit = ospUnits$Fraction$`%`)

test_that(".unitConverter converts yValues as expected", {
  expect_equal(dfYConvert$yValues[1], df$yValues[1] * 100)
  expect_equal(dfYConvert$yValues[2:3], df$yValues[2:3])
})

test_that(".unitConverter updates yUnit column as expected", {
  expect_equal(unique(dfYConvert$yUnit), ospUnits$Fraction$`%`)
})

# both `xUnit` and `yUnit` -------------------

dfXYConvert <- .unitConverter(
  df,
  xUnit = ospUnits$Time$h,
  yUnit = ospUnits$Fraction$`%`
)

test_that(".unitConverter converts both xValues and yValues columns as expected", {
  expect_equal(dfXYConvert$xValues, df$xValues / 60)
  expect_equal(dfXYConvert$yValues[1], df$yValues[1] * 100)
  expect_equal(dfXYConvert$yValues[2:3], df$yValues[2:3])
})

test_that(".unitConverter updates xUnit and yUnit columns as expected", {
  expect_equal(unique(dfXYConvert$xUnit), ospUnits$Time$h)
  expect_equal(unique(dfXYConvert$yUnit), ospUnits$Fraction$`%`)
})

# molecular weight is used properly -------------------

dfMW <- dplyr::tibble(
  xValues = c(15, 30, 60),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(1, 2, 3),
  yUnit = "mol",
  yErrorUnit = "mol",
  yDimension = ospDimensions$Amount,
  molWeight = 10,
  random = "bla" # only for testing that the function doesn't remove other columns
)

dfMWConvert <- .unitConverter(dfMW, yUnit = ospUnits$Mass$g)

test_that(".unitConverter updates yValues with molecular weight when dimension is amount", {
  expect_equal(
    unique(dfMWConvert$yValues),
    toUnit(
      ospDimensions$Amount,
      values = dfMW$yValues,
      targetUnit = "g",
      sourceUnit = "mol",
      molWeight = dfMW$molWeight[[1]],
      molWeightUnit = ospUnits$`Molecular weight`$`g/mol`
    )
  )
})

test_that(".unitConverter updates yUnit correctly when dimension is amount", {
  expect_equal(unique(dfMWConvert$yUnit), ospUnits$Mass$g)
})

# dimensions don't change -------------------

test_that(".unitConverter doesn't change dimensions under any circumstances", {
  expect_equal(dim(dfConvert), dim(df))
  expect_equal(dim(dfXConvert), dim(df))
  expect_equal(dim(dfYConvert), dim(df))
  expect_equal(dim(dfXYConvert), dim(df))

  expect_equal(dim(dfMWConvert), dim(dfMW))
})

# error units -------------------

dfErrorConvert <- .unitConverter(dfError)
dfYErrorConvert <- .unitConverter(dfError, yUnit = ospUnits$Fraction$`%`)

test_that(".unitConverter changes error units as well - defaults", {
  expect_equal(unique(dfErrorConvert$yErrorUnit), "%")
  expect_equal(dfErrorConvert$yErrorValues[1] / 100, dfError$yErrorValues[1])
  expect_equal(dfErrorConvert$yErrorValues[2:3], dfError$yErrorValues[2:3])
})

# different molecular weights handled properly -------------------

test_that("Correct conversion for yValues having the same unit but different MW", {
  df <- dplyr::tibble(
    xValues = c(15, 30, 60),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 1, 1),
    yUnit = c("mol", "mol", "mol"),
    yDimension = c(
      ospDimensions$Amount,
      ospDimensions$Amount,
      ospDimensions$Amount
    ),
    molWeight = c(10, 10, 20)
  )
  dfConvert <- .unitConverter(df, yUnit = "g")

  expect_equal(dfConvert$yValues, c(10, 10, 20))
})

# missing values handled properly -------------------

dfNA <- dplyr::tibble(
  dataType = c(rep("simulated", 3), rep("observed", 3)),
  xValues = c(0, 14.482, 28.965, 0, 1, 2),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(25.579, 32.446, 32.103, 0, 0.995, 0.991),
  yUnit = c("%", "%", "%", "", "", ""),
  yDimension = "Fraction",
  yErrorValues = c(2.747, 2.918, 2.746, NA, NA, NA),
  yErrorUnit = c("%", "%", "%", NA, NA, NA),
  molWeight = c(NA, NA, NA, 129.1636, 129.1636, 129.1636)
)

dfNAConvert <- .unitConverter(dfNA)
dfNAXYConvert <- .unitConverter(dfNA, xUnit = "h", yUnit = "")

test_that("the order of rows is not changed", {
  expect_equal(dfNA$dataType, dfNAConvert$dataType)
  expect_equal(dfNA$dataType, dfNAXYConvert$dataType)
})

test_that("the order of columns is not changed", {
  expect_equal(names(dfNA), names(dfNAConvert))
  expect_equal(names(dfNA), names(dfNAXYConvert))
})

test_that("simulated data is as expected in presence of missing values - default units", {
  # because of the missing values, no conversion should have taken place and so these two
  # data frames should be identical
  expect_equal(
    dplyr::filter(dfNAConvert, dataType == "simulated")$yValues * 100,
    dplyr::filter(dfNA, dataType == "simulated")$yValues
  )
})

test_that("observed data is as expected in presence of missing values - default units", {
  # only `yValues` and unit columns should change; everything else should remain the same
  expect_equal(
    dplyr::filter(dfNAConvert, dataType == "observed")$yValues,
    dplyr::filter(dfNA, dataType == "observed")$yValues
  )
})

test_that("data have expected units in presence of missing values - custom units", {
  expect_equal(unique(dfNAXYConvert$xUnit), "h")
  expect_equal(unique(dfNAXYConvert$yUnit), "")
})

test_that("data have expected dimensions in presence of missing values - custom units", {
  expect_equal(unique(dfNAXYConvert$xDimension), "Time")
  expect_equal(unique(dfNAXYConvert$yDimension), "Fraction")
})

test_that("simulated xValues are converted as expected in presence of missing values - custom units", {
  expect_equal(
    dfNAXYConvert[dfNAXYConvert$dataType == "simulated", ]$xValues,
    c(0.0000000, 0.2413667, 0.4827500),
    tolerance = 0.001
  )
})

test_that("observed xValues are converted as expected in presence of missing values - custom units", {
  expect_equal(
    dfNAXYConvert[dfNAXYConvert$dataType == "observed", ]$xValues,
    c(0, 0.0166667, 0.0333333),
    tolerance = 0.001
  )
})

test_that("simulated yValues are converted as expected in presence of missing values - custom units", {
  expect_equal(
    dfNAXYConvert[dfNAXYConvert$dataType == "simulated", ]$yValues,
    c(0.25579, 0.32446, 0.32103),
    tolerance = 0.001
  )
})

test_that("observed yValues are converted as expected in presence of missing values - custom units", {
  expect_equal(
    dfNAXYConvert[dfNAXYConvert$dataType == "observed", ]$yValues,
    c(0, 0.995, 0.991),
    tolerance = 0.001
  )
})

# missing molecular weight -------------------

dfMolWeightNA <- dplyr::tibble(
  dataType = "simulated",
  xValues = c(0, 14.482, 28.965),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(1, 1, 1),
  yUnit = "mol",
  yDimension = ospDimensions$Amount,
  molWeight = c(10, NA_real_, 10)
)

test_that("if molWeight is missing, an error is signaled if dimensions require them", {
  # `g` belongs to the Mass dimension, which is not part of the data: it is
  # applied to the Amount dimension, and the conversion requires the molecular
  # weight
  expect_error(
    .unitConverter(dfMolWeightNA, yUnit = "g"),
    "Molecular Weight not available."
  )
})

# missing error unit column --------------------------------

dfErrorUnitMissing <- dplyr::tibble(
  dataType = "simulated",
  xValues = c(0, 14.482, 28.965),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(25.579, 32.446, 32.103),
  yUnit = "%",
  yDimension = "Fraction",
  yErrorValues = c(2.747, 2.918, 2.746),
  molWeight = c(NA, NA, NA)
)

test_that("if yErrorUnit is missing, error values are converted correctly", {
  expect_equal(
    .unitConverter(dfErrorUnitMissing)$yErrorValues,
    dfErrorUnitMissing$yErrorValues
  )

  expect_equal(
    .unitConverter(dfErrorUnitMissing, yUnit = "")$yErrorValues,
    dfErrorUnitMissing$yErrorValues / 100
  )
})

# LLOQ column --------------------------------

dfLloq <- dplyr::tibble(
  xValues = c(15, 30, 60),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(0.5, 2, 3),
  yUnit = "mol",
  yErrorUnit = "mol", # error unit present without error values
  yDimension = ospDimensions$Amount,
  molWeight = 10,
  lloq = 1,
  random = "bla" # test that function doesn't remove additional columns
)

dfMWConvert <- .unitConverter(dfLloq, yUnit = ospUnits$Mass$g)

test_that("it can convert lloq columns", {
  expect_equal(dfMWConvert$lloq, rep(10, 3))
  expect_equal(unique(dfMWConvert$yUnit), ospUnits$Mass$g)
  expect_equal(unique(dfMWConvert$yErrorUnit), ospUnits$Mass$g)
})

# conversion to weeks --------------------------------

dfWeek <- dplyr::tibble(
  xValues = c(15, 0.5, 60),
  xUnit = c("min", "h", "min"),
  xDimension = "Time",
  yValues = c(0.25, 45, 78),
  yUnit = c("", "%", "%"),
  yDimension = c("Fraction", "Fraction", "Fraction"),
  yErrorValues = c(0.01, 5, 8),
  yErrorUnit = c("", "%", "%"),
  molWeight = c(10, 10, 10)
)

dfWeekConvert <- .unitConverter(
  dfWeek,
  xUnit = ospUnits$Time$`week(s)`
)

test_that("it can convert time to weeks", {
  expect_equal(unique(dfWeekConvert$xUnit), ospUnits$Time$`week(s)`)
  expect_equal(unique(dfWeekConvert$xDimension), unique(dfWeek$xDimension))
  expect_equal(
    dfWeekConvert$xValues,
    c(0.001488, 0.002976, 0.005952),
    tolerance = 0.0001
  )
})

# geometric error --------------------------------

dfGeomError <- dplyr::tibble(
  xValues = c(
    0.1822785059611,
    0.425316492716471,
    0.698734219868978,
    1.0936710357666,
    1.18481000264486
  ),
  xDimension = "Time",
  xUnit = "h",
  yValues = c(
    8.91416220838437,
    13.7049000841216,
    13.5031395984697,
    12.7253497339552,
    10.3393404060625
  ),
  yErrorValues = c(
    3.8111879825592,
    2.42863011360168,
    4.66285991668701,
    4.65008020401001,
    3.5703399181366
  ),
  yDimension = "Concentration (mass)",
  yUnit = "mg/l",
  yErrorType = "GeometricStdDev",
  yErrorUnit = "",
  molWeight = 225.21
)

dfGeomErrorConvert <- .unitConverter(dfGeomError, yUnit = "µmol/l")

test_that("It shouldn't convert geometric error values or units, only `yValues`", {
  expect_equal(
    unique(dfGeomError$yErrorValues),
    unique(dfGeomErrorConvert$yErrorValues)
  )
  expect_equal(
    unique(dfGeomError$yErrorUnit),
    unique(dfGeomErrorConvert$yErrorUnit)
  )
  expect_equal(
    unique(dfGeomError$yErrorType),
    unique(dfGeomErrorConvert$yErrorType)
  )

  expect_equal(unique(dfGeomErrorConvert$yUnit), "µmol/l")
  expect_equal(
    dfGeomErrorConvert$yValues,
    c(
      39.5815559184067,
      60.8538700951183,
      59.9579929775307,
      56.5043725143431,
      45.909774903701
    ),
    tolerance = 0.001
  )
})

dfMixedError <- dplyr::tibble(
  xValues = c(1, 2, 3, 4),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(0.1, 0.2, 0.3, 0.4),
  yUnit = "",
  yDimension = "Fraction",
  yErrorValues = c(0.01, 0.02, 1.5, 2.0),
  yErrorUnit = "",
  yErrorType = c(
    DataErrorType$ArithmeticStdDev,
    DataErrorType$ArithmeticStdDev,
    DataErrorType$GeometricStdDev,
    DataErrorType$GeometricStdDev
  ),
  molWeight = NA_real_
)

dfMixedErrorConvert <- .unitConverter(
  dfMixedError,
  yUnit = ospUnits$Fraction$`%`
)

test_that(".unitConverter converts ArithmeticStdDev error rows but leaves GeometricStdDev rows unchanged when both share the same group", {
  expect_equal(
    dfMixedErrorConvert$yErrorValues[1:2],
    dfMixedError$yErrorValues[1:2] * 100
  )
  expect_equal(
    dfMixedErrorConvert$yErrorValues[3:4],
    dfMixedError$yErrorValues[3:4]
  )
})

# multiple concentration dims present --------------------------------

concDims <- c(
  ospDimensions$`Concentration (mass)`,
  ospDimensions$`Concentration (molar)`
)

dfConc <- dplyr::tibble(
  xValues = c(15, 0.5),
  xUnit = c("min", "h"),
  xDimension = "Time",
  yValues = c(0.25, 45),
  yUnit = c("mg/l", "mol/l"),
  yDimension = concDims,
  yErrorValues = NA_real_,
  yErrorUnit = NA_character_,
  molWeight = 10
)

dfConcConvert <- .unitConverter(dfConc)

test_that("it merges the concentration dimensions into the dimension of the target unit", {
  # the concentration dimensions are merged and converted to a single target
  # unit; `yDimension` follows the target unit
  expect_equal(unique(dfConcConvert$yDimension), concDims[[1]])
  expect_equal(unique(dfConcConvert$yUnit), "mg/l")
  # 45 mol/l with a molecular weight of 10 g/mol are 450000 mg/l
  expect_equal(dfConcConvert$yValues, c(0.25, 450000))
})

# user unit is mapped to the dimension it belongs to -------------------

dfTwoDims <- dplyr::tibble(
  dataType = c(rep("simulated", 3), rep("observed", 3)),
  xValues = c(0, 14.482, 28.965, 0, 1, 2),
  xUnit = "min",
  xDimension = "Time",
  yValues = c(1, 1, 1, 1, 1, 1),
  yUnit = c("mol", "mol", "mol", "g", "g", "g"),
  yDimension = c(
    ospDimensions$Amount,
    ospDimensions$Amount,
    ospDimensions$Amount,
    ospDimensions$Mass,
    ospDimensions$Mass,
    ospDimensions$Mass
  ),
  molWeight = c(10, 10, 20, 20, 20, 10)
)

test_that("a user unit is applied to the dimension it belongs to", {
  dfTwoDimsConvert <- .unitConverter(dfTwoDims, yUnit = ospUnits$Mass$kg)

  # `kg` belongs to the Mass dimension: only the Mass rows are converted to
  # it, the Amount rows keep their own unit
  expect_equal(
    dfTwoDimsConvert$yUnit,
    c("mol", "mol", "mol", "kg", "kg", "kg")
  )
  expect_equal(dfTwoDimsConvert$yDimension, dfTwoDims$yDimension)
  expect_equal(dfTwoDimsConvert$yValues, c(1, 1, 1, 0.001, 0.001, 0.001))
})

test_that("a user unit of a foreign dimension is applied positionally", {
  # `g` belongs to Mass, which is not part of the data: it is applied to the
  # first dimension and converts the amounts via the molecular weight
  dfAmountConvert <- .unitConverter(dfTwoDims[1:3, ], yUnit = "g")

  expect_equal(unique(dfAmountConvert$yUnit), "g")
  expect_equal(unique(dfAmountConvert$yDimension), ospDimensions$Mass)
  expect_equal(dfAmountConvert$yValues, c(10, 10, 20))
})

# dimensions that support the target unit are kept -------------------

test_that("Dimensionless data keeps its dimension", {
  dfDimless <- dplyr::tibble(
    xValues = c(1, 2),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(0.1, 0.2),
    yUnit = "",
    yDimension = "Dimensionless"
  )

  # `""` belongs to several dimensions (e.g. Fraction); the source dimension
  # is kept
  dfDimlessConvert <- .unitConverter(dfDimless, yUnit = "")

  expect_equal(unique(dfDimlessConvert$yDimension), "Dimensionless")
  expect_equal(dfDimlessConvert$yUnit, c("", ""))
})

test_that("a dimension supporting the target unit keeps its name", {
  dfAge <- dplyr::tibble(
    xValues = c(1, 2),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 2),
    yUnit = "week(s)",
    yDimension = "Age in weeks"
  )

  # `day(s)` belongs to both age dimensions; the source dimension is kept
  dfAgeConvert <- .unitConverter(dfAge, yUnit = "day(s)")

  expect_equal(unique(dfAgeConvert$yDimension), "Age in weeks")
  expect_equal(unique(dfAgeConvert$yUnit), "day(s)")
  expect_equal(dfAgeConvert$yValues, c(7, 14))
})

# missing molWeight column -------------------

test_that("data without a molWeight column is converted", {
  dfNoMolWeight <- dplyr::tibble(
    xValues = c(15, 30),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 2),
    yUnit = "mol",
    yDimension = ospDimensions$Amount
  )

  # no molWeight column is introduced
  dfNoMolWeightConvert <- .unitConverter(dfNoMolWeight, yUnit = "mmol")
  expect_equal(dfNoMolWeightConvert$yValues, c(1000, 2000))
  expect_false("molWeight" %in% names(dfNoMolWeightConvert))
  expect_equal(names(dfNoMolWeightConvert), names(dfNoMolWeight))

  # a conversion that requires the molecular weight still fails
  expect_error(
    .unitConverter(dfNoMolWeight, yUnit = "g"),
    "Molecular Weight not available."
  )
})

# row order is preserved -------------------

test_that("the original row order is preserved", {
  dfOrder <- dplyr::tibble(
    dataType = c("simulated", "observed", "simulated", "observed"),
    xValues = c(1, 2, 3, 4),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 1, 1, 1),
    yUnit = c("µmol/l", "mg/l", "µmol/l", "mg/l"),
    yDimension = c(
      "Concentration (molar)",
      "Concentration (mass)",
      "Concentration (molar)",
      "Concentration (mass)"
    ),
    molWeight = 10
  )

  dfOrderConvert <- .unitConverter(dfOrder, yUnit = "mg/l")

  expect_equal(dfOrderConvert$dataType, dfOrder$dataType)
  # 1 µmol/l with 10 g/mol = 0.01 mg/l
  expect_equal(dfOrderConvert$yValues, c(0.01, 1, 0.01, 1))
  expect_equal(unique(dfOrderConvert$yUnit), "mg/l")
})

test_that("the original row order is preserved with alternating error types", {
  dfErrorOrder <- dplyr::tibble(
    xValues = c(1, 2, 3, 4),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(0.1, 0.2, 0.3, 0.4),
    yUnit = "",
    yDimension = "Fraction",
    yErrorValues = c(0.01, 1.5, 0.02, 2.0),
    yErrorUnit = "",
    yErrorType = c(
      DataErrorType$ArithmeticStdDev,
      DataErrorType$GeometricStdDev,
      DataErrorType$ArithmeticStdDev,
      DataErrorType$GeometricStdDev
    ),
    molWeight = NA_real_
  )

  dfErrorOrderConvert <- .unitConverter(dfErrorOrder, yUnit = "%")

  expect_equal(dfErrorOrderConvert$xValues, dfErrorOrder$xValues)
  expect_equal(dfErrorOrderConvert$yValues, dfErrorOrder$yValues * 100)
  # arithmetic errors are converted, geometric ones are not
  expect_equal(dfErrorOrderConvert$yErrorValues, c(1, 1.5, 2, 2.0))
  expect_equal(dfErrorOrderConvert$yErrorUnit, c("%", "", "%", ""))
})

test_that("a `.rowId` column of the data is kept and does not define the row order", {
  dfRowId <- dplyr::tibble(
    dataType = c("simulated", "observed", "simulated", "observed"),
    xValues = 1:4,
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 1, 1, 1),
    yUnit = c("µmol/l", "mg/l", "µmol/l", "mg/l"),
    yDimension = c(
      "Concentration (molar)",
      "Concentration (mass)",
      "Concentration (molar)",
      "Concentration (mass)"
    ),
    molWeight = 10,
    # columns of the caller with the name of the internal row order column and
    # with the first alternative name
    .rowId = c(4, 3, 2, 1),
    .rowId1 = c("d", "c", "b", "a")
  )

  dfRowIdConvert <- .unitConverter(dfRowId, yUnit = "mg/l")

  expect_equal(dfRowIdConvert$dataType, dfRowId$dataType)
  # 1 µmol/l with 10 g/mol = 0.01 mg/l
  expect_equal(dfRowIdConvert$yValues, c(0.01, 1, 0.01, 1))
  expect_equal(names(dfRowIdConvert), names(dfRowId))
  expect_equal(dfRowIdConvert$.rowId, dfRowId$.rowId)
  expect_equal(dfRowIdConvert$.rowId1, dfRowId$.rowId1)
})

test_that("a `.rowId` column of the data is kept when no conversion is needed", {
  dfRowIdFast <- dplyr::tibble(
    dataType = c("simulated", "observed", "simulated"),
    xValues = 1:3,
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 2, 3),
    yUnit = "mg/l",
    yDimension = "Concentration (mass)",
    molWeight = 10,
    .rowId = c(3, 1, 2)
  )

  dfRowIdFastConvert <- .unitConverter(dfRowIdFast, yUnit = "mg/l")

  expect_equal(dfRowIdFastConvert$dataType, dfRowIdFast$dataType)
  expect_equal(dfRowIdFastConvert$yValues, dfRowIdFast$yValues)
  expect_equal(names(dfRowIdFastConvert), names(dfRowIdFast))
  expect_equal(dfRowIdFastConvert$.rowId, dfRowIdFast$.rowId)
})

# .convertPairableDataToUnits -------------------

test_that("only the pairable datasets are converted", {
  dfPairable <- dplyr::tibble(
    dataType = c("observed", "simulated", "observed"),
    xValues = c(1, 2, 3),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 1, 1),
    yUnit = c("mg/l", "µmol/l", ""),
    yDimension = c(
      "Concentration (mass)",
      "Concentration (molar)",
      "Fraction"
    ),
    group = c("A", "A", "B"),
    name = c("Obs1", "Sim1", "Obs2"),
    molWeight = 10
  )

  # The Fraction dataset (group B) is unpairable: it must not fail the
  # conversion or the single-dimension check
  dfPairableConvert <- suppressMessages(
    .convertPairableDataToUnits(dfPairable)
  )

  expect_equal(dfPairableConvert$name, c("Obs1", "Sim1"))
  expect_equal(unique(dfPairableConvert$yDimension), "Concentration (mass)")
  expect_equal(dfPairableConvert$yUnit, c("mg/l", "mg/l"))
  # 1 µmol/l with 10 g/mol = 0.01 mg/l
  expect_equal(dfPairableConvert$yValues, c(1, 0.01))
})

test_that("a subset with one concentration dimension is converted with the selected unit", {
  dfConcPairable <- dplyr::tibble(
    dataType = c("observed", "simulated", "simulated"),
    xValues = c(1, 2, 3),
    xUnit = "min",
    xDimension = "Time",
    yValues = c(1, 1, 1),
    yUnit = c("µmol/l", "µmol/l", "mg/l"),
    yDimension = c(
      "Concentration (molar)",
      "Concentration (molar)",
      "Concentration (mass)"
    ),
    group = c("A", "A", "B"),
    name = c("Obs1", "Sim1", "Sim2"),
    molWeight = 10
  )

  # The unpairable mass dataset (group B) participates in the unit selection
  # but is dropped before the conversion; the pairable molar rows are converted
  # in the merged group
  dfConcPairableConvert <- suppressMessages(
    .convertPairableDataToUnits(dfConcPairable)
  )

  expect_equal(dfConcPairableConvert$name, c("Obs1", "Sim1"))
  expect_equal(unique(dfConcPairableConvert$yUnit), "µmol/l")
  expect_equal(dfConcPairableConvert$yValues, c(1, 1))
})

test_that("raw data without a molWeight column is converted", {
  dfNoMolWeight <- dplyr::tibble(
    dataType = c("observed", "simulated"),
    xValues = c(1, 2),
    xUnit = "h",
    xDimension = "Time",
    yValues = c(1, 2),
    yUnit = "mg/l",
    yDimension = "Concentration (mass)",
    group = "A",
    name = c("Obs1", "Sim1")
  )

  dfNoMolWeightConvert <- .convertPairableDataToUnits(
    dfNoMolWeight,
    xUnit = "min"
  )

  expect_equal(dfNoMolWeightConvert$xValues, c(60, 120))
  expect_equal(unique(dfNoMolWeightConvert$xUnit), "min")
  expect_false("molWeight" %in% names(dfNoMolWeightConvert))
})

# Unitless unit tests -------------------

test_that("ospUnits$Dimensionless$Unitless returns empty string", {
  expect_equal(ospUnits$Dimensionless$Unitless, "")
})

test_that("ospUnits$Fraction$Unitless returns empty string", {
  expect_equal(ospUnits$Fraction$Unitless, "")
})

test_that("Unit conversion works with unitless as empty string", {
  expect_equal(
    toUnit(
      "Fraction",
      0.12,
      ospUnits$Fraction$`%`,
      sourceUnit = ospUnits$Fraction$Unitless
    ),
    12
  )
})

# .extractMostFrequentUnit ----

test_that(".extractMostFrequentUnit returns the most frequent observed unit", {
  d <- data.table::data.table(
    group = c("A", "B", "B"),
    name = c("Sample1", "Sample1", "Sample2"),
    yUnit = c("mg", "g", "g"),
    xUnit = c("h", "min", "min"),
    dataType = c("observed", "simulated", "simulated")
  )
  expect_equal(.extractMostFrequentUnit(d, "yUnit"), "mg")
})

test_that(".extractMostFrequentUnit falls back to simulated when no observed", {
  d <- data.table::data.table(
    group = c("A", "B"),
    name = c("Sample1", "Sample2"),
    yUnit = c("g", "g"),
    xUnit = c("min", "min"),
    dataType = c("simulated", "simulated")
  )
  expect_equal(.extractMostFrequentUnit(d, "xUnit"), "min")
})

test_that(".extractMostFrequentUnit handles all NA units", {
  d <- data.table::data.table(
    group = c("A", "B"),
    name = c("Sample1", "Sample2"),
    yUnit = c(NA_character_, NA_character_),
    xUnit = c("h", "h"),
    dataType = c("observed", "observed")
  )
  expect_no_error(result <- .extractMostFrequentUnit(d, "yUnit"))
  expect_true(is.na(result))
})

test_that(".extractMostFrequentUnit prioritizes observed when frequencies are tied", {
  d <- data.table::data.table(
    group = c("A", "B", "C", "D"),
    name = c("Obs1", "Obs2", "Sim1", "Sim2"),
    yUnit = c("mg", "mg", "g", "g"),
    xUnit = c("h", "h", "h", "h"),
    dataType = c("observed", "observed", "simulated", "simulated")
  )
  expect_equal(.extractMostFrequentUnit(d, "yUnit"), "mg")
})

test_that(".extractMostFrequentUnit counts per dataset, not per time point", {
  d <- data.table::data.table(
    group = rep(c("A", "A"), c(3, 100)),
    name = rep(c("obs1", "sim1"), c(3, 100)),
    dataType = rep(c("observed", "simulated"), c(3, 100)),
    yUnit = rep(c("mg/l", "µmol/l"), c(3, 100)),
    xUnit = "h"
  )
  expect_equal(.extractMostFrequentUnit(d, "yUnit"), "mg/l")
})

test_that(".extractMostFrequentUnit uses naive count without dataType column", {
  d <- data.frame(xUnit = c("min", "min", "h"), yUnit = c("mg", "g", "g"))
  expect_equal(.extractMostFrequentUnit(d, "yUnit"), "g")
})

# isSupportedUnit
test_that("isSupportedUnit returns true for supported unit", {
  expect_true(isSupportedUnit("mg"))
})

test_that("isSupportedUnit returns false for unsupported unit", {
  expect_false(isSupportedUnit("unsupportedUnit"))
})
