# It can print the configuration

    Code
      print(importerConfiguration)
    Output
      <DataImporterConfiguration>
        * Time column: Time
        * Time unit: h
        * Time unit from column: FALSE
        * Measurement column: Measurement
        * Measurement unit: µmol/l
        * Measurement unit from column: FALSE
        * LLOQ column: NULL
        * Error column: NULL
        * Error type: NULL
        * Error type column: NULL
        * Error unit: NULL
        * Grouping columns: foo, tata
        * Meta data columns: <empty vector>
        * Sheets: <empty vector>
        * Naming pattern: {Source}.{Sheet}

# It can print the configuration with an error type column

    Code
      print(importerConfiguration)
    Output
      <DataImporterConfiguration>
        * Time column: Time
        * Time unit: h
        * Time unit from column: FALSE
        * Measurement column: Measurement
        * Measurement unit: µmol/l
        * Measurement unit from column: FALSE
        * LLOQ column: NULL
        * Error column: Error
        * Error type: ArithmeticStdDev
        * Error type column: Error type
        * Error unit: µmol/l
        * Grouping columns: <empty vector>
        * Meta data columns: <empty vector>
        * Sheets: <empty vector>
        * Naming pattern: {Source}.{Sheet}

# loadDataSetsFromExcel reads the error type of each data set from a column

    Code
      errorSummary(dataSets)
    Output
        name       yErrorType yErrorUnit yErrorValues
      1    A  GeometricStdDev                    2, 3
      2    B ArithmeticStdDev       mg/l         1, 2
      3    C ArithmeticStdDev       mg/l         1, 2

# loadDataSetsFromExcel applies errorType GeometricStdDev to data sets without a value in the error type column

    Code
      errorSummary(dataSets)
    Output
        name       yErrorType yErrorUnit yErrorValues
      1    A  GeometricStdDev                    2, 3
      2    B  GeometricStdDev                    1, 2
      3    C ArithmeticStdDev       mg/l         1, 2

# the error unit can be set in a configuration created for a file with a geometric error

    Code
      errorSummary(dataSets)
    Output
        name       yErrorType yErrorUnit yErrorValues
      1    A  GeometricStdDev                    2, 3
      2    B  GeometricStdDev                    1, 2
      3    C ArithmeticStdDev       mg/l         1, 2

# the error type column is kept when saving and loading a configuration

    Code
      errorSummary(dataSets)
    Output
        name       yErrorType yErrorUnit yErrorValues
      1    A  GeometricStdDev                    2, 3
      2    B  GeometricStdDev                    1, 2
      3    C ArithmeticStdDev       mg/l         1, 2

# it throws an error for an unknown meta data entry

    Code
      importerConfiguration$addMetaDataColumn("subject count", "N")
    Condition
      Error in `validateEnumValue()`:
      ! subject count is not a valid value in `ObservedDataMetaData`.
      All valid values can be found using `ObservedDataMetaData`
      Did you mean one of these: Subject count ?

---

    Code
      importerConfiguration$removeMetaDataColumn("subject count")
    Condition
      Error in `validateEnumValue()`:
      ! subject count is not a valid value in `ObservedDataMetaData`.
      All valid values can be found using `ObservedDataMetaData`
      Did you mean one of these: Subject count ?

# it throws an error for an invalid column or meta data entry

    Code
      importerConfiguration$addMetaDataColumn("Organ", NULL)
    Condition
      Error in `validateIsOfType()`:
      ! argument "column" is of type <NULL>, but expected <character>!

---

    Code
      importerConfiguration$addMetaDataColumn("Organ", "")
    Condition
      Error in `ospsuite.utils::validateHasOnlyNonEmptyStrings()`:
      ! argument "column" has empty strings!

---

    Code
      importerConfiguration$addMetaDataColumn(NA_character_, "N")
    Condition
      Error in `ospsuite.utils::validateHasOnlyNonEmptyStrings()`:
      ! argument "metaDataName" has empty strings!

---

    Code
      importerConfiguration$addMetaDataColumn(c("Organ", "Species"), "N")
    Condition
      Error in `validateIsOfLength()`:
      ! Object should be of length 1, but is of length 2 instead.

---

    Code
      importerConfiguration$removeMetaDataColumn("")
    Condition
      Error in `ospsuite.utils::validateHasOnlyNonEmptyStrings()`:
      ! argument "metaDataName" has empty strings!

# It can print the configuration with meta data columns

    Code
      print(importerConfiguration)
    Output
      <DataImporterConfiguration>
        * Time column: Time
        * Time unit: h
        * Time unit from column: FALSE
        * Measurement column: Measurement
        * Measurement unit: µmol/l
        * Measurement unit from column: FALSE
        * LLOQ column: NULL
        * Error column: NULL
        * Error type: NULL
        * Error type column: NULL
        * Error unit: NULL
        * Grouping columns: Id
        * Meta data columns: Subject count = N, Organ = Tissue
        * Sheets: <empty vector>
        * Naming pattern: {Source}.{Sheet}

