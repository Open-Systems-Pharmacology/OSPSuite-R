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
      importerConfiguration$addMetaDataColumn("N", "subject count")
    Condition
      Error:
      ! 'subject count' is not a meta data category of observed data. Accepted values are: Species, Organ, Compartment, Molecule, Molecular Weight, Study Id, Subject Id, Gender, Dose, Route, Subject count.

# it throws an error for an invalid column or meta data entry

    Code
      importerConfiguration$addMetaDataColumn("", "Organ")
    Condition
      Error:
      ! `column` must be one non-empty text value, not "".

---

    Code
      importerConfiguration$addMetaDataColumn("N", NA_character_)
    Condition
      Error:
      ! `metaDataName` must be one non-empty text value, not NA.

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
        * Grouping columns: Id, N, Tissue
        * Meta data columns: Subject count = N, Organ = Tissue
        * Sheets: <empty vector>
        * Naming pattern: {Source}.{Sheet}

