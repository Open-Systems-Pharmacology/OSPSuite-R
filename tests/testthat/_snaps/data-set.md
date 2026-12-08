# it can add a new meta data

    Code
      print(dataSet)
    Output
      <DataSet>
        * Name: ObservedData
        * X dimension: Time
        * X unit: min
        * Y dimension: Concentration (mass)
        * Y unit: mg/l
        * Error type: ArithmeticStdDev
        * Error unit: mg/l
        * Molecular weight: NULL
        * LLOQ: NULL
        * Subject count: NULL
      Meta data:
        * Source: C:\temp\RanorexTestData\ObservedData.xlsx
        * Sheet: Tabelle1
        * DoubleValue: 5
        * StringValues: hello
        * IntegerValue: 4
        * Meta: Value

# it throws an error for a subjectCount that is not one positive whole number

    Code
      dataSet$subjectCount <- 0
    Condition
      Error in `private$.dataRepository$setSubjectCount()`:
      ! subjectCount must be one positive whole number, not 0.

---

    Code
      dataSet$subjectCount <- 2.5
    Condition
      Error in `validateIsInteger()`:
      ! argument "value" is of type <numeric>, but expected <integer>!

---

    Code
      dataSet$subjectCount <- c(12, 8)
    Condition
      Error in `private$.dataRepository$setSubjectCount()`:
      ! subjectCount must be one positive whole number, not 12 and 8.

---

    Code
      dataSet$subjectCount <- "twelve"
    Condition
      Error in `validateIsInteger()`:
      ! argument "value" is of type <character>, but expected <integer>!

---

    Code
      dataSet$subjectCount <- Inf
    Condition
      Error in `private$.dataRepository$setSubjectCount()`:
      ! subjectCount must be one positive whole number, not Inf.

---

    Code
      dataSet$subjectCount <- -1
    Condition
      Error in `private$.dataRepository$setSubjectCount()`:
      ! subjectCount must be one positive whole number, not -1.

---

    Code
      dataSet$subjectCount <- TRUE
    Condition
      Error in `validateIsInteger()`:
      ! argument "value" is of type <logical>, but expected <integer>!

# addMetaData with the name Subject count needs text, like all other entries

    Code
      dataSet$addMetaData("Subject count", NA_character_)
    Condition
      Error in `private$.dataRepository$addMetaData()`:
      ! The value of the meta data entry "Subject count" must be one text value, not NA.

# addMetaData with the name Subject count throws an error for an invalid value

    Code
      dataSet$addMetaData("Subject count", "n=24")
    Condition
      Error in `private$.dataRepository$addMetaData()`:
      ! subjectCount must be one positive whole number, not "n=24".

# print shows subjectCount once, not again as meta data

    Code
      print(dataSet)
    Output
      <DataSet>
        * Name: ObservedData
        * X dimension: Time
        * X unit: min
        * Y dimension: Concentration (mass)
        * Y unit: mg/l
        * Error type: ArithmeticStdDev
        * Error unit: mg/l
        * Molecular weight: NULL
        * LLOQ: NULL
        * Subject count: 15
      Meta data:
        * Source: C:\temp\RanorexTestData\ObservedData.xlsx
        * Sheet: Tabelle1
        * DoubleValue: 5
        * StringValues: hello
        * IntegerValue: 4

# addMetaData with the name OutputPath does not remove the entry for a missing value

    Code
      dataSet$addMetaData("OutputPath", NA)
    Condition
      Error in `private$.dataRepository$addMetaData()`:
      ! The value of the meta data entry "OutputPath" must be one text value, not NA.

---

    Code
      dataSet$addMetaData("OutputPath", NULL)
    Condition
      Error in `private$.dataRepository$addMetaData()`:
      ! The value of the meta data entry "OutputPath" must be one text value, not `NULL`.

# it throws an error for an outputPath that is not one string

    Code
      dataSet$outputPath <- 1
    Condition
      Error:
      ! outputPath must be one text value, not 1.

---

    Code
      dataSet$outputPath <- c("A|B", "C|D")
    Condition
      Error:
      ! outputPath must be one text value, not "A|B" and "C|D".

---

    Code
      dataSet$addMetaData("OutputPath", 1)
    Condition
      Error in `private$.dataRepository$addMetaData()`:
      ! The value of the meta data entry "OutputPath" must be one text value, not 1.

# print shows outputPath once if set, not again as meta data

    Code
      print(dataSet)
    Output
      <DataSet>
        * Name: ObservedData
        * X dimension: Time
        * X unit: min
        * Y dimension: Concentration (mass)
        * Y unit: mg/l
        * Error type: ArithmeticStdDev
        * Error unit: mg/l
        * Molecular weight: NULL
        * LLOQ: NULL
        * Subject count: NULL
        * Output path: Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral
        Venous Blood)
      Meta data:
        * Source: C:\temp\RanorexTestData\ObservedData.xlsx
        * Sheet: Tabelle1
        * DoubleValue: 5
        * StringValues: hello
        * IntegerValue: 4

# print shows an OutputPath entry that is not set as meta data

    Code
      print(dataSet)
    Output
      <DataSet>
        * Name: ObservedData
        * X dimension: Time
        * X unit: min
        * Y dimension: Concentration (mass)
        * Y unit: mg/l
        * Error type: ArithmeticStdDev
        * Error unit: mg/l
        * Molecular weight: NULL
        * LLOQ: NULL
        * Subject count: NULL
      Meta data:
        * Source: C:\temp\RanorexTestData\ObservedData.xlsx
        * Sheet: Tabelle1
        * DoubleValue: 5
        * StringValues: hello
        * IntegerValue: 4
        * OutputPath:

