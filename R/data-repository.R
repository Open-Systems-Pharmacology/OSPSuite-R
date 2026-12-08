#' @title DataRepository
#' @docType class
#' @description  An object typically holding observed data
#' @format NULL
DataRepository <- R6::R6Class(
  "DataRepository",
  inherit = DotNetWrapper,
  cloneable = FALSE,
  active = list(
    #' @field name The name of the object.
    name = function(value) {
      private$.wrapProperty("Name", value)
    },
    #' @field baseGrid Returns the base column for the data repository (typically time column).
    baseGrid = function(value) {
      if (missing(value)) {
        if (is.null(private$.baseGrid)) {
          private$.baseGrid <- DataColumn$new(private$.wrapProperty(
            "BaseGrid",
            value
          ))
        }
        return(private$.baseGrid)
      }
    },
    #' @field columns Returns all columns (including baseGrid) defined in the data repository.
    columns = function(value) {
      if (missing(value)) {
        if (is.null(private$.columns)) {
          private$.columns <- c(self$baseGrid, self$allButBaseGrid)
        }
        return(private$.columns)
      }
      private$.throwPropertyIsReadonly("columns")
    },
    #' @field allButBaseGrid Returns all columns excluding baseGrid defined on the data repository.
    allButBaseGrid = function(value) {
      if (missing(value)) {
        if (is.null(private$.allButBaseGrid)) {
          private$.allButBaseGrid <- .toObjectType(
            private$.wrapReadOnlyProperty("AllButBaseGridAsArray", value),
            DataColumn
          )
        }
        return(private$.allButBaseGrid)
      }
      private$.throwPropertyIsReadonly("columns")
    },
    #' @field metaData Returns a named list of meta data defined for the data repository.
    #' where the name is the name of the metaData and the value is the meta data value.
    metaData = function(value) {
      if (missing(value)) {
        if (is.null(private$.metaData)) {
          netExtendedProperties <- private$.wrapReadOnlyProperty(
            "ExtendedProperties",
            value
          )
          netMetaData <- netExtendedProperties$get("All")
          names <- unlist(
            lapply(netMetaData, function(data) data$get("Name")),
            use.names = FALSE
          )
          metaData <- lapply(netMetaData, function(data) {
            data$get("ValueAsObject")
          })
          names(metaData) <- names
          private$.metaData <- metaData
        }
        return(private$.metaData)
      }
      private$.throwPropertyIsReadonly("metaData")
    }
  ),
  public = list(
    #' @description
    #' Adds a column to the data repository
    #' @param column Column to add
    addColumn = function(column) {
      validateIsOfType(column, "DataColumn")
      self$call("Add", column)
      # we need to reset the cache when adding a new column
      private$.columns <- NULL
      private$.baseGrid <- NULL
    },
    #' @description
    #' Initialize a new instance of the class
    #' @param netObj Optional `NetObject` to the pointer of the underlying `DataRepository`.
    #' If it is not provided, a new instance will be created
    #' @return A new `DataRepository` object.
    initialize = function(netObj = NULL) {
      super$initialize(
        netObj %||%
          rSharp::newObjectFromName("OSPSuite.Core.Domain.Data.DataRepository")
      )
    },
    #' @description
    #' Print the object to the console
    #' @param ... Rest arguments.
    print = function(...) {
      ospsuite.utils::ospPrintClass(self)
    },
    #' @description
    #' Adds a new entry to meta data list or changes its value if the name is already present.
    #'
    #' @param name Name of new meta data list entry
    #' @param value Value of new meta data list entry, one text value. For the
    #' entry `"Subject count"`, the text must be one positive whole number, for
    #' example `"24"`. A missing value does not remove the entry, use
    #' `removeMetaData()`.
    addMetaData = function(name, value) {
      if (length(name) != 1) {
        stop(messages$errorMultipleMetaDataEntries())
      }
      validateIsString(name)
      if (!is.character(value) || length(value) != 1 || is.na(value)) {
        stop(messages$errorInvalidMetaDataValue(name, value))
      }
      if (identical(name, ObservedDataMetaData$SubjectCount)) {
        count <- .parseSubjectCount(value)
        if (is.na(count)) {
          stop(messages$errorInvalidSubjectCount(value))
        }
        return(self$setSubjectCount(count))
      }
      dataRepositoryTask <- .getCoreTaskFromCache("DataRepositoryTask")
      dataRepositoryTask$call("AddMetaData", self, name, value)
      # we need to reset the cache when adding a new meta data
      private$.metaData <- NULL
      invisible(self)
    },
    #' @description
    #' Removes the meta data entry in the list if one is defined with this name
    #'
    #' @param name Name of meta data entry to delete
    removeMetaData = function(name) {
      if (length(name) != 1) {
        stop(messages$errorMultipleMetaDataEntries())
      }
      validateIsString(name)
      dataRepositoryTask <- .getCoreTaskFromCache("DataRepositoryTask")
      dataRepositoryTask$call("RemoveMetaData", self, name)
      # we need to reset the cache when adding a new meta data
      private$.metaData <- NULL
    },
    #' @description
    #' Sets the number of subjects from which the values are calculated. It is
    #' stored as the meta data entry "Subject count", which PK-Sim and MoBi
    #' show for observed data. Use `DataSet$subjectCount` to read it.
    #'
    #' @param subjectCount One positive whole number.
    setSubjectCount = function(subjectCount) {
      if (!.isValidSubjectCount(subjectCount)) {
        stop(messages$errorInvalidSubjectCount(subjectCount))
      }
      dataRepositoryTask <- .getCoreTaskFromCache("DataRepositoryTask")
      dataRepositoryTask$call(
        "SetSubjectCount",
        self,
        as.integer(subjectCount)
      )
      # .NET changed the meta data, so the copy in R is outdated
      private$.metaData <- NULL
      invisible(self)
    }
  ),
  private = list(
    .columns = NULL,
    .metaData = NULL,
    .allButBaseGrid = NULL,
    .baseGrid = NULL
  )
)
