#' @title Chromatograms Stash
#'
#' @name ChromatogramsStash
#'
#' @description
#'
#' `Chromatograms` objects can be stashed to (or read from) plain text
#' file-based or *alabaster*-based formats using the `saveMsObject()` or
#' `readMsObject()` functions configured with the [PlainTextParam] or
#' [AlabasterParam] parameter objects, respectively. In both cases, the data
#' from the `Chromatograms` object is stored into the *stash* directory defined
#' with the parameter object. Depending on the used Chromatograms backend (and parameters
#' used), the stash can also contain the MS data files.
#'
#' At present, `Chromatograms` objects using one of the following Chromatograms data
#' backends are supported:
#'
#' - `ChromBackendMzR`: see [ChromBackendMzRStash] for details and options.
#' - `ChromBackendMemory`: see [ChromBackendMemoryStash] for details and
#'   options.
#' - `ChromBackendSpectra`: see [ChromBackendSpectra] for details and options.
#'
#' The data backend of any `Chromatograms` backend can eventually be changed to
#' one of the above backends using the [Chromatograms::setBackend()] method to
#' support saving the object into a `Chromatograms` stash. Support for
#' additional backends respectively data representations might also be provided
#' by separate R packages.
#'
#' Details on the stash formats are provided in the respective sections below.
#'
#' @section *alabaster*-based format, `AlabasterParam`:
#'
#' With `AlabasterParam`, the `Chromatograms` object will be exported (or
#' imported) through the *alabaster* framework as a set of JSON and/or HDF5
#' files. The content of each slot is stored to a separate file with the name
#' matching the slot name (converted to *snake_case*). The object's
#' `ChromBackend` is stored into a sub-folder *backend* within the stash folder.
#'
#' For information on the Chrom backend's data stash see the respective
#' documentation.
#'
#' @section Text-file format, `PlainTextParam`:
#'
#' For this format, the data content of a `Chromatograms` object is stored into
#' the files:
#'
#' - *chromatograms_slots.txt*: plain text file containning the *processing
#'   queue* variables (separated by a `"|"`), the processing log messages
#'   (separated by a `"|"`), the processing chunk size and the
#'   `ChromBackend` class used.
#' - *chromatograms_processing_queue.json*: the object's processing queue
#'   serialized in JSON format. It can be unserialized using
#'   `jsonlite::unserializeJSON()`.
#'
#' For information on the Chrom backend's data see the respective documentation.
#'
#' @param object A `Chromatograms` object.
#'
#' @param param Either a `PlainTextParam` or `AlabasterParam`.
#'
#' @param path For `saveObject()`: `character(1)` with the path where the
#'     object should be stored in.
#'
#' @param x A `Chromatograms` object.
#'
#' @param ... additional arguments passed to the `saveMsObject` or
#'     `readMsObject` method of the `Chromatograms`'s `ChromBackend`, such as
#'     for example `consolidate` or `chromatogramsPath`. See the
#'     `saveMsObject()` and `readMsObject()` documentation of the used
#'     `ChromBackend` class for information on supported arguments.
#'
#' @return `readMsObject()` returns a [Chromatograms::Chromatograms] object.
#'
#' @author Gabriele Tomè, Johannes Rainer, Philippine Louail
#'
#' @examples
#'
#' ## Create a Chromatograms object from one example MS data file (from
#' ## MsDataHub)
#' library(Chromatograms)
#' library(MsDataHub)
#' MRM_file <- MRM.standmix.5.mzML()
#' be <- backendInitialize(ChromBackendMzR(), files = MRM_file,
#'                         BPPARAM = SerialParam())
#' be_mzr <- be
#' c <- Chromatograms(be)
#'
#' ## Define the format and location of the `Chromatograms` stash: use the
#' ## *alabaster*-based format and store the stash in a folder named
#' ## *chromatograms_stash* in a temporary directory
#' d <- file.path(tempdir(), "chromatograms_stash")
#' ap <- AlabasterParam(d)
#'
#' ## Stash the `Chromatograms` object copying in addition the MS data files
#' ## into the stash (`consolidate = TRUE`).
#' saveMsObject(c, ap, consolidate = TRUE)
#'
#' ## Show the content of the stash
#' dir(d)
#'
#' ## Read the `Chromatograms` object from the stash:
#' res <- readMsObject(Chromatograms(), ap)
#' res
#'
#' ## It is also possible to read individual contents from the stash. The
#' ## directory *backend* contains for example the stashed `ChromBackend` of the
#' ## `Chromatograms` object. To read only the `ChromBackend`:
#' ap2 <- AlabasterParam(file.path(d, "backend"))
#' b <- readMsObject(ChromBackendMzR(), ap2)
#' b
#'
#' ## Alternatively, that data can also be read directly with the `readObject()`
#' ## method from the *alabaster.base* package:
#' library(alabaster.base)
#' b <- readObject(file.path(d, "backend"))
#' b
NULL

################################################################################
##    PlainTextParam
################################################################################

#' @rdname ChromatogramsStash
#'
#' @importFrom methods hasMethod
#'
#' @exportMethod saveMsObject
setMethod("saveMsObject", signature(object = "Chromatograms",
                                    param = "PlainTextParam"),
          function(object, param, ...) {
              dir.create(path = param@path,
                         recursive = TRUE,
                         showWarnings = FALSE)
              if (!hasMethod("saveMsObject", c(class(object@backend)[1L],
                                               "PlainTextParam")))
                  stop("Can not store a 'Chromatograms' object with backend '",
                       class(object@backend)[1L], "'", call. = FALSE)
              saveMsObject(object@backend, param = param, ...)
              .export_chromatograms_processing_queue(object, path = param@path)
              .export_chromatograms_slots(object, path = param@path)
          })

#' @rdname ChromatogramsStash
#'
#' @importFrom stats setNames
setMethod("readMsObject", signature(object = "Chromatograms",
                                    param = "PlainTextParam"),
          function(object, param, ...) {
              fl  <- file.path(param@path, "chromatograms_slots.txt")
              if (!file.exists(fl))
                  stop("No 'chromatograms_slots.txt' file found in ",
                       param@path)
              fls  <- readLines(fl)
              var_names <- sub(" =.*", "", fls)
              var_values <- sub(".* = ", "", fls)
              variables <- setNames(var_values, var_names)
              if (!hasMethod("readMsObject", c(variables[["backend"]],
                                               "PlainTextParam")))
                  stop("Can not read a 'Chromatograms' object with backend '",
                       variables["backend"], "'", call. = FALSE)
              tryCatch({
                  object@backend <- readMsObject(
                      do.call(variables[["backend"]], list()), param, ...)
              }, error = function(e) {
                  stop("Failed to load a backend of type '",
                       variables[["backend"]],
                       "'. Please load the package defining this type",
                       " of class and try again.\n - ", e$message,
                       call. = FALSE)
              })
              object@processing <- unlist(
                  strsplit(variables[["processing"]], "|" , fixed = TRUE))
              object@processingChunkSize <- as.numeric(
                  variables[["processingChunkSize"]])
              fl <- file.path(param@path, "chromatograms_processing_queue.json")
              if (file.exists(fl))
                  object <- .import_chromatograms_processing_queue(object,
                                                                   file = fl)
              validObject(object)
              object
          })

################################################################################
##    AlabasterParam
################################################################################

#' @rdname ChromatogramsStash
#'
#' @exportMethod saveObject
setMethod("saveObject", "Chromatograms", function(x, path, ...) {
    if (!hasMethod("saveObject", class(x@backend)[1L]))
        stop("No method to save a backend of type \"", class(x@backend)[1L],
             "\" available yet. Consider changing to one of the supported ",
             "Chromatograms backends using the 'setBackend()' method.")
    dir.create(path = path, recursive = TRUE, showWarnings = FALSE)
    altSaveObject(x@backend, path = file.path(path, "backend"), ...)
    saveObjectFile(path, "chromatograms",
                   list(chromatograms = list(version = "1.0")))
    .export_chromatograms_processing_queue(x, path = path)
    altSaveObject(x@processing, path = file.path(path, "processing"))
    altSaveObject(x@processingChunkSize,
                  path = file.path(path, "processing_chunk_size"))
})

validateAlabasterChromatograms <- function(path = character(),
                                            metadata = list()) {
    .check_directory_content(path, c("OBJECT", "backend",
                                     "chromatograms_processing_queue.json",
                                     "processing", "processing_chunk_size"))
    ob <- readObjectFile(path)
    if (ob$type != "chromatograms")
        stop("Invalid OBJECT format. Expected \"chromatograms\"", call. = FALSE)
}

#' @importFrom Chromatograms Chromatograms
readAlabasterChromatograms <- function(path = character(), metadata = list(),
                                        ...) {
    validateAlabasterChromatograms(path, metadata)
    c <- Chromatograms()
    c@backend <- altReadObject(file.path(path, "backend"), ...)
    c <- .import_chromatograms_processing_queue(
                    c, file.path(path, "chromatograms_processing_queue.json"))
    c@processing <- altReadObject(file.path(path, "processing"))
    c@processingChunkSize <- altReadObject(
        file.path(path, "processing_chunk_size"))
    validObject(c)
    c
}

#' @rdname ChromatogramsStash
setMethod("saveMsObject", signature(object = "Chromatograms",
                                    param = "AlabasterParam"),
          function(object, param, ...) {
              saveObject(object, path = param@path, ...)
          })

#' @rdname ChromatogramsStash
setMethod("readMsObject", signature(object = "Chromatograms",
                                    param = "AlabasterParam"),
          function(object, param, ...) {
              readAlabasterChromatograms(path = param@path, ...)
          })

################################################################################
##    Internal functions
################################################################################

#' @description
#'
#' Export the `processingQueueVariables`, `processing` and
#' `processingChunkSize` slots of a `Chromatograms` object to a text file.
#' The class of the backend is also saved.
#'
#' @param x  `Chromatograms`
#'
#' @author Gabriele Tomè, Philippine Louail
#'
#' @noRd
.export_chromatograms_slots <-function(x, path = character()){
    con <- file(file.path(path, "chromatograms_slots.txt"), open = "wt")
    on.exit(close(con))
    p <- x@processing
    writeLines(paste0("processing = ", paste(p, collapse = "|")), con = con)
    writeLines(paste0("processingChunkSize = ",
                      Chromatograms::processingChunkSize(x)), con = con)
    writeLines(paste0("backend = ", class(x@backend)[1L]), con = con)
}

#' Processing queue
#' @param x  `Chromatograms`
#'
#' @importFrom jsonlite write_json
#'
#' @importFrom jsonlite serializeJSON
#'
#' @author Gabriele Tomè, Philippine Louail
#'
#' @noRd
.export_chromatograms_processing_queue <- function(x, path = character()) {
    write_json(serializeJSON(x@processingQueue),
               file.path(path, "chromatograms_processing_queue.json"))
}

#' @importFrom jsonlite unserializeJSON
#'
#' @importFrom jsonlite read_json
#'
#' @author Philippine Louail
.import_chromatograms_processing_queue <- function(x, file = character()) {
    x@processingQueue <- unserializeJSON(read_json(file)[[1L]])
    x
}
