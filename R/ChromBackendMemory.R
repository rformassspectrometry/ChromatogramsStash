#' @title Stash for `ChromBackendMemory`
#'
#' @name ChromBackendMemoryStash
#'
#' @description
#'
#' The stash for the in-memory chromatograms backends
#' [Chromatograms::ChromBackendMemory] contains both the chromatograms variables
#' (chromatograms metadata) as well as the peaks data (*m/z* and intensity
#' values).
#' Backend objects can be stashed and restored with the `saveMsObject()` and
#' `readMsObject()`, respectively. In addition, the `saveObject()` and
#' `readObject()` functions from *alabaster.base* are supported.
#'
#' @section *alabaster*-based format, `AlabasterParam`:
#'
#' The full data is stored as an *alabaster*-format [ChromBackendMemoryStash]
#' in a directory *backend* within the stash folder.
#'
#' @param object An `ChromBackendMemory` object.
#'
#' @param param A `AlabasterParam`.
#'
#' @param path For `saveObject()`: `character(1)` with the path where the
#'     object should be stored into.
#'
#' @param x An `ChromBackendMemory` object.
#'
#' @param ... Currently ignored.
#'
#' @return `readMsObject()` returns an [Chromatograms::ChromBackendMemory]
#'     object.
#'
#' @author Gabriele Tomè, Johannes Rainer
#'
#' @examples
#'
#' library(Chromatograms)
#'
#' ## Create an example `ChromBackendMemory` object.
#' d <- data.frame(msLevel = c(1L, 2L, 1L, 1L),
#'     rtime = c(12.1, 12.2, 13.1, 13.4))
#' d$mz <- list(
#'     c(14.4, 155.2, 186.4),
#'     c(144.3, 231.3, 345.3, 453.1),
#'     c(111.2, 142.4, 143.1),
#'     c(143.3, 144.3, 153.3, 532.3, 641.5)
#' )
#' d$intensity <- list(
#'     c(323.2, 53.2, 35.5),
#'     c(43.3, 54.1, 33.1, 53.1),
#'     c(435.3, 35312.3, 5432.5),
#'     c(433.5, 55434.2, 43.4, 54362.1, 24435.3)
#' )
#' be <- backendInitialize(ChromBackendMemory(), data = d)
#' be
#'
#' ## Stash the object in alabaster-format to a temporary folder
#' p <- AlabasterParam(file.path(tempdir(), "mem_stash"))
#' saveMsObject(be, p)
#'
#' ## Show directory content of the stash
#' dir(file.path(tempdir(), "mem_stash"))
#'
#' ## Restore the object from the stash
#' res <- readMsObject(ChromBackendMemory(), p)
#' res
#'
#' ## In addition to the `saveMsObject()` and `readMsObject()` functions, also
#' ## the `saveObject()` and `readObject()` functions from *alabater.base* are
#' ## supported (for stashes in alabaster format).
#' library(alabaster.base)
#' res <- readObject(file.path(tempdir(), "mem_stash"))
#' res
#'
NULL

################################################################################
##    AlabasterParam
################################################################################

#' @importMethodsFrom alabaster.base saveObject
#'
#' @importFrom alabaster.base saveObjectFile
#'
#' @importFrom alabaster.base altSaveObject
#'
#' @rdname ChromBackendMemoryStash
setMethod("saveObject", "ChromBackendMemory", function(x, path, ...) {
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    .check_overwriting(file.path(path, "OBJECT"))
    saveObjectFile(path, "chrom_backend_memory")
    altSaveObject(x@chromData, path = file.path(path, "chromatograms_data"))
    altSaveObject(x@peaksData, path = file.path(path, "peaks_data"))
})

#' @importFrom alabaster.base registerValidateObjectFunction
#'
#' @importFrom alabaster.base readObjectFile
#'
#' @noRd
validateChromBackendMemory <- function(path = character(), metadata = list()) {
    .check_directory_content(path, c("OBJECT", "chromatograms_data",
                                     "peaks_data"))
    ob <- readObjectFile(path)
    if (ob$type != "chrom_backend_memory")
        stop("Invalid OBJECT format. Expected \"chrom_backend_memory\"",
             call. = FALSE)
}

#' @importFrom Chromatograms ChromBackendMemory
#'
#' @importFrom alabaster.base altReadObject
#'
#' @importFrom alabaster.base registerReadObjectFunction
#'
#' @noRd
readChromBackendMemory <- function(path = character(), metadata = list()) {
    validateChromBackendMemory(path, metadata)
    be <- ChromBackendMemory()
    be@chromData <- as.data.frame(altReadObject(
                                        file.path(path, "chromatograms_data")))
    be@peaksData <- lapply(altReadObject(file.path(path, "peaks_data")),
                            as.data.frame)
    validObject(be)
    be
}

#' @rdname ChromBackendMemoryStash
setMethod("saveMsObject", signature(object = "ChromBackendMemory",
                                    param = "AlabasterParam"),
          function(object, param) {
              saveObject(object, path = param@path)
          })

#' @rdname ChromBackendMemoryStash
setMethod("readMsObject", signature(object = "ChromBackendMemory",
                                    param = "AlabasterParam"),
          function(object, param) {
              readChromBackendMemory(path = param@path)
          })
