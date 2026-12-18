## Save/read ChromBackendMzR instances to plain text file format.

#' @title ChromBackendMzR Stash
#'
#' @name ChromBackendMzRStash
#'
#' @description
#'
#' `ChromBackendMzR` classes can be stashed to (or read from) plain text
#' file-based or *alabaster*-based formats using the [saveMsObject()] and
#' [readMsObject()] functions combined with the [PlainTextParam] and
#' [AlabasterParam] parameter objects, respectively. Setting parameter
#' `consolidate = TRUE` in the `saveMsObject()` or `saveObject()` function
#' will copy also the original chromatographic data files into the folder
#' generating a self-consistent stash. This stash folder can also be copied to
#' another computer or location in the file system without the need to use
#' parameter `chromatogramsPath` when restoring the data.
#'
#' Additional properties of the stash formats are described in detail in the
#' sections below.
#'
#' @details
#'
#' `ChromBackendMzR` objects don't contain any peaks data (i.e., *m/z* and
#' intensity values) but retrieve these from the original chromatographic data
#' files (in mzML, mzXML or CDF format). Unless `consolidate = TRUE` is used, a
#' `ChromBackendMzR` stash will therefore only contain the chromatograms
#' metadata (i.e., the chromatograms variables) but no peaks data. The
#' reference to the original chromatographic data files is stored as
#' chromatograms variable *dataStorage* and if the files are no longer
#' available in the directory specified by *dataStorage* the restored object
#' will not be valid, unless the new location is provided with parameter
#' `chromatogramsPath`.
#'
#' @section *alabaster*-based format, `AlabasterParam`:
#'
#' The `saveMsObject()` with an `AlabasterParam` parameter object stashes the
#' provided `ChromBackendMzR` object in an *alabster*-based format into the
#' directory defined with argument `param` of the `AlabasterParam`.
#' `readMsObject()` with `AlabasterParam` restores a previously stashed
#' `ChromBackend` object. Optional parameter `chromatogramsPath` allows to
#' specify the storage path of the chromatographic data files referenced by the
#' `ChromBackendMzR` (in case they are no longer in the same directory when
#' saving the object).
#'
#' In addition, the *alabaster* methods `saveObject()` and `readObject()` can
#' be used to save and read `ChromBackendMzR` objects.
#'
#' @section Text-file format, `PlainTextParam`:
#'
#' The `saveMsObject()` function with the `PlainTextParam` stores the
#' chromatograms metadata (chromatograms variables) of an `ChromBackendMzR` to
#' a plain tabulator delimited text file with the name
#' *chrom_backend_chromatograms_data.txt* in the directory specified with
#' parameter `path` of the `PlainTextParam` object. Importantly, the peaks data
#' (the *m/z* and intensity values) are **not** exported with `saveMsObject()`.
#'
#' `readMsObject()` restores a previously stashed `ChromBackendMzR` object from
#' the directory specified with parameter `path` of the `PlainTextParam`.
#'
#' The additional parameter `chromatogramsPath` of `readMsObject()` allows to
#' define the path to the chromatographic data files containing the full
#' chromatographic data (i.e., the mzML, mzXML or CDF files referred to by the
#' `ChromBackendMzR`).
#'
#' @param consolidate `logical(1)` whether in addition to the chromatograms
#'     metadata also the original chromatographic data files should be stored
#'     in the stash folder. Default is `consolidate = FALSE`.
#'
#' @param object An `ChromBackendMzR` object.
#'
#' @param param Either a `PlainTextParam` or `AlabasterParam`.
#'
#' @param path For `saveObject()`: `character(1)` with the path where the
#'     object should be stored in.
#'
#' @param chromatogramsPath For `readMsObject()`: optional `character(1)` with
#'     the path to the chromatographic data files (mzML, mzXML or CDF) in case
#'     they are on longer available in the folder referred to by the original
#'     stashed `ChromBackendMzR` object.
#'
#' @param x An `ChromBackendMzR` object.
#'
#' @param ... Currently ignored.
#'
#' @return `readMsObject()` returns an [Chromatograms::ChromBackendMzR] object.
#'
#' @author Gabriele Tomè, Philippine Louail, Johannes Rainer
#'
#' @examples
#'
#' library(ChromatogramsStash)
#' library(Chromatograms)
#' library(MsDataHub)
#'
#' ## Create a ChromBackendMzR from test data
#' be <- backendInitialize(ChromBackendMzR(), MRM.standmix.5.mzML())
#' be
#'
#' ## Define a folder where to stash the object
#' pth <- file.path(tempdir(), "mzr_stash")
#'
#' ## Stash the object to this folder in a plain text-based format
#' saveMsObject(be, PlainTextParam(pth))
#'
#' ## Restore the stashed object
#' res <- readMsObject(ChromBackendMzR(), PlainTextParam(pth))
#' res
#'
#' ## Clean-up
#' unlink(pth, recursive = TRUE)
#'
#' ## Store the data in *alabaster* format including also the original
#' ## chromatographic data files (`consolidate = TRUE`)
#' saveMsObject(be, AlabasterParam(pth), consolidate = TRUE)
#'
#' ## Get the directory content of the stash folder:
#' dir(pth)
#'
#' ## Restore the object
#' res <- readMsObject(ChromBackendMzR(), AlabasterParam(pth))
#' res
#'
#' ## If the data is exported with `consolidate = FALSE` (the default), the
#' ## new location of chromatographic data files could be provided with
#' ## parameter `chromatogramsPath` of the `readMsObject()` function in case
#' ## they are no longer in the path referenced by the stashed object.
#'
#' ## Clean-up
#' unlink(pth, recursive = TRUE)
NULL

################################################################################
##    PlainTextParam
################################################################################

#' @importMethodsFrom MsStash saveMsObject
#'
#' @importClassesFrom Chromatograms ChromBackendMzR
#'
#' @rdname ChromBackendMzRStash
setMethod("saveMsObject", signature(object = "ChromBackendMzR",
                                    param = "PlainTextParam"),
          function(object, param, consolidate = FALSE) {
              ##   object <- dropNaChromatogramsVariables(object)
              dir.create(param@path, showWarnings = FALSE, recursive = TRUE)
              fl <- file.path(param@path,
                            .chromatographic_BACKEND_MZR_DATA_FILE)
              .check_overwriting(fl)
              writeLines(paste0("# ", class(object)[1L]), con = fl)
              if (nrow(object@chromData)) {
                  if (consolidate)
                      object <- .consolidate_data_storage(object, param@path)
                  .write_chromatograms_data(object@chromData, fl, append = TRUE)
              }
          })

#' @importMethodsFrom MsStash readMsObject
#'
#' @importFrom methods validObject
#'
#' @rdname ChromBackendMzRStash
setMethod("readMsObject", signature(object = "ChromBackendMzR",
                                    param = "PlainTextParam"),
          function(object, param, chromatogramsPath = character()) {
              fl <- file.path(param@path,
                            .chromatographic_BACKEND_MZR_DATA_FILE)
              .check_directory_content(param@path,
                                    .chromatographic_BACKEND_MZR_DATA_FILE)
              l2 <- readLines(fl, n = 2)
              .check_class_comment(l2, .chromatographic_BACKEND_MZR_DATA_FILE,
                                   "# ChromBackendMzR")
              if (length(l2) > 1L) {
                  object@chromData <- .read_chromatograms_data(fl)
                  if (length(chromatogramsPath))
                      dataOrigin(object) <- chromatogramsPath
                  if (all(grepl("^[.](/|\\\\)",
                                unique(object@chromData$dataOrigin))))
                      object@chromData$dataOrigin <- .stash_to_absolute_path(
                          object@chromData$dataOrigin, param@path)
              }
              validObject(object)
              object
          })

.chromatographic_BACKEND_MZR_DATA_FILE <- "chrom_backend_chromatograms_data.txt"

################################################################################
##    AlabasterParam
################################################################################

#' @importMethodsFrom alabaster.base saveObject
#'
#' @importFrom alabaster.base saveObjectFile
#'
#' @importFrom alabaster.base altSaveObject
#'
#' @rdname ChromBackendMzRStash
setMethod("saveObject", "ChromBackendMzR", function(x, path,
                                                    consolidate = FALSE, ...) {
    ## x <- dropNaChromatogramsVariables(x)
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    .check_overwriting(file.path(path, "OBJECT"))
    saveObjectFile(path, "chrom_backend_mz_r")
    if (consolidate && nrow(x@chromData))
        x <- .consolidate_data_storage(x, path)
    altSaveObject(x@chromData, path = file.path(path, "chromatograms_data"))
})

#' @importFrom alabaster.base registerValidateObjectFunction
#'
#' @importFrom alabaster.base readObjectFile
#'
#' @noRd
validateChromBackendMzR <- function(path = character(), metadata = list()) {
    .check_directory_content(path, c("OBJECT", "chromatograms_data"))
    ob <- readObjectFile(path)
    if (ob$type != "chrom_backend_mz_r")
        stop("Invalid OBJECT format. Expected \"chrom_backend_mz_r\"",
             call. = FALSE)
}

#' @importFrom alabaster.base altReadObject
#'
#' @importFrom alabaster.base registerReadObjectFunction
#'
#' @importFrom Chromatograms ChromBackendMzR
#'
#' @noRd
readChromBackendMzR <- function(path = character(), metadata = list(),
                             chromatogramsPath = character()) {
    validateChromBackendMzR(path, metadata)
    be <- ChromBackendMzR()
    be@chromData <- as.data.frame(altReadObject(
                                        file.path(path, "chromatograms_data")))
    if(nrow(be@chromData)) {
        if (length(chromatogramsPath))
            dataOrigin(be) <- chromatogramsPath
        if (all(grepl("^[.](/|\\\\)", unique(be@chromData$dataOrigin))))
            be@chromData$dataOrigin <- .stash_to_absolute_path(
                be@chromData$dataOrigin, param@path)
    }
    if (nrow(be@chromData) &&
            !all(file.exists(unique(be@chromData$dataOrigin))))
        stop("One or more data file(s) missing. Please use parameter ",
             "'chromatogramsPath' if data files have been moved.")
    validObject(be)
    be
}

#' @rdname ChromBackendMzRStash
setMethod("saveMsObject", signature(object = "ChromBackendMzR",
                                    param = "AlabasterParam"),
          function(object, param, consolidate = FALSE) {
              saveObject(object, path = param@path, consolidate = consolidate)
          })

#' @rdname ChromBackendMzRStash
setMethod("readMsObject", signature(object = "ChromBackendMzR",
                                    param = "AlabasterParam"),
          function(object, param, chromatogramsPath = character()) {
              readChromBackendMzR(path = param@path,
                                  chromatogramsPath = chromatogramsPath)
          })
