## Utility functions used across backends/implementations.

#' Check if the file `x` already exists and throw an error if that's TRUE
#'
#' Used in:
#' - *R/ChromBackendMzR.R*: `saveMsObject()`, `saveObject()`
#'
#' @noRd
.check_overwriting <- function(x) {
    if (file.exists(x))
        stop("The provided path contains already an Chromatograms object ",
             "stash. Overwriting an existing stash is not supported. Please ",
             "remove the directory defined with parameter 'path' first.",
             call. = FALSE)
}

#' Check for presence of files `expected` in `path`
#'
#' Used in:
#' - *R/ChromBackendMzR.R*: `readMsObject()`, `validateMsBackendMzR()`
#'
#' @noRd
.check_directory_content <- function(path, expected = character()) {
    if (any(miss <- !file.exists(file.path(path, expected))))
        stop("file(s) ", paste0("\"", expected[miss], "\"", collapse = ", "),
             " not found in ", path, call. = FALSE)
}

#' Check the type of class (`expected`) written e.g. to a text file as a comment
#'
#' Used in:
#' - *R/ChromBackendMzR*: `readMsObject()`
#'
#' @noRd
.check_class_comment <- function(x, file, expected) {
    if (x[1L] != expected)
        stop("Invalid class defined in \"", file, "\": found \"", x[1L],
             "\", but it should be \"", expected, "\".", call. = FALSE)
}

#' Copy files from their original location into the stash folder `path` and
#' replace the absolute path with a relative path in column `"dataStorage"` of
#' the `@chromData`.
#'
#' Used in:
#' - *R/ChromBackendMzR.R*: `saveMsObject()` for `PlainTextParam` and
#'   `saveObject()`
#'
#' @param x `ChromBackend` with a `@chromData` slot and `"dataStorage"` column
#'
#' @param path `character(1)` with the path of the stash
#'
#' @return input object but with relative data origin names (relative
#' **within** the stash folder)
#'
#' @importFrom MsCoreUtils common_path
#'
#' @importFrom Chromatograms dataOrigin
#'
#' @noRd
.consolidate_data_origin <- function(x, path) {
    bp <- normalizePath(common_path(dataOrigin(x)))
    ufiles <- normalizePath(unique(dataOrigin(x)))
    nfiles <- sub(bp, file.path(path, ""), ufiles, fixed = TRUE)
    lapply(unique(dirname(nfiles)), dir.create, recursive = TRUE,
           showWarnings = FALSE)
    file.copy(ufiles, nfiles)
    afiles <- factor(normalizePath(dataOrigin(x)), levels = ufiles)
    fn <- sub(bp, "", levels(afiles), fixed = TRUE)
    fn <- sub("\\", "", fn, fixed = TRUE)
    levels(afiles) <- file.path(".", fn)
    x@chromData$dataOrigin <- as.character(afiles)
    x
}

#' Helper function to write a `chromData` `data.frame` to a tab-delimited
#' text file.
#'
#' Used in:
#' - *R/ChromBackendMzR*: `saveMsObject()`
#'
#' @noRd
#'
#' @importFrom utils write.table
.write_chromatograms_data <- function(x, file, sep = "\t", quote = TRUE,
                                        row.names = FALSE, ...) {
    suppressWarnings(
        write.table(as.data.frame(x), file = file, sep = sep, quote = quote,
                    row.names = row.names, ...))
}

#' Helper function to read a `chromData` `data.frame` from a tab-delimited
#' text file.
#'
#' Used in:
#' - *R/ChromBackendMzR.R*: `readMsObject()`
#'
#' @noRd
#'
#' @importFrom utils read.table
.read_chromatograms_data <- function(file, sep = "\t", header = TRUE, ...) {
    d <- read.table(file = file, sep = sep, header = header, ...)
    rownames(d) <- NULL
    d
}

#' Convert a stash-local into an absolute path.
#'
#' Used in:
#' - *R/ChromBackendMzR.R*: `readMsObject()`
#'
#' @param x `character` with the stash-relative paths.
#'
#' @param path `character(1)` with the absolute path to the stash directory.
#'
#' @return the absolute path for `x`
#'
#' @noRd
.stash_to_absolute_path <- function(x, path) {
    path <- normalizePath(path, winslash = "/")
    normalizePath(sub("^[.]", path, x), winslash = "/", mustWork = FALSE)
}
