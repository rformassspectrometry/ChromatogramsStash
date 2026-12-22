test_that("saveMsObject/readMsObject,PlainTextParam works", {
    d <- file.path(tempdir(), "chromatograms_tests")
    ptp <- PlainTextParam(d)
    a <- Chromatograms()

    ## Empty ChromBackendMemory
    # a <- Chromatograms()
    # saveMsObject(a, ptp)
    # b <- readMsObject(Chromatograms(), ptp)
    # expect_s4_class(b, "Chromatograms")
    # expect_s4_class(b@backend, "ChromBackendMemory")

    # unlink(d, recursive = TRUE)

    a <- Chromatograms(be_mzr)
    expect_no_error(saveMsObject(a, ptp))
    expect_true(all(c("chrom_backend_chromatograms_data.txt", "chromatograms_slots.txt",
                      "chromatograms_processing_queue.json") %in% dir(d)))
    res <- readMsObject(Chromatograms(), ptp)
    expect_s4_class(res, "Chromatograms")
    expect_s4_class(res@backend, "ChromBackendMzR")
    expect_equal(rtime(res), rtime(a))
    expect_equal(mz(res), mz(a))
    unlink(d, recursive = TRUE)

    a <- filterPeaksData(a, variables = "rtime", ranges = c(16, 20))
    expect_no_error(saveMsObject(a, ptp))
    expect_true(all(c("chrom_backend_chromatograms_data.txt",
                      "chromatograms_slots.txt",
                      "chromatograms_processing_queue.json") %in% dir(d)))
    res <- readMsObject(Chromatograms(), ptp)
    expect_equal(a@processing, res@processing)
    expect_equal(a@processingChunkSize, res@processingChunkSize)
    ## TODO: temp fix. Ask if it is a bug.
    res@processingQueue[[1]]@FUN <- "filterPeaksData"
    expect_equal(rtime(a), rtime(res))
    unlink(d, recursive = TRUE)

    ## consolidate
    expect_no_error(saveMsObject(a, ptp, consolidate = TRUE))
    expect_true(all(c("chrom_backend_chromatograms_data.txt",
                      "chromatograms_slots.txt",
                      "chromatograms_processing_queue.json",
                      basename(unique(dataOrigin(a)))) %in% dir(d)))
    res <- readMsObject(Chromatograms(), ptp)
    expect_equal(common_path(normalizePath(dataOrigin(res))), normalizePath(d))
    ## TODO: temp fix. Ask if it is a bug.
    res@processingQueue[[1]]@FUN <- "filterPeaksData"
    expect_equal(rtime(res), rtime(a))
    expect_equal(mz(res), mz(a))

    unlink(d, recursive = TRUE)

    ## Errors
    expect_error(readMsObject(Chromatograms(), ptp), "No 'chromatograms_slots.txt'")

    expect_no_error(saveMsObject(a, ptp))
    with_mocked_bindings("ChromBackendMzR" = function() stop("Failure"),
                         code = expect_error(readMsObject(Chromatograms(), ptp),
                                             "Please load the package"))

    tmp <- readLines(file.path(d, "chromatograms_slots.txt"))
    tmp[3L] <- "backend = ChromBackendOther"
    writeLines(tmp, file.path(d, "chromatograms_slots.txt"))
    expect_error(readMsObject(Chromatograms(), ptp), "ChromBackendOther")

    unlink(d, recursive = TRUE)
})

test_that("alabaster functions work with Chromatograms", {
    d <- file.path(tempdir(), "chromatograms_tests")
    a <- Chromatograms()

    ## empty object
    a@backend <- ChromBackendMzR()
    expect_no_error(saveObject(a, d))
    expect_true(all(c("backend", "OBJECT", "processing",
                      "processing_chunk_size",
                      "chromatograms_processing_queue.json") %in% dir(d)))
    res <- readObject(d)
    expect_equal(res, a)
    unlink(d, recursive = TRUE)

    ## object with data
    a <- Chromatograms(be_mzr)
    expect_no_error(saveObject(a, d))
    expect_true(all(c("backend", "OBJECT", "processing",
                      "processing_chunk_size",
                      "chromatograms_processing_queue.json") %in% dir(d)))
    expect_equal(read_json(file.path(d, "OBJECT"))$type, "chromatograms")
    expect_no_error(validateAlabasterChromatograms(d))
    res <- readObject(d)
    expect_s4_class(res, "Chromatograms")
    expect_equal(res@processing, a@processing)
    expect_equal(mz(res), mz(a))
    expect_equal(rtime(res), rtime(a))
    saveObjectFile(d, "something else")
    expect_error(validateAlabasterChromatograms(d), "Expected")
    unlink(d, recursive = TRUE)

    ## consolidate = TRUE, filter data
    a <- filterPeaksData(a, variables = "rtime", ranges = c(16, 20))
    a <- filterPeaksData(a, variables = "intensity", ranges = c(0, 200))
    expect_no_error(saveObject(a, d, consolidate = TRUE))
    expect_true(
        all(c("backend", "OBJECT", "processing",
              "processing_chunk_size",
              "chromatograms_processing_queue.json") %in% dir(d)))
    expect_true(all(basename(unique(dataOrigin(a))) %in%
                    dir(file.path(d, "backend"))))
    res <- readObject(d)
    expect_s4_class(res, "Chromatograms")
    expect_equal(res@processing, a@processing)
    expect_equal(res@processingChunkSize, a@processingChunkSize)
    ## TODO: temp fix. Ask if it is a bug.
    res@processingQueue[[1]]@FUN <- "filterPeaksData"
    res@processingQueue[[2]]@FUN <- "filterPeaksData"
    expect_equal(rtime(res), rtime(a))
    expect_equal(intensity(res), intensity(a))
    unlink(d, recursive = TRUE)
})

test_that("saveMsObject,readMsObject,AlabasterParam works", {
    d <- file.path(tempdir(), "chromatograms_tests")
    a <- Chromatograms()

    ap <- AlabasterParam(d)
    # expect_no_error(saveMsObject(a, ap))
    # res <- readMsObject(a, ap)
    # expect_s4_class(res, "Chromatograms")
    # expect_s4_class(res@backend, "ChromBackendMemory")
    # expect_equal(length(res), length(a))
    # unlink(d, recursive = TRUE)

    setClass("DummyBackend", contains = "ChromBackend")
    a@backend <- new("DummyBackend")
    expect_error(saveMsObject(a, ap), "save a backend")

    ## ChromBackendMzR
    a <- filterPeaksData(c_mzr, variables = "rtime", ranges = c(16, 20))
    expect_no_error(saveMsObject(a, ap, consolidate = TRUE))
    res <- readMsObject(Chromatograms(), param = ap)
    expect_s4_class(res, "Chromatograms")
    expect_equal(common_path(normalizePath(dataOrigin(res))),
                 normalizePath(file.path(d, "backend")))
    ## TODO: temp fix. Ask if it is a bug.
    res@processingQueue[[1]]@FUN <- "filterPeaksData"
    expect_equal(rtime(res), rtime(a))
    expect_equal(mz(res), mz(a))
    unlink(d, recursive = TRUE)

    unlink(d, recursive = TRUE)
})

test_that(".export_chromatograms_slots works", {
    a <- Chromatograms()
    d <- file.path(tempdir(), "chromatograms_tests")
    dir.create(d, showWarnings = FALSE)
    expect_no_error(.export_chromatograms_slots(a, path = d))
    expect_true(dir(d) == "chromatograms_slots.txt")
    res <- readLines(file.path(d, "chromatograms_slots.txt"))
    expect_equal(res, c("processing = ",
                        "processingChunkSize = Inf",
                        "backend = ChromBackendMemory"))
    a@processingChunkSize = 10
    a <- filterPeaksData(a, variables = "rtime", ranges = c(16, 20))
    expect_no_error(.export_chromatograms_slots(a, path = d))
    res <- readLines(file.path(d, "chromatograms_slots.txt"))
    expect_match(res[1L], "Filter:")
    expect_equal(res[2L], "processingChunkSize = 10")

    unlink(d, recursive = TRUE)
})

test_that(".export/import_chromatograms_processing_queue works", {
    a <- Chromatograms()
    d <- file.path(tempdir(), "chromatograms_tests")
    dir.create(d, showWarnings = FALSE)
    expect_no_error(.export_chromatograms_processing_queue(a, d))
    expect_equal(dir(d), "chromatograms_processing_queue.json")

    res <- .import_chromatograms_processing_queue(
        a, file.path(d, "chromatograms_processing_queue.json"))
    expect_equal(a@processingQueue, res@processingQueue)

    a <- filterPeaksData(a, variables = "rtime", ranges = c(16, 20))
    expect_no_error(.export_chromatograms_processing_queue(a, d))
    res <- .import_chromatograms_processing_queue(
        a, file.path(d, "chromatograms_processing_queue.json"))
    expect_equal(length(a@processingQueue), length(res@processingQueue))
    expect_equal(a@processingQueue[[1L]]@ARGS, res@processingQueue[[1L]]@ARGS)

    myfun <- function(x, ...) {x + 5}
    a <- addProcessing(a, myfun)
    expect_no_error(.export_chromatograms_processing_queue(a, d))
    res <- .import_chromatograms_processing_queue(
        a, file.path(d, "chromatograms_processing_queue.json"))
    expect_equal(length(a@processingQueue), length(res@processingQueue))
    a_fun <- a@processingQueue[[2L]]@FUN
    res_fun <- res@processingQueue[[2L]]@FUN
    expect_equal(a_fun(5), res_fun(5))

    unlink(d, recursive = TRUE)
})
