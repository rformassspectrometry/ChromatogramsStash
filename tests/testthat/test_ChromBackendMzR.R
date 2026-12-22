test_that("saveMsObject/readMsObject,ChromBackendMzR,PlainTextParam works", {
    d <- file.path(tempdir(), "test_mzr")

    p <- PlainTextParam(d)
    expect_no_error(saveMsObject(be_mzr, p))
    expect_true(file.exists(file.path(d,
                            "chrom_backend_chromatograms_data.txt")))

    expect_error(saveMsObject(be_mzr, p), "contains already an Chromatograms")

    unlink(d, recursive = TRUE)

    ## Move the data files
    dir.create(d, recursive = TRUE)
    new_fls <- file.path(d, basename(MRM_file))
    file.copy(MRM_file, new_fls)

    a <- backendInitialize(ChromBackendMzR(), new_fls)
    expect_no_error(saveMsObject(a, p))
    file.remove(new_fls)
    ## No validity method for ChromBackendMzR
    ## expect_error(validObject(a), "File(s)", fixed = TRUE)
    ## expect_error(readMsObject(ChromBackendMzR(), p), "File(s)", fixed = TRUE)

    expect_no_error(
        b <- readMsObject(ChromBackendMzR(), p,
                          chromatogramsPath = dataOrigin(be_mzr)))
    expect_true(validObject(b))
    expect_equal(b$rtime, be_mzr$rtime)

    unlink(d, recursive = TRUE)

    ## consolidate
    expect_no_error(saveMsObject(be_mzr, p, consolidate = TRUE))
    expect_true(all(c("chrom_backend_chromatograms_data.txt",
                      basename(unique(dataOrigin(be_mzr)))) %in% dir(d)))
    res <- readMsObject(ChromBackendMzR(), p)
    expect_s4_class(res, "ChromBackendMzR")
    expect_equal(common_path(normalizePath(dataOrigin(res))), normalizePath(d))
    unlink(d, recursive = TRUE)
})

test_that("alabaster functionality works for ChromBackendMzR", {
    d <- file.path(tempdir(), "test_alabaster")

    expect_no_error(saveObject(be_mzr, d))
    expect_true(all(c("OBJECT", "chromatograms_data") %in% dir(d)))

    expect_no_error(validateChromBackendMzR(d))
    res <- readChromBackendMzR(d)
    expect_s4_class(res, "ChromBackendMzR")
    expect_equal(chromData(res), chromData(be_mzr))

    saveObjectFile(d, "other_whatever")
    expect_error(validateChromBackendMzR(d), "Invalid OBJECT")
    unlink(d, recursive = TRUE)

    ## Moving data files & providing chromatogramsPath
    mzml_path <- file.path(tempdir(), "test_mzr")
    dir.create(mzml_path, recursive = TRUE, showWarnings = FALSE)
    new_fls <- file.path(mzml_path, basename(MRM_file))
    file.copy(MRM_file, new_fls)
    a <- backendInitialize(ChromBackendMzR(), new_fls)

    saveObject(a, d)
    res <- readChromBackendMzR(d)
    expect_s4_class(res, "ChromBackendMzR")
    expect_equal(chromData(res), chromData(a))

    unlink(mzml_path, recursive = TRUE)
    expect_no_error(validateChromBackendMzR(d))
    expect_error(readObject(d), "missing")
    expect_no_error(
        res <- readChromBackendMzR(d, chromatogramsPath = dataOrigin(be_mzr)))
    expect_s4_class(res, "ChromBackendMzR")
    expect_equal(res$rtime, be_mzr$rtime)

    unlink(d, recursive = TRUE)

    ## consolidate
    expect_no_error(saveObject(be_mzr, d, consolidate = TRUE))
    expect_true(all(basename(unique(dataOrigin(be_mzr))) %in% dir(d)))
    res <- readMsObject(ChromBackendMzR(), param = AlabasterParam(d))
    expect_equal(common_path(normalizePath(dataOrigin(res))), normalizePath(d))

    ## Removing the data files
    unlink(file.path(d, basename(unique(dataOrigin(be_mzr)))))
    expect_error(res <- readChromBackendMzR(d), "missing")
    res <- readChromBackendMzR(
        d, chromatogramsPath = dataOrigin(be_mzr))
    expect_s4_class(res, "ChromBackendMzR")
    expect_true(validObject(res))

    unlink(d, recursive = TRUE)

    ## AlabasterParam
    p <- AlabasterParam(d)
    expect_no_error(saveMsObject(be_mzr, p))
    res <- readMsObject(ChromBackendMzR(), p)
    expect_equal(chromData(res), chromData(be_mzr))

    expect_error(saveMsObject(be_mzr, p),
                 "cannot save ChromBackendMzR at existing")
    unlink(d, recursive = TRUE)

    ## consolidate
    expect_no_error(saveMsObject(be_mzr, p, consolidate = TRUE))
    expect_true(all(basename(unique(dataOrigin(be_mzr))) %in% dir(d)))
    res <- readMsObject(ChromBackendMzR(), p)
    expect_equal(common_path(normalizePath(dataOrigin(res))), normalizePath(d))

    unlink(d, recursive = TRUE)
})

test_that("saveObject,ChromBackendMzR works with different chromatograms base path", {
    d1 <- file.path(tempdir(), "a")
    d2 <- file.path(tempdir(), "b")
    dir.create(d1)
    dir.create(d2)
    f1 <- file.path(d1, "a.mzML")
    f2 <- file.path(d2, "b.mzML")
    file.copy(MRM_file[1], f1)
    file.copy(MRM_file[1], f2)
    a <- backendInitialize(ChromBackendMzR(), c(f1, f2))
    expect_equal(common_path(normalizePath(dataOrigin(a))),
                 normalizePath(tempdir()))

    d <- file.path(tempdir(), "test_mzr")
    saveObject(a, d, consolidate = TRUE)
    expect_true(all(c("a", "b") %in% dir(d)))
    res <- readMsObject(ChromBackendMzR(), param = AlabasterParam(d))
    expect_true(validObject(res))
    expect_equal(common_path(normalizePath(dataOrigin(res))), normalizePath(d))
    expect_equal(res$mz, a$mz)

    ## Move the stash folder.
    fs::dir_copy(d, file.path(tempdir(), "test_mzr2"))
    unlink(d, recursive = TRUE)

    res <- readMsObject(ChromBackendMzR(),
                    param = AlabasterParam(file.path(tempdir(), "test_mzr2")))
    expect_true(validObject(res))

    unlink(d1, recursive = TRUE)
    unlink(d2, recursive = TRUE)
    unlink(file.path(tempdir(), "test_mzr2"))
})
