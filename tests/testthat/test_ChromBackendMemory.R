test_that("alabaster stash works for ChromBackendMemory", {
    d <- file.path(tempdir(), "mem_test")

    expect_no_error(saveObject(be, d))
    expect_true(all(c("OBJECT", "chromatograms_data", "peaks_data") %in%
                    dir(d)))

    expect_no_error(validateChromBackendMemory(d))
    res <- readChromBackendMemory(d)
    expect_s4_class(res, "ChromBackendMemory")
    expect_equal(chromData(res), chromData(be))

    saveObjectFile(d, "other_whatever")
    expect_error(validateChromBackendMemory(d), "Invalid OBJECT")
    unlink(d, recursive = TRUE)

    ## Moving data files & providing chromatogramsPath
    mzml_path <- file.path(tempdir(), "test")
    dir.create(mzml_path, recursive = TRUE, showWarnings = FALSE)
    new_fls <- file.path(mzml_path, basename(MRM_file))
    file.copy(MRM_file, new_fls)
    a_mzr <- backendInitialize(ChromBackendMzR(), new_fls)
    a <- setBackend(Chromatograms(a_mzr), ChromBackendMemory())
    a <- a@backend

    saveObject(a, d)
    res <- readChromBackendMemory(d)
    expect_s4_class(res, "ChromBackendMemory")
    expect_equal(chromData(res), chromData(a))

    unlink(d, recursive = TRUE)

    ## AlabasterParam
    p <- AlabasterParam(d)
    expect_no_error(saveMsObject(be, p))
    res <- readMsObject(ChromBackendMemory(), p)
    expect_equal(chromData(res), chromData(be))

    expect_error(saveMsObject(be, p),
                 "cannot save ChromBackendMemory at existing")
    unlink(d, recursive = TRUE)
})
