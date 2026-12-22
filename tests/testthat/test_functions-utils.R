test_that(".check_overwriting works", {
    expect_error(.check_overwriting(tempdir()), "contains already")
    expect_no_error(.check_overwriting(file.path(tempdir(), "a")))
})

test_that(".check_class_comment works", {
    expect_error(.check_class_comment("a", "b", "c"), "Invalid class defined")
    expect_no_error(.check_class_comment("a", "b", "a"))
})

test_that(".check_directory_content works", {
    expect_error(.check_directory_content(tempdir(), "my_file"), "not found")
    file.create(file.path(tempdir(), "my_file"))
    expect_no_error(.check_directory_content(tempdir(), "my_file"))
    unlink(file.path(tempdir(), "my_file"))
})

test_that(".write_chromatograms_data works", {
    a <- data.frame(a = 1:3, b = "b")
    fl <- file.path(tempdir(), "test.txt")
    expect_no_error(.write_chromatograms_data(a, file = fl))
    b <- read.table(fl, header = TRUE, sep = "\t")
    rownames(b) <- NULL
    expect_equal(a, b)
    unlink(fl)
})

test_that(".read_chromatograms_data works", {
    a <- data.frame(a = 1:4, b = "d")
    fl <- file.path(tempdir(), "test.txt")
    write.table(a, file = fl, sep = "\t", row.names = FALSE)
    expect_no_error(b <- .read_chromatograms_data(fl))
    expect_equal(a, b)
    unlink(fl)
})

test_that(".consolidate_data_origin works", {
    a <- be_mzr
    d <- file.path(tempdir(), "test_consolidate")
    res <- .consolidate_data_origin(a, d)
    expect_true(dir.exists(d))
    expect_true(length(dir(d)) == 1)
    ## expect_error(validObject(res), "not found")
    expect_equal(basename(dataOrigin(a)), basename(dataOrigin(res)))
    expect_true(all(grepl("^\\.", dataOrigin(res))))
    unlink(d, recursive = TRUE)
})

test_that(".stash_to_absolute_path works", {
    expect_warning(a <- .stash_to_absolute_path("./rel/path/file.txt", "/abs"))
    expect_true(grepl("/abs/rel/path/file.txt", a, fixed = TRUE))

    expect_warning(a <- .stash_to_absolute_path("./rel/path/file.txt",
                                                "D:/abs"))
    expect_true(a == "D:/abs/rel/path/file.txt")

    expect_warning(a <- .stash_to_absolute_path("./rel/path/file.txt",
                                                "D:\\absolute\\"))
    if (.Platform$OS.type != "unix")
        expect_equal(a, "D:/absolute/rel/path/file.txt")
})
