test_that ("insert_counters_in_tests handles ordinary test descriptions", {

    # Reproduces https://github.com/mpadge/typetracer/issues/29.

    pkg_dir <- file.path (tempdir (), "faketypetracerpkg")
    test_path <- file.path (pkg_dir, "tests", "testthat")
    dir.create (test_path, recursive = TRUE, showWarnings = FALSE)
    withr::defer (unlink (pkg_dir, recursive = TRUE))

    test_file <- file.path (test_path, "test-tricky.R")
    writeLines (
        c (
            "test_that (\"act_funs() accepts a named activation\", {",
            "    expect_true (TRUE)",
            "})",
            "",
            "test_that (\"validate_activation() errors when it doesn't exist\", {",
            "    expect_true (TRUE)",
            "})",
            "",
            "test_that (\"aborts when {pkgname} isn't installed\", {",
            "    expect_true (TRUE)",
            "})",
            "",
            "test_that (\"a test with no brace block\", expect_true (TRUE))"
        ),
        test_file
    )

    withr::local_options (list (typetracedir = tempdir ()))
    expect_silent (typetracer:::insert_counters_in_tests (pkg_dir))

    expect_error (parse (test_file), NA)

    injected <- readLines (test_file)
    expect_identical (length (grep ("^traces <- list\\.files \\(", injected)), 3L)
    expect_identical (length (grep ("expect_true", injected)), 4L)
})

test_that ("each test gets a separate counter and keeps its original label", {

    pkg_dir <- withr::local_tempdir ()
    test_path <- file.path (pkg_dir, "tests", "testthat")
    dir.create (test_path, recursive = TRUE)
    withr::local_options (list (typetracedir = pkg_dir))

    labels <- c (
        "lm/limma agree", "lm limma agree", "lm_limma agree",
        "lm\\limma agree", "it's \"quoted\"", "lm/limma agree"
    )
    # The fifth test makes no traced calls, so it shares a start with the sixth.
    calls <- sprintf ('file.create ("../../typetrace_%d")', seq_along (labels))
    calls [5] <- "TRUE"
    tests <- sprintf (
        'test_that (%s, { expect_true (%s) })',
        encodeString (labels, quote = '"'), calls
    )
    writeLines (tests, file.path (test_path, "test-a.R"))
    writeLines (
        'test_that ("lm/limma agree", { expect_true (TRUE) })',
        file.path (test_path, "test-b.R")
    )

    typetracer:::insert_counters_in_tests (pkg_dir)
    out <- testthat::test_dir (test_path, reporter = "silent")
    counters <- typetracer:::read_test_trace_numbers (pkg_dir)
    expect_identical (counters$trace_number, c (0:4, 4:5))
    result <- typetracer:::match_test_counters (counters, out)
    expect_identical (result$test_name, c (labels, labels [1]))
    expect_identical (
        basename (result$test_file),
        c (rep ("test-a.R", 6), "test-b.R")
    )
})

test_that ("generated code quotes Windows paths", {
    pkg_dir <- withr::local_tempdir ()
    test_path <- file.path (pkg_dir, "tests", "testthat")
    dir.create (test_path, recursive = TRUE)
    test_file <- file.path (test_path, "test-win.R")
    writeLines ('test_that ("test", { expect_true (TRUE) })', test_file)

    trace_dir <- "C:\\Users\\test\\temp"
    withr::local_options (list (typetracedir = trace_dir))
    typetracer:::insert_counters_in_tests (pkg_dir)
    expect_error (parse (test_file), NA)
})
