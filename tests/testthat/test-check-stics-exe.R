# Tests on check_stics_exe(), for the cases that can be checked without a
# real Stics executable.

test_that("check_stics_exe stops on a missing executable", {
  missing_exe <- file.path(tempdir(), "no_such_stics_exe")

  expect_error(
    check_stics_exe(missing_exe),
    regexp = "doesn't exist"
  )
})

test_that("check_stics_exe returns FALSE on a missing executable", {
  missing_exe <- file.path(tempdir(), "no_such_stics_exe")

  expect_false(check_stics_exe(missing_exe, stop_on_error = FALSE))
})

test_that("check_stics_exe informs the user when verbose", {
  missing_exe <- file.path(tempdir(), "no_such_stics_exe")

  expect_message(
    check_stics_exe(missing_exe, stop_on_error = FALSE, verbose = TRUE),
    regexp = "does not exist"
  )
})

test_that("check_stics_exe does not change the working directory", {
  missing_exe <- file.path(tempdir(), "no_such_stics_exe")
  work_dir <- getwd()

  check_stics_exe(missing_exe, stop_on_error = FALSE)
  expect_equal(getwd(), work_dir)

  try(check_stics_exe(missing_exe), silent = TRUE)
  expect_equal(getwd(), work_dir)
})


test_that("check_stics_exe fails on a file that does not exist", {
  not_an_exe <- file.path(tempdir(), "not_a_stics_exe.txt")

  on.exit(unlink(not_an_exe), add = TRUE)

  expect_error(
    suppressWarnings(check_stics_exe(not_an_exe)),
    regexp = "Executable file doesn't exist"
  )
  expect_false(
    suppressWarnings(check_stics_exe(not_an_exe, stop_on_error = FALSE))
  )
})

test_that("check_stics_exe fails on a file that is not an executable", {
  not_an_exe <- file.path(tempdir(), "not_a_stics_exe.txt")
  writeLines("I am not an executable", not_an_exe)
  on.exit(unlink(not_an_exe), add = TRUE)

  expect_error(
    suppressWarnings(check_stics_exe(not_an_exe)),
    regexp = "not a STICS executable"
  )
  expect_false(
    suppressWarnings(check_stics_exe(not_an_exe, stop_on_error = FALSE))
  )
})

test_that("check_stics_exe ... is an executable, without a version string, check will fail", {
  an_exe <- local_fake_stics_exe(
    tempdir(),
    "a_stics_executable",
    add_version_line = FALSE
  )

  on.exit(unlink(an_exe), add = TRUE)

  is_an_exe <- check_stics_exe(an_exe)
  expect_true(
    suppressWarnings(is_an_exe)
  )
  expect_true(
    suppressWarnings(is.na(attr(is_an_exe, "version")))
  )
})


test_that("check_stics_exe ... is an executable, with a version string, check will succeed", {
  # default version string
  is_an_exe <- local_fake_stics_exe(
    tempdir(),
    "a_stics_executable",
    version_line = " stics_v10.4.1_2025-07-30",
    add_version_line = TRUE
  )

  on.exit(unlink(is_an_exe), add = TRUE)

  expect_true(
    suppressWarnings(check_stics_exe(is_an_exe))
  )
  version <- attr(check_stics_exe(is_an_exe), "version")
  expect_true(version == "10.4.1")
})
