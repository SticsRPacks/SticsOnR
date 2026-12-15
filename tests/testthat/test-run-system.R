# # Tests on the directories resolution done by run_system() before running
# # the model, and on the warnings display helper.
#
test_that("run_system stops when a usm directory does not exist", {
  workspace <- local_fake_txt_workspace()

  stics_exe <- local_fake_stics_exe(dir = tempdir(), "stics_exe")

  expect_error(
    suppressWarnings(run_system(
      stics_exe,
      workspace,
      usm = "unknown_usm",
    )),
    regexp = "does/do not exist",
    fixed = TRUE
  )
})

test_that("run_system stops when not any subdirectories in workspace", {
  workspace <- local_fake_txt_workspace()

  stics_exe <- local_fake_stics_exe(dir = tempdir(), "stics_exe")

  expect_error(
    suppressWarnings(run_system(
      stics_exe,
      workspace,
      usm = "all"
    )),
    regexp = "Not any usm subdirectory in workspace",
    fixed = TRUE
  )
})


test_that("run_system stops when not any subdirectories in workspace", {
  workspace <- local_fake_txt_workspace(usm = c("usm1", "usm2", "usm3"))

  stics_exe <- local_fake_stics_exe(dir = tempdir(), "stics_exe")

  expect_error(
    suppressWarnings(run_system(
      stics_exe,
      workspace,
      usm = c("usm1", "usm2", "usm3", "usm4")
    )),
    regexp = "One or more directories does/do not exist",
    fixed = TRUE
  )
})


test_that("run_system stops when the workspace does not exist", {
  missing_workspace <- file.path(tempdir(), "no_such_workspace")
  stics_exe <- local_fake_stics_exe(dir = tempdir(), "stics_exe")

  expect_error(
    suppressWarnings(run_system(stics_exe, missing_workspace)),
    regexp = "does/do not exist",
    fixed = TRUE
  )
})

test_that("run_system stops on a missing executable before running", {
  workspace <- local_fake_txt_workspace()
  dir.create(file.path(workspace, "wheat"))

  expect_error(
    run_system(
      file.path(tempdir(), "no_such_stics_exe"),
      workspace,
      usm = "wheat"
    ),
    regexp = "doesn't exist"
  )
})

test_that("run_system does not change the working directory", {
  workspace <- local_fake_txt_workspace()
  stics_exe <- local_fake_stics_exe(dir = tempdir(), "stics_exe")
  work_dir <- getwd()

  try(
    suppressWarnings(run_system(stics_exe, workspace, usm = "unknown_usm")),
    silent = TRUE
  )

  expect_equal(getwd(), work_dir)
})
