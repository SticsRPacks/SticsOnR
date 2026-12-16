stics_version <- SticsRFiles::get_stics_versions_compat()$latest_version

workspace_path <- SticsRFiles::get_examples_path(
  "xml",
  stics_version = stics_version
)

context("Exist Javastics ")

test_that("exist Javastics", {
  expect_error(check_javastics_path(workspace_path))
  expect_error(check_javastics_path(file.path(workspace_path, "xxx")))
})


test_that("id dir a Javastics one", {
  javastics <- local_fake_javastics_dir(add_javastics_exe = FALSE)
  expect_error(
    check_javastics_path(javastics),
    regexp = "This directory is not a JavaSTICS one"
  )
  local_fake_javastics_exe(dir = javastics)
  expect_true(is.null(check_javastics_path(javastics)))
})

# check javastics worksoace
