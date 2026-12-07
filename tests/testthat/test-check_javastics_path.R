stics_version <- SticsRFiles::get_stics_versions_compat()$latest_version

workspace_path <- SticsRFiles::get_examples_path(
  "xml",
  stics_version = stics_version
)

context("Exist Javasitcs ")

test_that("exist Javastics", {
  expect_error(check_javastics_path(workspace_path))
  expect_error(check_javastics_path(file.path(workspace_path, "xxx")))
})
