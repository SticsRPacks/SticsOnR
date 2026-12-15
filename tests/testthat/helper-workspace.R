# Helpers shared by the test files.

#' Create a temporary Stics workspace, removed when the caller exits
#'
#' @param envir Environment the temporary directory life cycle is bound to,
#' the calling environment (i.e. the `test_that()` block) by default.
#'
#' @return The path of the created directory.
#'
#' @noRd
local_fake_xml_workspace <- function(
  envir = parent.frame(),
  add_usms_file = TRUE
) {
  workspace <- tempfile("stics_workspace_")
  dir.create(workspace, recursive = TRUE)

  if (add_usms_file) {
    writeLines(
      "fake usms file",
      con = file.path(file.path(workspace, "usms.xml"))
    )
  }

  # Remove the directory as soon as the calling block is left
  cleanup <- substitute(
    unlink(dir, recursive = TRUE),
    list(dir = workspace)
  )

  cleanup <- substitute(unlink(dir, recursive = TRUE), list(dir = workspace))
  do.call(on.exit, list(cleanup, add = TRUE), envir = envir)

  workspace
}


# Helpers shared by the test files.

#' Create a temporary Stics workspace, and creating usms sub-folders
#'
#' @param envir Environment the temporary directory life cycle is bound to,
#' the calling environment (i.e. the `test_that()` block) by default.
#' @param usm usms names vector
#' @param overwrite TRUE to overwrite a folder FALSE otherwise
#' @param workspace root folder to create usm(s) folder(s) in
#'
#' @return The path of the created temporary workspace.
#'
#' @noRd
local_fake_txt_workspace <- function(
  envir = parent.frame(),
  usm = NULL,
  overwrite = FALSE,
  workspace = NULL,
  add_usm_file = TRUE
) {
  if (is.null(workspace)) {
    workspace <- tempfile("stics_usms_folders_root_")
    dir.create(workspace, recursive = TRUE)
  }

  # no usms subdirs
  # if (is.null(usm)) {
  #   return(invisible())
  # }

  # dirs path
  if (!is.null(usm)) {
    dir_path <- file.path(workspace, usm)
  } else {
    dir_path <- workspace
  }

  # adding usms dirs according to a usms names vector
  invisible(lapply(dir_path, function(x) {
    if (dir.exists(x) && overwrite) {
      unlink(x, recursive = TRUE)
    }
    suppressWarnings(dir.create(x, recursive = TRUE))
  }))

  # add usm file
  if (add_usm_file) {
    files_path <- file.path(dir_path, "new_travail.usm")
    invisible(lapply(files_path, function(x) file.create(x)))
  }

  # Remove the directory as soon as the calling block is left
  cleanup <- substitute(
    unlink(dir, recursive = TRUE),
    list(dir = workspace)
  )

  cleanup <- substitute(unlink(dir, recursive = TRUE), list(dir = workspace))
  do.call(on.exit, list(cleanup, add = TRUE), envir = envir)

  workspace
}
