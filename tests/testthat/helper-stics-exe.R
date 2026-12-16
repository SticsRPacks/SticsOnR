#' Create a fake stics executable
#'
#' A shell script printing a Stics-like version line, used in place of the
#' model executable (POSIX systems only).
#'
#' @param name File name of the executable.
#' @param version_line Line printed by the fake executable.
#' @param dir Directory the file is created in.
#' @param envir Environment the file life cycle is bound to.
#'
#' @return The path of the created file.
#'
#' @noRd
local_fake_stics_exe <- function(
  dir,
  name = "stics_test",
  version_line = " stics_v10.4.1_2025-07-30",
  add_version_line = TRUE,
  envir = parent.frame()
) {
  exe_path <- file.path(dir, name)

  # if (file.exists(exe_path)) {
  #   return(exe_path)
  # }

  if (!add_version_line) version_line <- ""

  exe <- get_fake_stics_exe_script(
    version_line = version_line,
    exe_path = exe_path
  )

  # cleanup <- substitute(unlink(file), list(file = exe))
  # do.call(on.exit, list(cleanup, add = TRUE), envir = envir)

  exe
}

get_fake_stics_exe_script <- function(version_line, exe_path) {
  if (is_windows()) {
    exe_path <- paste0(exe_path, ".bat")
    if (file.exists(exe_path)) {
      unlink(exe_path, force = TRUE)
    }
    writeLines(
      c(
        "@echo off",
        "set version=%~1",
        "",
        "if [%1]==[] exit /b",
        paste0(
          "if \"%version%\"==\"--version\" ",
          "echo",
          version_line
        )
      ),
      exe_path
    )
  } else {
    if (file.exists(exe_path)) {
      unlink(exe_path, force = TRUE)
    }
    writeLines(
      c(
        "#!/bin/sh",
        "if [ $#  = 0 ]; then exit 0; fi",
        paste0(
          "if  [ \"$1\" = \"--version\" ]; then echo \"",
          version_line,
          "\"; fi"
        )
      ),
      exe_path
    )
    Sys.chmod(exe_path, mode = "0755")
  }
  exe_path
}
