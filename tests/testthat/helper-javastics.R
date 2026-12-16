# Helpers used to test the JavaStics executables management functions
# without any JavaStics installation.

#' Create a fake JavaStics installation directory
#'
#' Creates the `bin` and `config` sub-directories and a minimal
#' `preferences.xml` file holding two stics executables, as JavaStics does.
#' `SticsRFiles:::check_java_path()` is mocked so that the directory is
#' accepted as a JavaStics installation.
#'
#' @param current Identifier of the executable used by JavaStics.
#' @param envir Environment the mocks and directory life cycle is bound to.
#'
#' @return The path of the created directory.
#'
#' @noRd
local_fake_javastics_dir <- function(
  current = "modulostics",
  add_javastics_exe = TRUE,
  add_stics_exe = FALSE,
  stics_exe = "fake_exe",
  envir = parent.frame()
) {
  javastics <- tempfile("fake_javastics_")
  dir.create(file.path(javastics, "bin"), recursive = TRUE)
  dir.create(file.path(javastics, "config"), recursive = TRUE)

  # NB: no DOCTYPE here, to avoid any external DTD fetch while parsing
  writeLines(
    c(
      "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"no\"?>",
      "<properties>",
      "<comment>Javastics user preferences</comment>",
      "<entry key=\"workingDirectory.current\">example</entry>",
      paste0("<entry key=\"model.last\">", current, "</entry>"),
      paste0(
        "<entry key=\"model.list\">{modulostics\tstics_modulo},",
        "{stics_custom_test\tstics_custom},</entry>"
      ),
      "</properties>"
    ),
    file.path(javastics, "config", "preferences.xml")
  )

  # The fake directory is not a real JavaStics installation
  # testthat::local_mocked_bindings(
  #   check_java_path = function(...) TRUE,
  #   .package = "SticsRFiles",
  #   .env = envir
  # )



  if (add_javastics_exe) {
    local_fake_javastics_exe(dir = javastics)
  }

  if (add_stics_exe) {
    local_fake_stics_exe(dir = javastics, name = stics_exe)
  }

  # cleanup <- substitute(unlink(dir, recursive = TRUE), list(dir = javastics))
  # do.call(on.exit, list(cleanup, add = TRUE), envir = envir)

  javastics
}

#' Create a fake JavaStics executable
#'
#' A JavaStics
#' @param name File name of the executable.
#' @param dir Directory the file is created in.
#' @param envir Environment the file life cycle is bound to.
#'
#' @return The path of the created file.
#'
#' @noRd
local_fake_javastics_exe <- function(
  name = "JavaStics.exe",
  dir,
  envir = parent.frame()
) {
  exe <- file.path(dir, name)

  if (file.exists(exe)) {
    return(exe)
  }

  writeLines(c("#!/bin/sh", "echo test"), exe)
  Sys.chmod(exe, mode = "0755")

  # cleanup <- substitute(unlink(file), list(file = exe))
  # do.call(on.exit, list(cleanup, add = TRUE), envir = envir)

  exe
}


#' Read the identifier of the executable currently used in a preferences file
#'
#' @param javastics Path of the (fake) JavaStics installation.
#'
#' @return The `model.last` entry value, as a character string.
#'
#' @noRd
read_current_stics_name <- function(javastics) {
  pref <- readLines(file.path(javastics, "config", "preferences.xml"))
  line <- grep("model.last", pref, value = TRUE)
  sub(".*<entry key=\"model.last\">(.*)</entry>.*", "\\1", line)
}


# Helpers used to test run_javastics() without any JavaStics installation.

#' Create a fake JavaStics command line executable
#'
#' The script echoes the arguments it receives, and optionally creates a
#' `modhistory.sti` file in the given workspace, as JavaStics does.
#'
#' @param history_dir Directory the history file must be created in, or `NULL`
#' for no history file.
#' @param envir Environment the file life cycle is bound to.
#'
#' @return The path of the created script.
#'
#' @noRd
local_fake_javastics_cmd <- function(
  history_dir = NULL,
  envir = parent.frame()
) {
  script <- tempfile("fake_javastics_", fileext = ".sh")

  lines <- c("#!/bin/sh", "echo \"$@\"")
  if (!is.null(history_dir)) {
    lines <- c(lines, paste0("touch \"", history_dir, "/modhistory.sti\""))
  }

  writeLines(lines, script)
  Sys.chmod(script, mode = "0755")

  # cleanup <- substitute(unlink(file), list(file = script))
  # do.call(on.exit, list(cleanup, add = TRUE), envir = envir)

  script
}
