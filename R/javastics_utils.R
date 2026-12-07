#' @title Get JavaSTICS command line strings
#'
#' @description From a JavaSTICS path, constructing command lines for
#' files generation from XML and/or running simulation through
#' a system2 command execution
#'
#' @param javastics JavaSTICS installation root folder
#' @param java_cmd Name or path of the java virtual machine executable
#' (optional)
#' @param type keywords for filtering in the returned list what kind of command
#' to be generated (default both: "generate" and "run")
#' @param workspace A JavaSTICS workspace path (optional)
#' @param verbose Logical value (optional), TRUE to display run information,
#' FALSE otherwise (default)
#'
#' @details According to a JavaSTICS version (i.e. javastics path content) and
#' the OS type, the function builds command line strings used from system2
#' calls. Commands may be filtered using type argument.
#'
#' @return A named list with fields : command (java command/path), cmd_generate
#' and/or cmd_run that are to be used as args in the system2 function call.
#'
#' @examples
#' \dontrun{
#' get_javastics_cmd(
#'   javastics = "/path/to/JavaSTICS/folder", ,
#'   workspace = "path/to/workspace"
#' )
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
get_javastics_cmd <- function(
  javastics,
  java_cmd = "java",
  type = c("generate", "run"),
  workspace = NULL,
  verbose = TRUE
) {
  # detecting JavaSTICS command exe name from javastics path
  javastics_cmd <- file.path(javastics, "JavaSticsCmd.exe")
  cmd <- check_javastics_cmd(
    javastics_cmd = javastics_cmd,
    java_cmd = java_cmd,
    verbose = TRUE
  )
  javastics_cmd <- cmd$javastics_cmd
  verbose_cmd <- cmd$verbose_cmd

  # Base command string, without workspace
  if (!is_windows()) {
    command <- java_cmd
    generate <- paste0("-jar ", javastics_cmd, verbose_cmd, " --generate-txt")
    run <- paste0("-jar ", javastics_cmd, verbose_cmd, " --run")
  } else {
    command <- javastics_cmd
    generate <- paste0(verbose_cmd, " --generate-txt")
    run <- paste0(verbose_cmd, " --run")
  }

  # adding workspace name if provided
  if (!is.null(workspace)) {
    workspace <- paste0('"', workspace, '"')
    generate <- paste(generate, workspace)
    run <- paste(run, workspace)
  }

  # All strings in a named list
  # content returned conditionally to type content
  list(
    command = command,
    cmd_generate = generate,
    cmd_run = run
  )[c("command", paste("cmd", type, sep = "_"))]
}

#' @title Checking if the java virtual machine is compatible with the given
#' JavaSTICS command executable, and command line options
#'
#' @description For Unix like systems, the system java virtual machine is
#' detected and consistency for JavaSTICS executable used is checked.
#' Command line verbosity option is detected for JavaSTICS command line for all
#' systems.
#'
#' @param javastics_cmd path to JavaSTICS command line executable
#' @param java_cmd Name or path of the java virtual machine executable
#'
#' @details Errors are raised if the JavaSTICS executable cannot be run with the
#' given java virtual machine for unix like systems.
#'
#' @return A named list with the JavaSTICS command line path,
#' the java path and the verbose string option (according to JavaSTICS command
#'  line version, and the "verbose" argument value)
#'
#' @examples
#' \dontrun{
#' check_javastics_cmd(javastics_cmd = "/path/to/JavaSticsCmd.exe")
#' check_javastics_cmd(
#'   javastics_cmd = "/path/to/JavaSticsCmd.exe",
#'   java_cmd = "/path/to/java"
#' )
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
check_javastics_cmd <- function(
  javastics_cmd = "JavaSticsCmd.exe",
  java_cmd = "java",
  verbose = TRUE
) {
  if (is_windows()) {
    help_test <- system2(
      javastics_cmd,
      c("--help"),
      stdout = TRUE,
      stderr = TRUE
    )
  } else {
    help_test <- system2(
      java_cmd,
      c("-jar", javastics_cmd, "--help"),
      stdout = TRUE,
      stderr = TRUE
    )
  }

  # detecting invalid option for given JavaSTICS command line
  help_status <- !length(
    grep(
      pattern = "Invalid option entered",
      help_test
    )
  ) >
    0

  if (!is_windows()) {
    ver <- get_java_version(java_cmd = java_cmd)

    status <- attr(help_test, "status")

    if (!is.null(status) && status > 0) {
      stop(
        "The given or default java version ",
        ver,
        " is not usable with that version of",
        " JavaSTICS, use at least java version 11 !"
      )
    }

    if (
      is.null(status) &&
        !help_status &&
        ver > 1.8
    ) {
      stop(
        "The given or default java version ",
        ver,
        " is not usable with that version of",
        " JavaSTICS, use at most java version 1.8 !"
      )
    }
  }

  verbose_cmd <- ""
  if (help_status && verbose) verbose_cmd <- " --verbose"

  list(
    javastics_cmd = javastics_cmd,
    java_cmd = java_cmd,
    verbose_cmd = verbose_cmd
  )
}


#' @title Getting the java virtual machine version
#'
#' @description For Unix like systems, the system java virtual machine needs to
#' be detected for compatibility checking
#'
#' @param java_cmd Name or path of the java virtual machine executable
#'
#' @return A numerical version, with a string version as "version" attribute
#'
#' @examples
#' \dontrun{
#' get_java_version(java_cmd = "java")
#' get_java_version(java_cmd = "/path/to/java")
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
get_java_version <- function(java_cmd = "java") {
  # java_cmd must contain a java executable path, if not known in the system
  # environment
  if (!is_windows()) {
    java_path <- system2("which", java_cmd, stdout = TRUE, stderr = TRUE)
  } else {
    # for Windows: splitting command if java_cmd is a full path
    if (basename(java_cmd) != java_cmd) {
      java_cmd <- c("/R", dirname(java_cmd), basename(java_cmd))
    }

    java_path <- system2("where", java_cmd, stdout = TRUE, stderr = TRUE)
  }

  if (!length(java_path)) {
    stop(paste(java_cmd, "not found !"))
  }

  # Getting version string
  java_version <- system2(java_cmd, "-version", stdout = TRUE, stderr = TRUE)

  version_str <- gsub("[\"a-z\ ]", x = java_version[1], replacement = "")

  version_num <- as.numeric(substr(1, 3, x = version_str))

  attr(x = version_num, which = "version") <- version_str

  return(version_num)
}


#' Getting JavaSTICS path from javastics_path environment variable
#'
#' @return Path of the JavaSTICS root directory if javastics_path
#' environment variable exists
#'
#' @keywords internal
#'
#' @noRd
#'
# @examples
get_javastics_path <- function() {
  attr(exists_javastics_path(), "path")
}


#' Set JavaSTICS path in `javastics_path` environment variable
#'
#' @param javastics_path Absolute path of the root directory of JavaSTICS
#' @param write boolean, TRUE if `javastics_path` has to be written in
#' a `.Renviron` file, FALSE otherwise
#'
#' @return None
#'
#' @keywords internal
#'
#' @noRd
#'
# @examples
set_javastics_path <- function(javastics_path, write = FALSE) {
  if (!dir.exists(javastics_path)) {
    stop(javastics_path, ": is not an existing path, aborting !")
  }

  Sys.setenv(javastics_path = javastics_path)

  if (write) write_javastics_path(javastics_path)
}


#' Evaluates if a `javastics_path` environment variable exists
#'
#' @return boolean, TRUE if the variable exists, FALSE otherwise.
#' A `path` attribute is added to the object `path` containing
#' the variable content.
#'
#' @keywords internal
#'
#' @noRd
#'
# @examples
exists_javastics_path <- function() {
  path <- Sys.getenv("javastics_path")

  path_exists <- TRUE

  if (path == "") path_exists <- FALSE

  attr(path_exists, "path") <- path

  return(path_exists)
}

#' @title Checking JavaSTICS directory content
#'
#' @description Checking if directory exists and if it contains JavaSTICS jar
#' files
#' @details Rising an exception for each checking step !
#' @param javastics JavaSTICS installation root folder
#'
#' @return None
#'
#' @examples
#' \dontrun{
#' check_javastics_path("/path/to/JavaSTICS/folder")
#' }
#'
#'
#'
#' @keywords internal
#'
#'
#' @noRd
#'
check_javastics_path <- function(javastics) {
  if (!file.exists(javastics)) {
    stop("The JavaSTICS folder doesn't exist : ", javastics)
  }

  # checking if it's a JavaSTICS root directory
  if (
    !file.exists(file.path(javastics, "JavaStics.exe")) &&
      !file.exists(file.path(javastics, "JavaStics.jar"))
  ) {
    stop("This directory is not a JavaSTICS one: ", javastics)
  }
}


#' Write the `javastics_path` variable in a `.Renviron` file, or replace its
#' content if it already exists.
#'
#' @param javastics_path Absolute path of the root directory of JavaSTICS
#'
#' @return None
#'
#' @keywords internal
#'
#' @noRd
#'
# @examples

write_javastics_path <- function(javastics_path) {
  renviron_path <- file.path(path.expand("~"), ".Renviron")
  env_string <- paste0('javastics_path="', javastics_path, '"')

  if (file.exists(renviron_path)) {
    content <- readLines(renviron_path)
    idx <- grep(
      pattern = "^javastics_path",
      x = content
    )
    content[idx] <- env_string
  } else {
    content <- env_string
  }

  invisible(writeLines(text = content, con = renviron_path))
}

#' @title Getting current workspace in JavaSTICS preferences configuration
#'
#' @description Getting current JavaSTICS working directory,
#' if not any setting to `example` directory
#'
#' @param javastics JavaSTICS installation root folder
#'
#' @return Current JavaSTICS workspace
#'
#' @examples
#' \dontrun{
#' get_javastics_workspace("/path/to/JavaSTICS/folder")
#' }
#'
#' @keywords internal
#'
#' @noRd
#'

get_javastics_workspace <- function(javastics) {
  # checking javastics path
  check_javastics_path(javastics)

  # if no preference have been set yet
  if (!exists_javastics_pref(javastics)) {
    init_javastics_pref(javastics)
  }

  xml_path <- file.path(javastics, "config", "preferences.xml")

  xml_pref <- get_xml_doc(xml_path)
  current_wd <- get_doc_values(
    xml_pref,
    '//entry[@key="workingDirectory.current"]'
  )

  if (base::is.null(current_wd)) {
    stop(
      "JavaSTICS working directory hasn't been set ",
      "(use set_java_wd to do so)!"
    )
  }

  delete_doc(xml_pref)

  return(current_wd)
}

#' @title Setting JavaSTICS workspace
#'
#' @description Setting a new JavaSTICS working directory, a relative directory
#' to JavaSTICS path or an absolute one
#'
#' @details Checking if the directory is a JavaSTICS workspace
#' (any usms.xml file), and if it's already registered
#' @details before setting new one
#' @param javastics JavaSTICS installation root folder
#' @param workspace JavaSTICS working directory
#' (absolute,relative to javastics path)
#'
#' @return None
#'
#' @examples
#' \dontrun{
#' set_javastics_workspace("/path/to/JavaSTICS/folder", "my_wd")
#' set_javastics_workspace("/path/to/JavaSTICS/folder", "/path/to/my_wd")
#' }
#'
#' @keywords internal
#'
#' @noRd
#' @importFrom XML xmlParseString
#'

set_javastics_workspace <- function(javastics, workspace) {
  # checking javastics path
  check_javastics_path(javastics)

  # if no preference have been set yet
  if (!exists_javastics_pref(javastics)) {
    init_javastics_pref(javastics)
  }

  xml_path <- file.path(javastics, "config", "preferences.xml")

  xml_pref <- get_xml_doc(xml_path)

  # checking if workspace is a relative to javaStics path or
  # an absolute one exists
  if (dirname(workspace) == ".") {
    workspace <- file.path(javastics, workspace)
  }

  # checking if exists if it is a workspace a
  ws <- check_javastics_workspace(javastics, workspace)
  if (base::is.null(ws)) {
    delete_doc(xml_pref)
    return()
  }

  # getting current registered wd
  current_wd <- get_doc_values(
    xml_pref,
    '//entry[@key="workingDirectory.current"]'
  )

  # entry doesn't exist, normally it could not occur because
  # we set pref file before, but using JavaSTICS interface first
  # doesn't fix a default workspace, so ...
  if (base::is.null(current_wd)) {
    n <- xmlParseString(
      paste0("<entry key=\"workingDirectory.current\">", workspace, "</entry>")
    )
    SticsRFiles:::add_nodes(xml_pref, n)
  } else {
    # if it's not different from the new one,
    if (
      current_wd == workspace ||
        (dirname(workspace) == javastics) &&
          basename(workspace) == current_wd
    ) {
      return()
    }

    # else, setting entry value
    set_doc_values(
      xml_pref,
      '//entry[@key="workingDirectory.current"]',
      workspace
    )
  }

  # writing file
  get_xml_doc(xml_pref)

  delete_doc(xml_pref)
}

#' @title Checking and getting JavaSTICS workspace path
#'
#' @description Looking in JavaSTICS for a workspace path in JavaSTICS
#' preferences or producing a full path to a workspace located in JavaSTICS root
#' directory or validating an external absolute path. And also checking if the
#' path is a valid JavaSTICS workspace
#'
#' @param javastics Path of JavaSTICS installation directory
#' @param workspace An absolute or relative path (to JavaSTICS path)
#' of a workspace (Optional)
#'
#' @return An absolute JavaSTICS workspace path
#'
#'
#' @keywords internal
#' @noRd

check_javastics_workspace <- function(javastics, workspace = NULL) {
  # Ensure that the user working directory is unchanged after
  # the function has run
  current_wd <- getwd()
  on.exit(setwd(current_wd), add = TRUE)

  setwd(javastics)

  ws <- NULL

  if (!base::is.null(workspace)) {
    if (dirname(workspace) == ".") {
      # relative path to javastics path
      ws <- file.path(javastics, workspace)
    } else {
      ws <- workspace
    }
  } else {
    tt <- try(ws <- get_javastics_workspace(javastics), silent = TRUE)
    if (inherits(tt, "try-error")) {
      warning(
        "No workspace directory has been set, use set_java_wd to do so,
              or \n give it as input of the function !"
      )
      return()
    }
  }

  if (base::is.null(ws) || !dir.exists(ws)) {
    warning(
      "The given directory does not exist or JavaSTICS working
                  directory is not set :\n",
      ws
    )
    return()
  }

  # checking if it's a workspace directory: searching usms.xml
  if (!file.exists(file.path(ws, "usms.xml"))) {
    warning("This directory is not a JavaSTICS workspace: ", ws)
    return()
  }
  return(ws)
}


#' Initialize JavaSTICS preferences file
#'
#' @description Initialize the JavaSTICS `preferences.xml` file.
#'
#' @param javastics JavaSTICS installation folder
#' @param overwrite Boolean. Overwrite the existing preference file ?
#'
#' @return `TRUE` if the file was created, `FALSE` otherwise.
#'
#' @examples
#' \dontrun{
#' init_javastics_pref("/path/to/JavaSTICS/folder")
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
init_javastics_pref <- function(javastics, overwrite = FALSE) {
  check_javastics_path(javastics)

  config_pref <- file.path(javastics, "config", "preferences.xml")

  if (file.exists(config_pref) && !overwrite) {
    cli::cli_alert_danger(
      paste0("Preference file already exists, try with {.code overwrite= TRUE}")
    )
    return(FALSE)
  }

  if (is_windows()) {
    pref_file <- "extdata/preferences/preferences_win.xml"
  } else if (is_unix()) {
    pref_file <- "extdata/preferences/preferences_lin.xml"
  } else if (is_mac()) {
    pref_file <- "extdata/preferences/preferences_mac.xml"
  } else {
    stop("Unable to recognize the operating system")
  }

  pref_copy <- file.copy(
    from = system.file(pref_file, package = "SticsOnR", mustWork = TRUE),
    to = normalizePath(config_pref, mustWork = FALSE, winslash = "/"),
    overwrite = overwrite
  )

  if (pref_copy) {
    cli::cli_alert_success("Preference file added in: {.val {config_pref}}")
    return(TRUE)
  } else {
    cli::cli_alert_danger(
      paste0(
        "Couldn't add a {.val preference.xml}",
        "file in the JavaSTICS installation. ",
        "Please run {.pkg Javastics} once to create it."
      )
    )
    return(FALSE)
  }
}

#' @title Evaluate if model preferences have been set
#'
#' @description Testing if preferences.xml file exist in JavaSTICS
#' installation folder
#'
#' @param javastics JavaSTICS installation folder
#'
#' @examples
#' \dontrun{
#' exists_pref <- exists_javastics_pref("/path/to/JavaSTICS/folder")
#' }
#'
#' @return logical value, TRUE if file exists, FALSE otherwise
#'
#' @keywords internal
#'
#' @noRd
#'
#'
exists_javastics_pref <- function(javastics) {
  # checking javastics path
  check_javastics_path(javastics)

  # Returning if file exists
  return(file.exists(file.path(javastics, "config", "preferences.xml")))
}

#' Getting a xml_document from an XML file
#'
#' @param file An xml file path
#'
#' @return a SticsRFiles xml_document object
#' @keywords internal
#'
#' @noRd
#'

get_xml_doc <- function(file) {
  suppressMessages(SticsRFiles:::xmldocument(file))
}


#' Getting value xml document
#'
#' @param xml_doc An xml document
#' @param xpath an xml path
#'
#' @return a node or attibute value
#' @keywords internal
#'
#' @noRd
#'
get_doc_values <- function(xml_doc, xpath) {
  suppressMessages(values <- SticsRFiles:::get_values(xml_doc, xpath))
  values
}

#' Setting value xml document
#'
#' @param xml_doc An xml document
#' @param xpath an xml path
#' @param value A value to set according to xpath
#'
#' @return a node or attibute value
#' @keywords internal
#'
#' @noRd
#'
set_doc_values <- function(xml_doc, xpath, value) {
  suppressMessages(invisible(SticsRFiles:::set_values(xml_doc, xpath, value)))
}

#' Deleting an xml document
#'
#' @param xml_doc An xml document
#'
#' @return None
#' @keywords internal
#'
#' @noRd
#'
delete_doc <- function(xml_doc) {
  suppressMessages(invisible((SticsRFiles:::delete(xml_doc)))
}

#' Deleting an xml document
#'
#' @param xml_doc An xml document
#' @param xml_path xml file path
#'
#' @return None
#' @keywords internal
#'
#' @noRd
#'
save_doc <- function(xml_doc, xml_path) {
  suppressMessages(invisible(SticsRFiles:::save_xml_doc(xml_doc, xml_path)))
}
