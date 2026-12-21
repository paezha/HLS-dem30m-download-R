#' Launch the satellite data downloader
#'
#' Starts the Shiny application for searching and downloading HLS imagery
#' and GEDTM30 terrain data. Settings are stored in the user's R data
#' directory, not in the installed package files.
#'
#' @param launch.browser Whether to open the application in a browser.
#' @param host Interface address. Defaults to localhost for local use.
#' @param port Optional TCP port.
#' @param ... Additional arguments passed to [shiny::runApp()].
#' @return The Shiny application server result, invisibly.
#' @export
run_satellite_app <- function(launch.browser = interactive(),
                              host = "127.0.0.1", port = NULL, ...) {
  app_dir <- system.file("satellite-app", package = "dem30mDownloadR")
  if (!nzchar(app_dir) || !file.exists(file.path(app_dir, "app.R"))) {
    stop("The satellite application files are missing from this installation.",
         call. = FALSE)
  }
  required <- c("shiny", "bslib", "leaflet", "callr", "later", "openssl")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      "Install the optional application dependencies first: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  shiny::runApp(
    appDir = app_dir,
    launch.browser = launch.browser,
    host = host,
    port = port,
    ...
  )
}

#' Run the satellite downloader from the command line
#'
#' Runs the bundled CLI. Credentials should be provided through environment
#' variables or key/token files; do not put credentials in the argument list.
#'
#' @param args Character vector of CLI arguments, such as
#'   `c("--shp-list", "sites.txt", "--out", "D:/data", "--tasks", "hls,dtm")`.
#' @return The process exit status, invisibly.
#' @export
run_satellite_cli <- function(args = character()) {
  if (!is.character(args) || anyNA(args)) {
    stop("args must be a character vector without missing values.", call. = FALSE)
  }
  cli_file <- system.file("satellite-app", "run_cli.R",
                          package = "dem30mDownloadR")
  if (!nzchar(cli_file) || !file.exists(cli_file)) {
    stop("The satellite command-line files are missing from this installation.",
         call. = FALSE)
  }
  if (!requireNamespace("openssl", quietly = TRUE)) {
    stop("Install the optional 'openssl' package before running the downloader.",
         call. = FALSE)
  }
  rscript <- if (.Platform$OS.type == "windows") {
    file.path(R.home("bin"), "Rscript.exe")
  } else {
    file.path(R.home("bin"), "Rscript")
  }
  status <- system2(rscript, args = c(shQuote(cli_file), shQuote(args)))
  if (!identical(as.integer(status), 0L)) {
    stop("Satellite download command failed with exit status ", status, ".",
         call. = FALSE)
  }
  invisible(status)
}
