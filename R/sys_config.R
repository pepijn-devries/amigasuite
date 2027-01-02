#' Create a New Amiga System Configuration
#'
#' Constructs a 232-byte Amiga Workbench `system-configuration` (`struct Preferences`)
#' object (`file_type = "system-configuration"`) initialised from the default
#' template bundled in `inst/example-files/`, optionally applying named field
#' updates in place.
#'
#' @param ... Optional named field values to update on the returned
#'   `system-configuration` object (for example, `BaudRate = "BAUD_19200"` or
#'   `LaceWB = "LACE"`).
#'
#' @return An `amiga_raw` object with `file_type = "system-configuration"`.
#' @seealso [read_amiga_raw()], [write_amiga_raw()]
#' @examples
#' cfg <- new_system_configuration(BaudRate = "BAUD_19200", LaceWB = "LACE")
#' print(cfg)
#' @export
new_system_configuration <- function(...) {
  tpl_path <- system.file("example-files", "system-configuration", package = "amigasuite")
  if (!nzchar(tpl_path) || !file.exists(tpl_path)) {
    stop("Default 'system-configuration' template file not found.", call. = FALSE)
  }
  cfg <- read_amiga_raw(tpl_path)
  edits <- list(...)
  if (length(edits) > 0L) {
    if (is.null(names(edits)) || any(!nzchar(names(edits)))) {
      stop("All arguments in `...` must be named fields.", call. = FALSE)
    }
    for (nm in names(edits)) {
      cfg[[nm]] <- edits[[nm]]
    }
  }
  cfg
}
