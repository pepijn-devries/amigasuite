#' TODO
#' 
#' TODO
#' @param path TODO
#' @param file_type TODO
#' @param ... TODO
#' @returns TODO
#' @export
read_amiga_raw <- function(path, file_type, ...) {
  raw_data <- readBin(path, what = "raw", n = file.info(path)$size)
  rules <- .format_lib[.format_lib$file_type == file_type, , drop = FALSE]
  if (nrow(rules) == 0L) stop("Unknown file_type: ", file_type)
  
  attr(raw_data, "chunk_map") <- cpp_map_file(raw_data, file_type, rules)
  attr(raw_data, "file_type") <- file_type
  class(raw_data) <- c(paste0("amiga_", file_type), "amiga_raw")
  raw_data
}