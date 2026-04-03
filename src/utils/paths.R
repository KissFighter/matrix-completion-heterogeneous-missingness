mc_get_script_dir <- function() {
  frame_files <- unlist(lapply(sys.frames(), function(frame) {
    ofile <- frame$ofile
    if (is.null(ofile)) {
      return(character(0))
    }
    as.character(ofile)
  }), use.names = FALSE)
  frame_files <- frame_files[nzchar(frame_files)]
  if (length(frame_files) > 0) {
    return(dirname(normalizePath(tail(frame_files, 1), mustWork = FALSE)))
  }

  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_path <- sub(file_arg, "", args[grepl(file_arg, args)])

  if (length(file_path) > 0L && nzchar(file_path[1L])) {
    return(dirname(normalizePath(file_path[1L], mustWork = FALSE)))
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    context_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(context_path)) {
      return(dirname(normalizePath(context_path, mustWork = FALSE)))
    }
  }

  normalizePath(getwd(), mustWork = FALSE)
}

mc_find_project_root <- function(start_dir = mc_get_script_dir()) {
  current <- normalizePath(start_dir, mustWork = FALSE)

  repeat {
    has_markers <-
      file.exists(file.path(current, "README.md")) &&
      dir.exists(file.path(current, "src")) &&
      dir.exists(file.path(current, "results"))

    if (has_markers) {
      return(current)
    }

    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Cannot locate project root from: ", start_dir)
    }

    current <- parent
  }
}

mc_path <- function(..., root_dir = mc_find_project_root()) {
  file.path(root_dir, ...)
}
