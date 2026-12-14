# 互換入口。実装は population_pipeline/jichikai/one_off/ にあります。
(function(target) {
  files <- unlist(lapply(rev(sys.frames()), function(frame) frame$ofile), use.names = FALSE)
  args <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  paths <- c(files, args)
  root <- if (length(paths)) normalizePath(file.path(dirname(paths[1L]), "..", ".."),
                                            winslash = "/", mustWork = FALSE) else getwd()
  marker <- file.path("population_pipeline", "runtime.R")
  if (!file.exists(file.path(root, marker))) {
    root <- getwd()
    while (!file.exists(file.path(root, marker)) && dirname(root) != root) root <- dirname(root)
  }
  if (!file.exists(file.path(root, marker))) stop("Cannot locate population_pipeline from this entry point.")
  runtime <- new.env(parent = globalenv())
  sys.source(file.path(root, marker), envir = runtime)
  result <- runtime$population_run_stage(root, "hamamatsu", "jichikai-mikkabi-six", target)
  if (result$visible) result$value else invisible(result$value)
})(environment())
