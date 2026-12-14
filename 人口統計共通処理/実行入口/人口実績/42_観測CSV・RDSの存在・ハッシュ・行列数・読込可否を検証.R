# Compatibility entry point. Implementation and settings live in population_pipeline/.
(function(target) {
  files <- unlist(lapply(rev(sys.frames()), function(frame) frame$ofile), use.names = FALSE)
  args <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  paths <- c(files, args)
  repo <- if (length(paths)) normalizePath(file.path(dirname(paths[1L]), "..", "..", ".."),
                                            winslash = "/", mustWork = FALSE) else getwd()
  marker <- file.path("population_pipeline", "runtime.R")
  if (!file.exists(file.path(repo, marker))) {
    repo <- getwd()
    while (!file.exists(file.path(repo, marker)) && dirname(repo) != repo) repo <- dirname(repo)
  }
  if (!file.exists(file.path(repo, marker))) stop("Cannot locate population_pipeline from this entry point.")
  runtime <- new.env(parent = globalenv())
  sys.source(file.path(repo, marker), envir = runtime)
  runtime$population_run_stage(repo, getOption("population.municipality", "hamamatsu"), "42-validate", target)
})(environment())
