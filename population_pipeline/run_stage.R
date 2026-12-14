repo <- normalizePath(".", winslash = "/", mustWork = TRUE)
request <- jsonlite::fromJSON(Sys.getenv("POPULATION_PIPELINE_REQUEST"), simplifyVector = FALSE)
if (length(request$settings)) {
  # Configured R vectors remain vectors even for a single JSON element.
  request$settings <- jsonlite::fromJSON(Sys.getenv("POPULATION_PIPELINE_REQUEST"))$settings
}
runtime <- new.env(parent = globalenv())
sys.source(file.path(repo, "population_pipeline", "runtime.R"), envir = runtime)
runtime$population_run_stage(repo, request$municipality, request$stage, globalenv(), request)
