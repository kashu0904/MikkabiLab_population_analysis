population_run_stage <- function(repo, municipality, stage_id, target, request = list()) {
  registry <- jsonlite::read_json(file.path(repo, "config", "population_pipeline.json"))
  municipality_config <- registry$municipalities[[municipality]]
  if (is.null(municipality_config)) stop("Unknown municipality: ", municipality, call. = FALSE)
  stage <- municipality_config$stages[[stage_id]]
  if (is.null(stage)) stage <- registry$shared_stages[[stage_id]]
  if (is.null(stage) && !is.null(municipality_config$projection)) stage <- registry$projection_stages[[stage_id]]
  if (is.null(stage)) stop("Unknown stage: ", stage_id, call. = FALSE)

  default_workspace <- if (is.null(stage$workspace)) municipality_config$workspace else stage$workspace
  workspace <- if (is.null(request$workspace)) file.path(repo, default_workspace) else request$workspace
  figure_namespace <- if (is.null(stage$figure_namespace)) municipality_config$name else stage$figure_namespace
  figures_root <- if (is.null(request$figures_root)) file.path(repo, "figures") else request$figures_root
  code <- file.path(repo, "population_pipeline")
  geography <- list(
    city = municipality_config$name, districts = character(), pre_wards = character(),
    post_wards = character(), ward_reorg = "0000-01"
  )
  if (!is.null(municipality_config$geography)) {
    config_env <- new.env(parent = baseenv())
    source(file.path(repo, municipality_config$geography), local = config_env, encoding = "UTF-8")
    geography <- utils::modifyList(geography, config_env$geography)
  }

  projection <- NULL
  if (!is.null(municipality_config$projection) && stage_id %in% names(registry$projection_stages)) {
    policy_env <- new.env(parent = baseenv())
    source(file.path(repo, municipality_config$projection), local = policy_env, encoding = "UTF-8")
    projection <- policy_env$projection
  }
  db_prefix <- municipality_config$db_prefix
  if (is.null(db_prefix)) db_prefix <- ""
  connections <- list()
  on.exit({
    for (connection in rev(connections)) {
      try({
        if (DBI::dbIsValid(connection)) DBI::dbDisconnect(connection, shutdown = TRUE)
      }, silent = TRUE)
    }
  }, add = TRUE)
  context <- list(
    track_connection = function(connection) {
      connections[[length(connections) + 1L]] <<- connection
      invisible(connection)
    },
    repo = repo, code = code, municipality = municipality, geography = geography, projection = projection,
    workspace = workspace, stage = stage_id, figure_code = file.path(repo, "人口統計共通処理", "人口実績", "plotting"),
    script = file.path(repo, stage$script),
    input = function(key, default = NULL) {
      value <- request$inputs[[key]]
      if (is.null(value)) default else value
    },
    db_name = function(suffix) paste0(db_prefix, "population", suffix, ".duckdb"),
    figure_path = function(...) file.path(figures_root, figure_namespace, ...),
    managed_run = length(request) > 0L
  )
  # Working folders from managed runs have a unique suffix. Existing direct
  # entry points retain their timestamp-based naming.
  context$run_id <- function(timestamp) {
    if (!context$managed_run) return(timestamp)
    paste0(timestamp, "_", Sys.getpid())
  }
  if (length(request$settings)) {
    for (key in names(request$settings)) {
      assign(key, request$settings[[key]], envir = target)
    }
  }
  if (isTRUE(stage$plot_preview) && !interactive()) {
    # Plot pane previews should not produce the default Rplots.pdf in a batch run.
    grDevices::pdf(file = NULL)
    preview_device <- grDevices::dev.cur()
    on.exit({
      if (preview_device %in% grDevices::dev.list()) grDevices::dev.off(preview_device)
    }, add = TRUE)
    message("画面で確認するには、RStudioからプレビュー用スクリプトを読み込んでください。")
  }
  assign(".population", context, envir = target)
  result <- source(context$script, local = target, encoding = "UTF-8", keep.source = TRUE)
  if (!is.null(request$record) && nzchar(request$record)) {
    run_dir <- get(stage$result, envir = target, inherits = FALSE)
    if (length(run_dir) != 1L || !dir.exists(run_dir)) {
      stop("Stage did not produce its expected run directory: ", stage_id, call. = FALSE)
    }
    writeLines(enc2utf8(normalizePath(run_dir, winslash = "/", mustWork = TRUE)), request$record, useBytes = TRUE)
  }
  invisible(result)
}
