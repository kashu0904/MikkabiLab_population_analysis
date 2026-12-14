# 互換入口。実装は population_pipeline/ 配下にあります。
(function(target) {
  files <- unlist(lapply(rev(sys.frames()), function(frame) frame$ofile), use.names = FALSE)
  args <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  paths <- c(files, args)
  root <- if (length(paths)) dirname(normalizePath(paths[1L], winslash = "/", mustWork = FALSE)) else getwd()
  marker <- file.path("population_pipeline", "runtime.R")
  while (!file.exists(file.path(root, marker)) && dirname(root) != root) root <- dirname(root)
  if (!file.exists(file.path(root, marker))) stop("Cannot locate population_pipeline from this entry point.")
  result <- source(file.path(root, "自治体別人口/浜松市/人口実績/one_off/legacy_excel/三ヶ日地区と各大字の年齢別人口推移を統合Excelから作図.R"), encoding = "UTF-8", local = target)
  if (result$visible) result$value else invisible(result$value)
})(environment())
