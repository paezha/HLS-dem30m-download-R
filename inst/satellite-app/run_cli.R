# 多站点下载 —— 命令行版本（不打开界面，适合批量或远程运行）
#
# 用法：
#   Rscript run_cli.R --shp-list sites.txt --out D:/data [--tasks hls,dtm]
#
#   HLS 参数：[--start 2026-06-01] [--end 2026-10-31] [--buffer-m 30]
#             [--sensors L30,S30] [--workers 2] [--token-file token.txt]
#             [--only 20260705 20260712]
#   DTM 参数：[--dtm-buffer 60] [--dtm-res 30] [--dtm-crs EPSG:32617]
#             [--ot-key-file opentopography_key.txt] [--dtm-overwrite]
#   也可以用 --shp 直接给出一个或多个 .shp 路径，代替 --shp-list。

args <- commandArgs(trailingOnly = TRUE)
all_args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", all_args[grep("^--file=", all_args)])
here <- if (length(f)) dirname(normalizePath(f, winslash = "/")) else getwd()
source(file.path(here, "hls_sites_core.R"), encoding = "UTF-8")
source(file.path(here, "gedtm30_core.R"), encoding = "UTF-8")
options(hls.core_file = file.path(here, "hls_sites_core.R"))
user_data_dir <- tools::R_user_dir("dem30mDownloadR", "data")

opt <- list()
key <- NULL
for (a in args) {
  if (startsWith(a, "--")) {
    key <- substring(a, 3)
    opt[[key]] <- character()
  } else if (!is.null(key)) {
    opt[[key]] <- c(opt[[key]], a)
  }
}

if (any(args %in% c("--help", "-h"))) {
  cat(
    "Usage: Rscript run_cli.R --shp-list sites.txt --out D:/data ",
    "[--tasks hls,dtm] [--start YYYY-MM-DD --end YYYY-MM-DD]\n",
    "Credentials: EARTHDATA_TOKEN and OPENTOPOGRAPHY_API_KEY environment ",
    "variables, or files in ", user_data_dir, "\n",
    sep = ""
  )
  quit(status = 0)
}

usage <- function(msg) {
  cat(msg, "\n\nUsage: Rscript run_cli.R --shp-list sites.txt --out D:/data [--tasks hls,dtm] [--start YYYY-MM-DD --end YYYY-MM-DD]\n")
  quit(status = 2)
}

shp <- c(opt$shp, if (length(opt[["shp-list"]])) hls_read_list(opt[["shp-list"]][1]))
if (!length(shp)) usage("Give site vectors with --shp-list or --shp")
if (!length(opt$out)) usage("Give the output folder with --out")

tasks <- tolower(strsplit(opt$tasks[1] %||% "hls", ",")[[1]])
if (!all(tasks %in% c("hls", "dtm"))) usage("--tasks must be hls, dtm or hls,dtm")

failed <- 0

if ("dtm" %in% tasks) {
  crs <- opt[["dtm-crs"]][1]
  if (!is.null(crs) && grepl("^[0-9]+$", crs)) crs <- as.integer(crs)
  r <- tryCatch(dtm_run(
    shp_paths    = shp,
    out_dir      = opt$out[1],
    buffer_m     = as.numeric(opt[["dtm-buffer"]][1] %||% 60),
    resolution_m = as.numeric(opt[["dtm-res"]][1] %||% 30),
    target_crs   = crs,
    key_file     = opt[["ot-key-file"]][1] %||% file.path(user_data_dir, "opentopography_key.txt"),
    overwrite    = "dtm-overwrite" %in% names(opt)
  ), error = function(e) { hls_log("DTM ERROR:", conditionMessage(e)); list(failed = 1) })
  failed <- failed + r$failed
}

if ("hls" %in% tasks) {
  start_date <- opt$start[1] %||% as.character(Sys.Date() - 90)
  end_date <- opt$end[1] %||% as.character(Sys.Date())
  r <- tryCatch(hls_run(
    shp_paths  = shp,
    out_dir    = opt$out[1],
    start      = start_date,
    end        = end_date,
    buffer_m   = as.numeric(opt[["buffer-m"]][1] %||% 30),
    sensors    = toupper(strsplit(opt$sensors[1] %||% "L30,S30", ",")[[1]]),
    token_file = opt[["token-file"]][1] %||% file.path(user_data_dir, "earthdata_token.txt"),
    workers    = as.integer(opt$workers[1] %||% 2),
    only       = opt$only
  ), error = function(e) { hls_log("HLS ERROR:", conditionMessage(e)); list(failed = 1) })
  failed <- failed + r$failed
}

if (failed > 0) quit(status = 1)
