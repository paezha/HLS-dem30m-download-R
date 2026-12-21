# 检查依赖并启动图形界面
# 用法：Rscript run_app.R    （或双击「启动界面.bat」）

pkgs <- c("shiny", "bslib", "leaflet", "sf", "terra", "httr2", "jsonlite", "callr", "openssl")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) {
  message("Installing missing R packages: ", paste(miss, collapse = ", "))
  install.packages(miss, repos = "https://cloud.r-project.org")
}

args <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args[grep("^--file=", args)])
app_dir <- if (length(f)) dirname(normalizePath(f, winslash = "/")) else getwd()

shiny::runApp(app_dir, launch.browser = TRUE, host = "127.0.0.1")
