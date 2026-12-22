# 启动应用：Rscript scripts/run_app.R [port]
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args) >= 1) as.integer(args[1]) else 3838L
app_dir <- normalizePath(file.path(dirname(sub(
  "^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
message("启动外科临床研究统计工具：http://127.0.0.1:", port)
shiny::runApp(app_dir, host = "0.0.0.0", port = port, launch.browser = FALSE)
