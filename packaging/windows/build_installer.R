# 在 Windows 上把本工具打包成安装程序 .exe（RInno + Inno Setup）
# 前置（只需装一次，在 RStudio Console 运行）：
#   install.packages("RInno")
#   RInno::install_inno()   # 下载安装 Inno Setup
# 然后在本仓库根目录运行：
#   source("packaging/windows/build_installer.R")
# 产物：packaging/windows/stage/RInno_installer/外科临床研究统计工具_setup.exe
# 安装后桌面/开始菜单有快捷方式，双击即在本地启动（数据不出本机）。
# 注意：include_R = TRUE 会把 R 一并打包，安装包约 300–500 MB；
# 未签名 exe 首次运行会被 Windows SmartScreen 拦截，点「更多信息 → 仍要运行」。

if (.Platform$OS.type != "windows") {
  stop("exe 打包只能在 Windows 上运行（RInno + Inno Setup）。")
}
if (!requireNamespace("RInno", quietly = TRUE)) {
  stop("请先 install.packages('RInno') 并运行 RInno::install_inno()")
}

root <- normalizePath(".")
if (!file.exists(file.path(root, "app.R"))) {
  stop("请在仓库根目录运行本脚本（当前目录需有 app.R）。")
}

# 1. 把应用文件复制到干净的 staging 目录，避免 RInno 生成文件污染仓库
stage <- file.path(root, "packaging", "windows", "stage")
if (dir.exists(stage)) unlink(stage, recursive = TRUE)
dir.create(stage, recursive = TRUE, showWarnings = FALSE)
for (item in c("app.R", "R", "data", "templates", "LICENSE")) {
  src <- file.path(root, item)
  if (file.exists(src)) {
    file.copy(src, stage, recursive = TRUE)
  }
}

# 2. 生成安装框架：打包 R 本体 + 全部依赖包（Windows 二进制）
RInno::create_app(
  app_name = "外科临床研究统计工具",
  app_dir = stage,
  pkgs = c("shiny", "shinydashboard", "readxl", "writexl", "ggplot2",
           "survival", "base64enc", "officer", "flextable", "gridExtra"),
  include_R = TRUE,
  user_browser = "chrome"
)

# 3. 编译 Inno Setup 脚本，生成 setup.exe
RInno::compile_iss()

out_dir <- file.path(stage, "RInno_installer")
exe <- list.files(out_dir, pattern = "\\.exe$", full.names = TRUE)
if (length(exe)) {
  message("打包完成：", exe[1],
          "（", round(file.info(exe[1])$size / 1024^2), " MB）")
  message("可把该 exe 上传到 GitHub Release 作为附件分发。")
} else {
  warning("未在 ", out_dir, " 找到 exe，请查看上方 Inno Setup 编译日志。")
}
