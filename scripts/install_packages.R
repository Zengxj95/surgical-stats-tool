# 安装运行所需 R 包（核心依赖）
# 用法：Rscript scripts/install_packages.R
repos <- c(CRAN = "https://cloud.r-project.org")
core <- c("shiny", "shinydashboard", "bslib", "readxl", "writexl",
          "ggplot2", "survival", "base64enc")
optional <- c("MatchIt", "WeightIt", "cobalt", "tableone", "gtsummary",
              "survminer", "rmarkdown", "officer", "flextable", "gridExtra", "mice",
              "testthat")
install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    message("安装：", paste(missing, collapse = ", "))
    install.packages(missing, repos = repos)
  } else {
    message("已齐全：", paste(pkgs, collapse = ", "))
  }
}
install_if_missing(core)
# 可选包失败不阻断核心功能（Word 报告、多重插补、交叉验证用）
tryCatch(install_if_missing(optional),
         error = function(e) message("可选包安装未完成（不影响核心功能）：",
                                     conditionMessage(e)))
message("完成。启动：Rscript scripts/run_app.R")
