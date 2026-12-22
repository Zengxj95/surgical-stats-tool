# 测试时加载核心函数（不启动 Shiny）
root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
for (f in c("utils.R", "validation.R", "smd.R", "propensity.R",
            "outcomes.R", "survival_analysis.R", "template.R", "report.R",
            "publication.R")) {
  source(file.path(root, "R", f), encoding = "UTF-8")
}
