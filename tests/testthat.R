library(testthat)
# 从仓库根目录运行：Rscript tests/testthat.R
test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
