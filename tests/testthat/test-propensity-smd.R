test_that("SMD 计算与手工公式一致", {
  x <- c(1, 2, 3, 4, 5, 6)
  treat <- c(0, 0, 0, 1, 1, 1)
  expected <- (mean(x[treat == 1]) - mean(x[treat == 0])) /
    sqrt((var(x[treat == 1]) + var(x[treat == 0])) / 2)
  expect_equal(smd_numeric(x, treat), expected)
})

test_that("合成数据 PSM 后平衡改善且样本量正确", {
  df <- generate_example_data(n = 300, seed = 20261222)
  res <- run_propensity(df, "group", default_baseline_vars(),
                        default_categorical_vars(), method = "psm",
                        ratio = 1, caliper = 0.2, seed = 20261222)
  expect_equal(res$diagnostics$n_treated_after, res$diagnostics$n_control_after)
  expect_lt(mean(res$smd$abs_smd_after, na.rm = TRUE),
            mean(res$smd$abs_smd_before, na.rm = TRUE))
  expect_true(all(c("smd_before", "smd_after") %in% names(res$smd)))
})

test_that("IPTW ATE 稳定化权重均值约等于 1，ATT 干预组权重为 1", {
  df <- generate_example_data(n = 300, seed = 20261222)
  ate <- run_propensity(df, "group", default_baseline_vars(),
                        default_categorical_vars(), method = "iptw",
                        estimand = "ATE", stabilized = TRUE)
  expect_equal(mean(ate$data$.weights), 1, tolerance = 0.05)
  att <- run_propensity(df, "group", default_baseline_vars(),
                        default_categorical_vars(), method = "iptw",
                        estimand = "ATT")
  expect_true(all(att$data$.weights[att$data$.treat01 == 1] == 1))
  expect_true(is.finite(att$diagnostics$ess_total))
})

test_that("同一随机种子 PSM 结果可复现", {
  df <- generate_example_data(n = 200, seed = 42)
  a <- run_propensity(df, "group", c("age", "cirrhosis"), "cirrhosis",
                      method = "psm", seed = 7)
  b <- run_propensity(df, "group", c("age", "cirrhosis"), "cirrhosis",
                      method = "psm", seed = 7)
  expect_identical(a$data$patient_id, b$data$patient_id)
})
