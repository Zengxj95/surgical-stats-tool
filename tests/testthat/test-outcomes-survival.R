test_that("计数与计量结局分别输出效应量、CI 与 p 值", {
  df <- generate_example_data(n = 300, seed = 20261222)
  res <- analyze_outcomes(
    df, "group",
    c(complication = "categorical", hospital_stay = "continuous"),
    cohort = "original"
  )
  expect_equal(nrow(res), 2)
  expect_true(all(res$cohort == "原始队列"))
  expect_true(all(res$p_value >= 0 & res$p_value <= 1))
  expect_true(all(res$ci_low <= res$effect & res$effect <= res$ci_high))
})

test_that("稀有事件自动改用 Fisher 精确检验", {
  set.seed(1)
  df <- data.frame(group = rep(0:1, each = 50),
                   rare = c(rep(0, 49), 1, rep(0, 47), rep(1, 3)))
  res <- analyze_outcomes(df, "group", c(rare = "categorical"))
  expect_match(res$test, "Fisher")
})

test_that("KM/Cox 输出 log-rank、HR 与 PH 检验", {
  skip_if_not_installed("survival")
  df <- generate_example_data(n = 300, seed = 20261222)
  sv <- km_cox_analysis(df, "group", "event", "time_months", cohort = "original")
  expect_true(is.finite(sv$logrank$p_value))
  expect_true(all(sv$cox_table$HR > 0))
  expect_equal(nrow(sv$median_table), 2)
  expect_true(!is.null(sv$ph_table))
})

test_that("端到端：示例数据 -> IPTW -> 结局 -> 生存 -> HTML 报告", {
  skip_if_not_installed("survival")
  df <- generate_example_data(n = 300, seed = 20261222)
  ps <- run_propensity(df, "group", default_baseline_vars(),
                       default_categorical_vars(), method = "iptw")
  outcomes <- analyze_outcomes(
    ps$data, "group",
    c(complication = "categorical", hospital_stay = "continuous"),
    weights = ps$data$.weights, cohort = "iptw"
  )
  expect_true(all(outcomes$cohort == "IPTW 加权队列"))
  sv <- km_cox_analysis(ps$data, "group", "event", "time_months",
                        weights = ps$data$.weights, cohort = "iptw")
  expect_true(is.na(sv$logrank$p_value))  # 加权队列不报普通 log-rank
  report_file <- tempfile(fileext = ".html")
  generate_html_report(
    list(data_summary = "合成示例", params = ps$params, smd = ps$smd,
         outcomes = outcomes, survival = sv, warnings = ps$warnings,
         seed = 20261222),
    report_file
  )
  html <- paste(readLines(report_file, warn = FALSE), collapse = "\n")
  expect_match(html, "协变量平衡")
  expect_match(html, "不替代统计师")
})

test_that("模板字典包含 ID/分组/事件/时间且示例数据可复现", {
  dict <- clinical_dictionary()
  expect_true(all(c("patient_id", "group", "event", "time_months") %in% dict$field))
  a <- generate_example_data(n = 50, seed = 1)
  b <- generate_example_data(n = 50, seed = 1)
  expect_identical(a, b)
  expect_true(all(a$event %in% c(0, 1)))
  expect_true(all(a$time_months > 0))
})

test_that("Fisher OR 方向为干预组 vs 对照组", {
  # 对照组事件率 1/50，干预组 10/50，OR 应 > 1
  df <- data.frame(group = rep(0:1, each = 50),
                   y = c(rep(0, 49), 1, rep(0, 40), rep(1, 10)))
  res <- analyze_outcomes(df, "group", c(y = "categorical"))
  expect_gt(res$effect, 1)
  expect_lt(res$ci_low, res$effect)
})

test_that("默认变量识别兼容 Age/Sex/BMI 编码型命名", {
  expect_true(all(c("Age", "Sex", "BMI", "Child_Pugh", "MVI") %in%
                    default_baseline_vars()))
  expect_true("BMI" %in% default_categorical_vars())
  expect_true("Complication" %in% default_outcome_vars())
})
