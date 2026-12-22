test_that("英文标签映射与回退正确", {
  expect_equal(pub_label("age"), "Age (years)")
  expect_equal(pub_label("Child_Pugh"), "Child-Pugh class")
  expect_equal(pub_label("BMI", categorical = TRUE), "BMI category")
  expect_equal(pub_label("POD3_ALT"), "ALT on POD 3")
  expect_equal(pub_level_label("Sex", 1), "Male")
  expect_equal(pub_level_label("Sex", 2), "Female")
})

test_that("基线三线表：结构、SMD 列与分节行", {
  df <- generate_example_data(n = 300, seed = 20261222)
  ps <- run_propensity(df, "group", default_baseline_vars(),
                       default_categorical_vars(), method = "iptw")
  tb <- make_baseline_table(ps$data, "group", default_baseline_vars(),
                            default_categorical_vars(),
                            weights = ps$data$.weights, cohort = "iptw")
  expect_true(all(c("Characteristic", "SMD", "P value") %in% names(tb$table)))
  expect_true(any(grepl("Age", tb$table$Characteristic)))
  expect_true(any(grepl("Child-Pugh", tb$table$Characteristic)))
  expect_match(tb$title, "Table 1")
  expect_match(tb$footnote, "standardized mean difference")
  html <- three_line_html(tb$table, tb$title, tb$footnote, tb$section_rows)
  expect_match(html, "border-top:1.5pt")
  expect_match(html, "border-bottom:1.5pt")
})

test_that("手术结局三线表：分节、OR 与均值差格式", {
  df <- generate_example_data(n = 300, seed = 20261222)
  tb <- make_outcome_table(
    df, "group",
    c(operation_time = "continuous", blood_loss = "continuous",
      complication = "categorical", bile_leak = "categorical",
      hospital_stay = "continuous", tols = "categorical"),
    cohort = "original")
  expect_true(any(tb$table$Outcome == "Intraoperative outcomes"))
  expect_true(any(tb$table$Outcome == "Postoperative outcomes"))
  expect_true(any(tb$table$Outcome == "Recovery outcomes"))
  expect_true(any(grepl("^OR ", tb$table[["Effect estimate (95% CI)"]])))
  expect_true(any(grepl("diff\\.", tb$table[["Effect estimate (95% CI)"]])))
  expect_match(tb$title, "Table 2")
})

test_that("英文投稿图可生成并按预设保存", {
  skip_if_not_installed("ggplot2")
  df <- generate_example_data(n = 300, seed = 20261222)
  ps <- run_propensity(df, "group", default_baseline_vars(),
                       default_categorical_vars(), method = "psm",
                       seed = 20261222)
  love <- love_plot_en(ps$smd, method = "psm")
  expect_s3_class(love, "ggplot")
  f <- tempfile(fileext = ".png")
  save_publication_figure(love, f, format = "png", width_preset = "single")
  expect_true(file.exists(f) && file.info(f)$size > 0)

  outcomes <- analyze_outcomes(
    df, "group",
    c(complication = "categorical", bile_leak = "categorical"))
  forest <- forest_plot_en(outcomes)
  expect_s3_class(forest, "ggplot")
})

test_that("英文 KM 图与三线表 Word 导出", {
  skip_if_not_installed("survival")
  skip_if_not_installed("ggplot2")
  df <- generate_example_data(n = 300, seed = 20261222)
  sv <- km_cox_analysis(df, "group", "event", "time_months")
  km <- km_plot_en(sv, risk_table = FALSE)
  expect_s3_class(km, "ggplot")

  skip_if_not_installed("officer")
  skip_if_not_installed("flextable")
  tb1 <- make_baseline_table(df, "group", c("age", "sex", "cirrhosis"),
                             c("sex", "cirrhosis"))
  tb2 <- make_outcome_table(df, "group",
                            c(complication = "categorical",
                              hospital_stay = "continuous"))
  docx <- tempfile(fileext = ".docx")
  export_three_line_docx(list(tb1, tb2), docx)
  expect_true(file.exists(docx) && file.info(docx)$size > 0)
})
