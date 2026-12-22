test_that("重复 ID、非法事件、非正时间被检出并指出行号", {
  df <- data.frame(
    patient_id = c("A", "A", "C", "D"),
    group = c(0, 1, 0, 1),
    age = c(50, 60, 55, 65),
    event = c(0, 1, 2, 0),
    time_months = c(12, 24, 0, 36)
  )
  v <- validate_dataset(df, id_var = "patient_id", group_var = "group",
                        event_var = "event", time_var = "time_months")
  expect_true(any(grepl("重复", v$errors)))
  expect_true(any(grepl("事件变量", v$errors)))
  expect_true(any(grepl("≤ 0", v$errors)))
})

test_that("疑似身份列触发脱敏警告", {
  df <- data.frame(patient_id = 1:4, group = c(0, 1, 0, 1),
                   住院号 = c("001", "002", "003", "004"), age = 50:53)
  v <- validate_dataset(df, id_var = "patient_id", group_var = "group")
  expect_true(any(grepl("脱敏", v$warnings)))
})

test_that("变量类型推断：编码型 BMI 判为分类，连续年龄判为计量", {
  set.seed(1)
  df <- data.frame(group = rep(0:1, 50), bmi_code = sample(1:2, 100, TRUE),
                   age = rnorm(100, 58, 10))
  tbl <- infer_variable_types(df)
  expect_equal(tbl$suggested_type[tbl$variable == "bmi_code"], "binary")
  expect_equal(tbl$suggested_type[tbl$variable == "age"], "continuous")
})

test_that("二分类标签转换方向正确", {
  expect_equal(as_binary01(c("对照", "干预", "对照")), c(0L, 1L, 0L))
  expect_equal(as_binary01(c(1, 2, 1)), c(0L, 1L, 0L))  # 带警告的 1/2 编码
})
