# Excel 模板、变量字典与合成示例数据
# 字典按肝胆胰外科队列的常见结构设计（与 reference 数据的变量命名对齐），
# 但模板与示例均为合成/空白内容，不含任何真实患者数据。

clinical_dictionary <- function() {
  data.frame(
    field = c("patient_id", "group", "age", "sex", "bmi", "asa_score",
              "hepatitis", "cirrhosis", "child_pugh", "afp_high", "pivka_high",
              "tbil", "alt", "alb", "hb", "plt", "pt", "tumor_size_large",
              "tumor_number", "differentiation", "mvi",
              "operation_time", "conversion", "blood_loss", "transfusion",
              "complication", "cd_grade_ge2", "bile_leak", "liver_failure",
              "hospital_stay", "readmission", "tols",
              "event", "time_months"),
    chinese_name = c("患者ID（脱敏编号）", "分组（干预/暴露）", "年龄", "性别", "BMI",
                     "ASA分级", "乙肝", "肝硬化", "Child-Pugh分级", "AFP升高",
                     "PIVKA-II升高", "总胆红素", "谷丙转氨酶", "白蛋白", "血红蛋白",
                     "血小板", "凝血酶原时间", "肿瘤大小（大）", "肿瘤数目",
                     "分化程度", "微血管侵犯",
                     "手术时间", "中转开腹", "术中出血量", "术中输血",
                     "术后并发症", "Clavien-Dindo≥II级", "胆漏", "肝功能衰竭",
                     "住院时间", "再入院", "TOLS（教科书结局）",
                     "远期事件", "随访时间"),
    role = c("id", "group", rep("baseline", 19), rep("outcome", 11), "event", "time"),
    type = c("id", "binary", "continuous", "binary", "continuous", "categorical",
             "binary", "binary", "categorical", "binary", "binary",
             "continuous", "continuous", "continuous", "continuous", "continuous",
             "continuous", "binary", "categorical", "categorical", "binary",
             "continuous", "binary", "continuous", "binary",
             "binary", "binary", "binary", "binary",
             "continuous", "binary", "binary",
             "binary", "continuous"),
    unit = c("-", "0/1", "岁", "1=男,2=女", "kg/m²", "级", "0/1", "0/1", "A/B/C",
             "0/1", "0/1", "μmol/L", "U/L", "g/L", "g/L", "×10⁹/L", "s",
             "0/1（如>5cm）", "个/分级", "0=低,1=中高", "0/1",
             "min", "0/1", "mL", "0/1", "0/1", "0/1", "0/1", "0/1",
             "天", "0/1", "0/1", "1=发生,0=未发生", "月"),
    missing_code = "留空（不要填 -9/999）",
    required = c("必填", "必填", rep("按研究方案", 30), "生存分析必填", "生存分析必填"),
    note = c("唯一编号，禁止姓名/住院号/身份证号", "1=干预组，0=对照组",
             rep("", 19),
             "结局变量请勿放入倾向评分协变量", "", "", "", "", "", "", "", "", "", "",
             "如复发/死亡", "必须>0，单位在报告中注明"),
    stringsAsFactors = FALSE
  )
}

template_instructions <- function() {
  data.frame(
    item = c("1. 脱敏", "2. 填写", "3. 缺失", "4. 分组", "5. 事件/时间",
             "6. 变量名", "7. 上传", "8. 伦理"),
    instruction = c(
      "patient_id 只填研究编号，禁止姓名、住院号、身份证号、电话等可识别信息。",
      "在 data sheet 中一行一位患者填写；示例行（EXAMPLE 开头）填完后请删除。",
      "缺失值留空，不要填 -9、999、NA 等编码，否则会被当作真实数值。",
      "group 填 0/1（1=干预组，0=对照组）；也可用明确标签，但全表须一致。",
      "event 填 1=发生事件、0=未发生（删失）；time_months 填随访月数，必须>0。",
      "可增删变量列，但列名请用英文/拼音+下划线，不要有空格和特殊符号。",
      "填完保存为 .xlsx 后在网页上传；系统会自动校验重复ID、非法值并指出行号。",
      "本工具仅做科研统计辅助，不替代伦理审查与统计师审核。"
    ),
    stringsAsFactors = FALSE
  )
}

#' 生成标准化 Excel 模板（data / dictionary / instructions 三个 sheet）
generate_template <- function(path) {
  if (!requireNamespace("writexl", quietly = TRUE)) stop("生成模板需要 writexl 包")
  dict <- clinical_dictionary()
  header <- as.data.frame(matrix(NA, nrow = 2, ncol = nrow(dict)))
  names(header) <- dict$field
  header$patient_id <- c("EXAMPLE_001", "EXAMPLE_002")
  header$group <- c(1, 0)
  writexl::write_xlsx(
    list(data = header, dictionary = dict, instructions = template_instructions()),
    path = path
  )
  invisible(path)
}

#' 合成示例数据：干预分配依赖基线（有混杂），干预降低并发症与复发风险。
#' 固定种子可复现；仅用于演示流程，不代表任何真实疗效。
generate_example_data <- function(n = 300, seed = 20261222) {
  set.seed(seed)
  age <- round(pmin(pmax(stats::rnorm(n, 58, 10), 25), 85))
  sex <- sample(c(1, 2), n, replace = TRUE, prob = c(0.72, 0.28))
  bmi <- round(pmin(pmax(stats::rnorm(n, 23.5, 3.2), 16), 36), 1)
  asa_score <- sample(1:3, n, replace = TRUE, prob = c(0.35, 0.55, 0.10))
  hepatitis <- stats::rbinom(n, 1, 0.68)
  cirrhosis <- stats::rbinom(n, 1, ifelse(hepatitis == 1, 0.62, 0.25))
  child_pugh <- ifelse(cirrhosis == 1 & stats::runif(n) < 0.22, "B", "A")
  afp_high <- stats::rbinom(n, 1, 0.45)
  pivka_high <- stats::rbinom(n, 1, 0.52)
  tbil <- round(exp(stats::rnorm(n, log(13), 0.38)), 1)
  alt <- round(exp(stats::rnorm(n, log(38), 0.65)))
  alb <- round(pmin(pmax(stats::rnorm(n, 39, 4.2) - cirrhosis * 2, 26), 52), 1)
  hb <- round(pmin(pmax(stats::rnorm(n, 132, 16), 75), 175))
  plt <- round(pmin(pmax(stats::rnorm(n, 168, 62) - cirrhosis * 45, 45), 420))
  pt <- round(pmin(pmax(stats::rnorm(n, 12.6, 1.1), 10), 17), 1)
  tumor_size_large <- stats::rbinom(n, 1, 0.42)
  tumor_number <- sample(1:3, n, replace = TRUE, prob = c(0.74, 0.18, 0.08))
  differentiation <- stats::rbinom(n, 1, 0.55)
  mvi <- stats::rbinom(n, 1, ifelse(tumor_size_large == 1, 0.48, 0.24))

  # 分组依赖基线 -> 制造真实混杂，PSM/IPTW 后应明显平衡
  logit_ps <- 0.25 - 0.035 * (age - 58) + 0.55 * (asa_score == 1) -
    0.7 * cirrhosis - 0.5 * (child_pugh == "B") - 0.45 * tumor_size_large +
    0.02 * (alb - 39)
  group <- stats::rbinom(n, 1, stats::plogis(logit_ps))

  operation_time <- round(pmin(pmax(stats::rnorm(n, 305 - 35 * group + 45 * tumor_size_large, 62), 120), 560))
  conversion <- stats::rbinom(n, 1, ifelse(group == 1, 0.04, 0.09))
  blood_loss <- round(exp(stats::rnorm(n, log(220 - 60 * group + 90 * cirrhosis), 0.55)) / 10) * 10
  transfusion <- stats::rbinom(n, 1, stats::plogis(-2.2 + blood_loss / 450))
  complication <- stats::rbinom(n, 1, stats::plogis(
    -0.9 - 0.55 * group + 0.65 * cirrhosis + 0.5 * tumor_size_large + 0.03 * (age - 58)))
  cd_grade_ge2 <- stats::rbinom(n, 1, ifelse(complication == 1, 0.55, 0.03))
  bile_leak <- stats::rbinom(n, 1, ifelse(group == 1, 0.05, 0.09))
  liver_failure <- stats::rbinom(n, 1, ifelse(cirrhosis == 1, 0.06, 0.015))
  hospital_stay <- pmax(3, round(stats::rnorm(n, 9.5 - 1.6 * group + 3.2 * complication, 2.6)))
  readmission <- stats::rbinom(n, 1, ifelse(complication == 1, 0.14, 0.04))
  tols <- as.integer(complication == 0 & readmission == 0 & hospital_stay <= 10)

  # 远期复发：Weibull 风险，干预 HR 约 0.72（合成设定）
  hazard_scale <- exp(3.95 + 0.28 * group - 0.55 * mvi - 0.4 * tumor_size_large -
                        0.35 * afp_high)
  event_time <- stats::rweibull(n, shape = 1.25, scale = hazard_scale)
  censor_time <- stats::runif(n, 10, 60)
  event <- as.integer(event_time <= censor_time)
  time_months <- round(pmin(event_time, censor_time), 1)
  time_months <- pmax(time_months, 0.5)

  data.frame(
    patient_id = sprintf("SYN%04d", seq_len(n)),
    group = group, age = age, sex = sex, bmi = bmi, asa_score = asa_score,
    hepatitis = hepatitis, cirrhosis = cirrhosis, child_pugh = child_pugh,
    afp_high = afp_high, pivka_high = pivka_high, tbil = tbil, alt = alt,
    alb = alb, hb = hb, plt = plt, pt = pt,
    tumor_size_large = tumor_size_large, tumor_number = tumor_number,
    differentiation = differentiation, mvi = mvi,
    operation_time = operation_time, conversion = conversion,
    blood_loss = blood_loss, transfusion = transfusion,
    complication = complication, cd_grade_ge2 = cd_grade_ge2,
    bile_leak = bile_leak, liver_failure = liver_failure,
    hospital_stay = hospital_stay, readmission = readmission, tols = tols,
    event = event, time_months = time_months,
    stringsAsFactors = FALSE
  )
}

default_baseline_vars <- function() {
  c("age", "sex", "bmi", "asa_score", "hepatitis", "cirrhosis", "child_pugh",
    "afp_high", "pivka_high", "tbil", "alt", "alb", "hb", "plt", "pt",
    "tumor_size_large", "tumor_number", "differentiation", "mvi",
    # 常见肝胆胰队列的另一种命名（如 Age/Sex/BMI 编码型变量）
    "Age", "Sex", "BMI", "ASA_score", "Hepatitis", "Cirrhosis", "Child_Pugh",
    "AFP", "PIVKA_II", "Tbil", "ALT", "ALB", "Hb", "PLT", "PT",
    "Tumor_size", "Tumor_number", "Differentiated_degree", "MVI")
}

default_categorical_vars <- function() {
  c("sex", "asa_score", "hepatitis", "cirrhosis", "child_pugh", "afp_high",
    "pivka_high", "tumor_size_large", "tumor_number", "differentiation", "mvi",
    "Sex", "BMI", "ASA_score", "Hepatitis", "Cirrhosis", "Child_Pugh",
    "AFP", "PIVKA_II", "Tumor_size", "Tumor_number", "Differentiated_degree",
    "MVI")
}

default_outcome_vars <- function() {
  c("operation_time", "conversion", "blood_loss", "transfusion", "complication",
    "cd_grade_ge2", "bile_leak", "liver_failure", "hospital_stay",
    "readmission", "tols",
    "Operation_time", "Conversion", "Blood_loss",
    "Intraoperative_blood_transfusion", "intraoperative_incidents_2", "R0",
    "wound_infection", "intra_abdominal_bleeding", "pneumonia",
    "pleural_effusion", "ascites", "liver_failure", "bile_leak",
    "bile_leak_Grade", "Complication", "CD_Grade",
    "POD1_ALT", "POD1_Tbil", "POD1_Alb", "POD1_Hb", "POD1_PT",
    "POD3_ALT", "POD3_Tbil", "POD3_Alb", "POD3_Hb", "POD3_PT",
    "POD5_ALT", "POD5_Tbil", "POD5_Alb", "POD5_Hb", "POD5_PT",
    "PTA", "hospital_stay", "Readmission", "TOLS")
}
