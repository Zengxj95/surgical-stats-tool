# 数据读取、变量类型推断与校验

#' 读取临床研究数据文件（xlsx / xls / csv）
#' Excel 优先读取名为 data/Data/数据 的 sheet，否则读第一个 sheet。
read_clinical_file <- function(path, filename = path) {
  ext <- tolower(tools::file_ext(filename))
  if (ext == "csv") {
    df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                          na.strings = c("", "NA", "N/A", "null", "."),
                          fileEncoding = "UTF-8-BOM")
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("读取 Excel 需要 readxl 包，请先运行 scripts/install_packages.R")
    }
    sheets <- readxl::excel_sheets(path)
    preferred <- sheets[tolower(sheets) %in% c("data", "数据", "dataset")]
    sheet <- if (length(preferred)) preferred[1] else sheets[1]
    df <- as.data.frame(readxl::read_excel(path, sheet = sheet), check.names = FALSE)
  } else {
    stop(sprintf("不支持的文件格式 .%s，请上传 .xlsx、.xls 或 .csv", ext))
  }
  names(df) <- trimws(names(df))
  df <- clean_missing(df)
  # 全空列直接丢弃并在校验里提示
  empty_cols <- names(df)[vapply(df, function(x) all(is.na(x)), logical(1))]
  if (length(empty_cols)) df <- df[, setdiff(names(df), empty_cols), drop = FALSE]
  attr(df, "dropped_empty_cols") <- empty_cols
  df
}

#' 推断每个变量的类型，给 UI 做默认选择（用户可改）
#' 规则：唯一值<=2 二分类；数值且唯一值<=6 分类；数值其余计量；字符分类。
#' 注意：BMI 若被编码成 1/2、肿瘤大小编码成 0/1，会被判为分类——这是对的，
#' 但 Age 这类连续变量若样本小唯一值少也可能误判，所以 UI 必须允许用户确认。
infer_variable_types <- function(df) {
  rows <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    vals <- x[!is.na(x)]
    n_unique <- length(unique(vals))
    suggested <- if (n_unique <= 1) {
      "constant"
    } else if (n_unique == 2) {
      "binary"
    } else if (is.numeric(x) && n_unique > 6) {
      "continuous"
    } else if (n_unique <= 20) {
      "categorical"
    } else {
      "text"
    }
    if (tolower(nm) %in% c("id", "patient_id", "pid", "编号", "患者id")) suggested <- "id"
    data.frame(
      variable = nm,
      class = class(x)[1],
      n = length(x),
      missing_n = sum(is.na(x)),
      missing_pct = round(100 * mean(is.na(x)), 1),
      n_unique = n_unique,
      suggested_type = suggested,
      example_values = paste(utils::head(sort(unique(as.character(vals))), 5), collapse = ", "),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

forbidden_id_columns <- function(nms) {
  patterns <- c("姓名", "身份证", "住院号", "门诊号", "医保号", "手机号", "电话",
                "name", "id_card", "idcard", "phone", "mobile", "address", "地址")
  lower <- tolower(nms)
  nms[vapply(lower, function(nm) any(vapply(patterns, function(p) grepl(p, nm, fixed = TRUE), logical(1))), logical(1))]
}

#' 全面校验。返回 list(errors, warnings, type_table, group_table)
#' errors 非空时不应继续分析；warnings 需要展示给用户但不阻止。
validate_dataset <- function(df, id_var = NULL, group_var = NULL,
                             event_var = NULL, time_var = NULL) {
  errors <- character(0)
  warnings <- character(0)

  if (nrow(df) == 0) errors <- c(errors, "数据为空：没有读到任何数据行。")
  if (ncol(df) < 3) errors <- c(errors, "变量太少：至少需要 ID、分组变量和 1 个分析变量。")
  dup_names <- unique(names(df)[duplicated(names(df))])
  if (length(dup_names)) {
    errors <- c(errors, sprintf("存在重名列：%s，请在 Excel 中改名后重新上传。",
                                paste(dup_names, collapse = ", ")))
  }
  dropped <- attr(df, "dropped_empty_cols") %||% character(0)
  if (length(dropped)) {
    warnings <- c(warnings, sprintf("已忽略全空列：%s", paste(dropped, collapse = ", ")))
  }

  bad_id <- forbidden_id_columns(names(df))
  if (length(bad_id)) {
    warnings <- c(warnings, sprintf(
      "检测到疑似可识别身份的列：%s。上传前必须脱敏，本工具不存储这些信息，请删除后重新上传。",
      paste(bad_id, collapse = ", ")))
  }

  if (!is.null(id_var) && id_var %in% names(df)) {
    id <- df[[id_var]]
    if (anyNA(id)) {
      errors <- c(errors, sprintf("ID 列 %s 有 %d 行缺失（行号：%s）。",
                                  id_var, sum(is.na(id)),
                                  paste(utils::head(which(is.na(id)) + 1, 10), collapse = ", ")))
    }
    dup <- unique(id[duplicated(id) & !is.na(id)])
    if (length(dup)) {
      rows <- which(id %in% dup)
      errors <- c(errors, sprintf("ID 列 %s 存在重复值（%s），涉及 Excel 行号：%s。",
                                  id_var, paste(utils::head(dup, 10), collapse = ", "),
                                  paste(utils::head(rows + 1, 20), collapse = ", ")))
    }
  }

  group_table <- NULL
  if (!is.null(group_var) && group_var %in% names(df)) {
    g <- df[[group_var]]
    if (anyNA(g)) {
      errors <- c(errors, sprintf("分组变量 %s 有 %d 行缺失（Excel 行号：%s），分组缺失者无法分析。",
                                  group_var, sum(is.na(g)),
                                  paste(utils::head(which(is.na(g)) + 1, 10), collapse = ", ")))
    }
    group_table <- table(g, useNA = "ifany")
    if (length(unique(g[!is.na(g)])) < 2) {
      errors <- c(errors, sprintf("分组变量 %s 只有一个水平，无法比较。", group_var))
    } else if (length(unique(g[!is.na(g)])) > 2) {
      warnings <- c(warnings, sprintf(
        "分组变量 %s 有 %d 个水平。PSM/IPTW 本版仅支持二分类分组；多分类请先合并或改做分层分析。",
        group_var, length(unique(g[!is.na(g)]))))
    }
    counts <- as.integer(group_table[!is.na(names(group_table))])
    if (length(counts) == 2 && min(counts) < 20) {
      warnings <- c(warnings, sprintf("较小一组仅 %d 例，倾向评分与结局比较的稳定性有限，请谨慎解释。",
                                      min(counts)))
    }
    if (length(counts) == 2 && max(counts) / max(min(counts), 1) > 4) {
      warnings <- c(warnings, "两组样本量相差超过 4 倍，分组严重不平衡，匹配后样本损失可能较大。")
    }
  }

  if (!is.null(event_var) && event_var %in% names(df)) {
    ev <- df[[event_var]]
    vals <- sort(unique(ev[!is.na(ev)]))
    if (!all(vals %in% c(0, 1))) {
      bad_rows <- which(!is.na(ev) & !(ev %in% c(0, 1)))
      errors <- c(errors, sprintf("事件变量 %s 必须为 0/1，但出现取值 %s（Excel 行号：%s）。",
                                  event_var, paste(setdiff(vals, c(0, 1)), collapse = ", "),
                                  paste(utils::head(bad_rows + 1, 10), collapse = ", ")))
    }
    if (anyNA(ev)) warnings <- c(warnings, sprintf("事件变量 %s 有 %d 行缺失，生存分析将剔除这些行。",
                                                   event_var, sum(is.na(ev))))
  }
  if (!is.null(time_var) && time_var %in% names(df)) {
    tm <- suppressWarnings(as.numeric(df[[time_var]]))
    if (all(is.na(tm))) {
      errors <- c(errors, sprintf("时间变量 %s 不是数值型，请检查 Excel 中该列的格式。", time_var))
    } else {
      bad <- which(!is.na(tm) & tm <= 0)
      if (length(bad)) {
        errors <- c(errors, sprintf("时间变量 %s 有 %d 行 ≤ 0（Excel 行号：%s），随访时间必须为正数。",
                                    time_var, length(bad),
                                    paste(utils::head(bad + 1, 10), collapse = ", ")))
      }
      if (anyNA(tm)) warnings <- c(warnings, sprintf("时间变量 %s 有 %d 行缺失/非数值，生存分析将剔除。",
                                                     time_var, sum(is.na(tm))))
    }
  }

  type_table <- infer_variable_types(df)
  high_missing <- type_table$variable[type_table$missing_pct > 20]
  if (length(high_missing)) {
    warnings <- c(warnings, sprintf("以下变量缺失比例 >20%%：%s。完整病例分析可能引入偏倚，请考虑多重插补或敏感性分析。",
                                    paste(high_missing, collapse = ", ")))
  }
  if (nrow(df) < 30) {
    warnings <- c(warnings, sprintf("总样本量仅 %d 例，倾向评分方法通常需要更大样本，结果仅供探索。", nrow(df)))
  }

  list(errors = errors, warnings = warnings, type_table = type_table,
       group_table = group_table, n = nrow(df), p = ncol(df))
}

#' 完整病例筛选，返回数据与剔除信息
complete_case_subset <- function(df, vars) {
  vars <- intersect(vars, names(df))
  keep <- stats::complete.cases(df[, vars, drop = FALSE])
  list(data = df[keep, , drop = FALSE], n_before = nrow(df),
       n_after = sum(keep), n_dropped = sum(!keep), vars = vars)
}

#' 多重插补入口（可选）：需要 mice 包。
#' 说明：本版仅用 mice 生成插补数据并取第 1 套做探索性分析，
#' 正式发表请用 mice::pool 做 Rubin 规则合并，或请统计师复核。
impute_with_mice <- function(df, vars, seed = 20261222, m = 5) {
  if (!requireNamespace("mice", quietly = TRUE)) {
    stop("多重插补需要 mice 包。当前未安装，已保持完整病例分析；如需启用请安装 mice 后重试。")
  }
  sub <- df[, vars, drop = FALSE]
  imp <- mice::mice(sub, m = m, seed = seed, printFlag = FALSE)
  completed <- mice::complete(imp, 1)
  out <- df
  out[, vars] <- completed
  attr(out, "imputation_note") <- sprintf(
    "已用 mice 做 %d 重插补并取第 1 套完整数据（探索性）；正式分析请用 Rubin 规则合并。", m)
  out
}
