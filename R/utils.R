# 通用工具函数（仅依赖 base R）

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

is_missing_value <- function(x) {
  is.na(x) | (is.character(x) & trimws(x) %in% c("", "NA", "N/A", "null", "NULL", "."))
}

clean_missing <- function(df) {
  for (nm in names(df)) {
    if (is.character(df[[nm]])) {
      v <- trimws(df[[nm]])
      v[v %in% c("", "NA", "N/A", "null", "NULL", ".")] <- NA_character_
      df[[nm]] <- v
    }
  }
  df
}

# 把 0/1、TRUE/FALSE、两水平标签统一成 0/1 整数；无法识别时报错并指出取值
as_binary01 <- function(x, var_name = "变量") {
  if (is.logical(x)) return(as.integer(x))
  if (is.numeric(x)) {
    vals <- sort(unique(x[!is.na(x)]))
    if (all(vals %in% c(0, 1))) return(as.integer(x))
    if (length(vals) == 2) {
      warning(sprintf("%s 不是 0/1 编码（取值为 %s），已按较小值=0、较大值=1 转换，请核对。",
                      var_name, paste(vals, collapse = ", ")))
      return(as.integer(x == vals[2]))
    }
    stop(sprintf("%s 应为二分类变量，但有 %d 个不同取值：%s",
                 var_name, length(vals), paste(utils::head(vals, 10), collapse = ", ")))
  }
  vals <- sort(unique(as.character(x[!is.na(x)])))
  if (length(vals) != 2) {
    stop(sprintf("%s 应为二分类变量，但有 %d 个不同取值：%s",
                 var_name, length(vals), paste(utils::head(vals, 10), collapse = ", ")))
  }
  # 常见标签优先：对照/否/No 在前，干预/是/Yes 在后；其余按字母序并提示
  control_like <- c("0", "control", "对照", "否", "no", "false", "常规", "传统")
  treat_like <- c("1", "treatment", "干预", "实验", "是", "yes", "true", "新术式")
  lower <- tolower(vals)
  if (any(lower %in% control_like) && any(lower %in% treat_like)) {
    treat_val <- vals[lower %in% treat_like][1]
  } else {
    treat_val <- vals[2]
    warning(sprintf("%s 为标签型二分类（%s），已把 '%s' 作为干预组（=1），请核对方向。",
                    var_name, paste(vals, collapse = " / "), treat_val))
  }
  as.integer(as.character(x) == treat_val)
}

fmt_p <- function(p) {
  ifelse(is.na(p), NA_character_,
         ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), NA_character_, formatC(x, format = "f", digits = digits))
}

escape_html <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

cohort_label_cn <- function(cohort) {
  switch(cohort,
         original = "原始队列",
         psm = "PSM 匹配队列",
         iptw = "IPTW 加权队列",
         cohort)
}

# 会话信息摘要，用于报告复现
session_summary <- function(seed = NA) {
  pkgs <- c("shiny", "bslib", "shinydashboard", "readxl", "writexl", "ggplot2",
            "survival", "MatchIt", "WeightIt", "cobalt", "tableone",
            "gtsummary", "survminer", "rmarkdown", "officer", "flextable")
  installed <- vapply(pkgs, function(p) requireNamespace(p, quietly = TRUE), logical(1))
  versions <- vapply(pkgs[installed], function(p) as.character(utils::packageVersion(p)), character(1))
  list(
    r_version = R.version.string,
    platform = R.version$platform,
    seed = seed,
    date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    packages = data.frame(package = names(versions), version = unname(versions),
                          stringsAsFactors = FALSE)
  )
}
