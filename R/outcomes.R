# 结局统计：计数资料（卡方/Fisher + OR）、计量资料（t / Mann-Whitney + 效应量）
# 所有结果标注队列来源（原始 / PSM / IPTW）。IPTW 时用加权估计，
# p 值来自加权回归（模型法标准误），正式发表建议用稳健三明治标准误复核。

summarise_continuous <- function(x, w = NULL) {
  if (!is.null(w)) w <- w[!is.na(x)]
  x <- x[!is.na(x)]
  if (!length(x)) return(list(text_mean_sd = "—", text_median_iqr = "—",
                                mean = NA, sd = NA, median = NA, q1 = NA, q3 = NA, n = 0))
  if (is.null(w)) {
    m <- mean(x); s <- stats::sd(x)
    med <- stats::median(x); qs <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
  } else {
    m <- weighted_mean(x, w); s <- sqrt(weighted_var(x, w))
    med <- stats::median(x); qs <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
  }
  list(
    text_mean_sd = sprintf("%.2f ± %.2f", m, s),
    text_median_iqr = sprintf("%.2f (%.2f, %.2f)", med, qs[1], qs[2]),
    mean = m, sd = s, median = med, q1 = qs[1], q3 = qs[2], n = length(x)
  )
}

is_approximately_normal <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 8) return(FALSE)
  if (length(x) > 5000) x <- sample(x, 5000)
  if (length(unique(x)) < 3) return(FALSE)
  stats::shapiro.test(x)$p.value > 0.05
}

analyze_continuous_outcome <- function(df, group_var, outcome, weights = NULL,
                                       adjust_covariates = character(0),
                                       categorical = character(0)) {
  d <- df[!is.na(df[[outcome]]) & !is.na(df[[group_var]]), , drop = FALSE]
  treat <- as_binary01(d[[group_var]], group_var)
  y <- suppressWarnings(as.numeric(d[[outcome]]))
  w <- if (is.null(weights)) NULL else weights[!is.na(df[[outcome]]) & !is.na(df[[group_var]])]
  s1 <- summarise_continuous(y[treat == 1], if (is.null(w)) NULL else w[treat == 1])
  s0 <- summarise_continuous(y[treat == 0], if (is.null(w)) NULL else w[treat == 0])

  if (length(adjust_covariates)) {
    design <- build_ps_design(d, adjust_covariates, categorical)
    names(design) <- paste0(".x", seq_len(ncol(design)))  # 避免特殊列名破坏公式
    mdf <- data.frame(.y = y, .treat = treat, design, check.names = FALSE)
    fit <- stats::lm(.y ~ ., data = mdf, weights = w)
    co <- summary(fit)$coefficients[".treat", ]
    ci <- stats::confint(fit)[".treat", ]
    return(list(summary0 = s0$text_mean_sd, summary1 = s1$text_mean_sd,
                effect_label = "调整后均值差 (β)", effect = unname(co[1]),
                ci_low = unname(ci[1]), ci_high = unname(ci[2]),
                p_value = unname(co[4]), test = "多变量线性回归",
                n0 = s0$n, n1 = s1$n))
  }

  if (!is.null(w) && !all(w == 1)) {
    fit <- stats::lm(y ~ treat, weights = w)
    co <- summary(fit)$coefficients["treat", ]
    ci <- stats::confint(fit)["treat", ]
    return(list(summary0 = s0$text_mean_sd, summary1 = s1$text_mean_sd,
                effect_label = "加权均值差", effect = unname(co[1]),
                ci_low = unname(ci[1]), ci_high = unname(ci[2]),
                p_value = unname(co[4]), test = "IPTW 加权线性回归",
                n0 = s0$n, n1 = s1$n))
  }

  normal <- is_approximately_normal(y[treat == 1]) && is_approximately_normal(y[treat == 0])
  if (normal) {
    tt <- stats::t.test(y[treat == 1], y[treat == 0])  # Welch
    list(summary0 = s0$text_mean_sd, summary1 = s1$text_mean_sd,
         effect_label = "均值差", effect = unname(tt$estimate[1] - tt$estimate[2]),
         ci_low = unname(tt$conf.int[1]), ci_high = unname(tt$conf.int[2]),
         p_value = tt$p.value, test = "Welch t 检验", n0 = s0$n, n1 = s1$n)
  } else {
    wt <- suppressWarnings(stats::wilcox.test(y[treat == 1], y[treat == 0],
                                               conf.int = TRUE))
    list(summary0 = s0$text_median_iqr, summary1 = s1$text_median_iqr,
         effect_label = "Hodges-Lehmann 中位数差",
         effect = unname(wt$estimate),
         ci_low = unname(wt$conf.int[1]), ci_high = unname(wt$conf.int[2]),
         p_value = wt$p.value, test = "Mann-Whitney U 检验", n0 = s0$n, n1 = s1$n)
  }
}

analyze_categorical_outcome <- function(df, group_var, outcome, weights = NULL,
                                        adjust_covariates = character(0),
                                        categorical = character(0)) {
  keep <- !is.na(df[[outcome]]) & !is.na(df[[group_var]])
  d <- df[keep, , drop = FALSE]
  treat <- as_binary01(d[[group_var]], group_var)
  y_raw <- d[[outcome]]
  w <- if (is.null(weights)) NULL else weights[keep]
  weighted <- !is.null(w) && !all(w == 1)

  levels_y <- sort(unique(y_raw))
  fmt_group <- function(g) {
    idx <- treat == g
    parts <- vapply(levels_y, function(lev) {
      if (weighted) {
        pct <- 100 * sum(w[idx & y_raw == lev]) / sum(w[idx])
        sprintf("%s: %.1f%% (加权)", lev, pct)
      } else {
        n <- sum(idx & y_raw == lev)
        sprintf("%s: %d (%.1f%%)", lev, n, 100 * n / sum(idx))
      }
    }, character(1))
    paste(parts, collapse = "; ")
  }
  summary0 <- fmt_group(0); summary1 <- fmt_group(1)
  n0 <- sum(treat == 0); n1 <- sum(treat == 1)

  # 二分类结局：OR + 95%CI
  if (length(levels_y) == 2) {
    y01 <- as.integer(y_raw == levels_y[2])
    if (length(adjust_covariates) || weighted) {
      design <- if (length(adjust_covariates)) {
        dd <- build_ps_design(d, adjust_covariates, categorical)
        names(dd) <- paste0(".x", seq_len(ncol(dd)))
        dd
      } else {
        data.frame(row.names = seq_len(nrow(d)))
      }
      mdf <- data.frame(.y = y01, .treat = treat, design, check.names = FALSE)
      fit <- suppressWarnings(stats::glm(.y ~ ., data = mdf,
                                         family = stats::quasibinomial(),
                                         weights = w))
      co <- summary(fit)$coefficients[".treat", ]
      ci <- suppressWarnings(stats::confint.default(fit)[".treat", ])
      test_name <- if (length(adjust_covariates)) "多变量 Logistic 回归" else "IPTW 加权 Logistic 回归"
      return(list(summary0 = summary0, summary1 = summary1,
                  effect_label = sprintf("OR (%s vs %s)", levels_y[2], levels_y[1]),
                  effect = exp(unname(co[1])),
                  ci_low = exp(unname(ci[1])), ci_high = exp(unname(ci[2])),
                  p_value = unname(co[4]), test = test_name, n0 = n0, n1 = n1))
    }
    tab <- table(factor(treat, levels = c(0, 1)), factor(y01, levels = c(0, 1)))
    expected <- suppressWarnings(stats::chisq.test(tab)$expected)
    if (any(expected < 5) || any(tab == 0)) {  # 零格时 OR 的 Wald CI 为 Inf/NaN
      ft <- stats::fisher.test(tab)
      # tab 行=分组(0,1)、列=结局(0,1)，fisher.test 的 OR 即干预组 vs 对照组
      list(summary0 = summary0, summary1 = summary1,
           effect_label = sprintf("OR (%s vs %s)", levels_y[2], levels_y[1]),
           effect = unname(ft$estimate),
           ci_low = unname(ft$conf.int[1]), ci_high = unname(ft$conf.int[2]),
           p_value = ft$p.value, test = "Fisher 精确检验", n0 = n0, n1 = n1)
    } else {
      ct <- stats::chisq.test(tab, correct = FALSE)
      a <- tab[2, 2]; b <- tab[2, 1]; c0 <- tab[1, 2]; d0 <- tab[1, 1]
      or <- (a * d0) / (b * c0)
      se <- sqrt(1 / a + 1 / b + 1 / c0 + 1 / d0)
      list(summary0 = summary0, summary1 = summary1,
           effect_label = sprintf("OR (%s vs %s)", levels_y[2], levels_y[1]),
           effect = or,
           ci_low = exp(log(or) - 1.96 * se), ci_high = exp(log(or) + 1.96 * se),
           p_value = ct$p.value, test = "卡方检验", n0 = n0, n1 = n1)
    }
  } else {
    # 多分类：仅整体检验
    tab <- table(treat, y_raw)
    expected <- suppressWarnings(stats::chisq.test(tab)$expected)
    if (any(expected < 5)) {
      ft <- stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000)
      list(summary0 = summary0, summary1 = summary1, effect_label = "—",
           effect = NA, ci_low = NA, ci_high = NA, p_value = ft$p.value,
           test = "Fisher 精确检验（模拟）", n0 = n0, n1 = n1)
    } else {
      ct <- stats::chisq.test(tab, correct = FALSE)
      list(summary0 = summary0, summary1 = summary1, effect_label = "—",
           effect = NA, ci_low = NA, ci_high = NA, p_value = ct$p.value,
           test = "卡方检验", n0 = n0, n1 = n1)
    }
  }
}

#' 批量结局分析
#' @param outcome_types 命名向量，值 "categorical" 或 "continuous"
#' @param cohort "original" / "psm" / "iptw"，写入结果表
#' @param adjust_p "none" 或 "BH"
analyze_outcomes <- function(df, group_var, outcome_types, weights = NULL,
                             cohort = "original",
                             adjust_covariates = character(0),
                             categorical_covariates = character(0),
                             adjust_p = c("none", "BH")) {
  adjust_p <- match.arg(adjust_p)
  if (!length(outcome_types)) stop("请至少选择 1 个结局变量。")
  rows <- lapply(names(outcome_types), function(outcome) {
    type <- outcome_types[[outcome]]
    res <- if (type == "continuous") {
      analyze_continuous_outcome(df, group_var, outcome, weights,
                                 adjust_covariates, categorical_covariates)
    } else {
      analyze_categorical_outcome(df, group_var, outcome, weights,
                                  adjust_covariates, categorical_covariates)
    }
    data.frame(
      cohort = cohort_label_cn(cohort),
      outcome = outcome,
      type = ifelse(type == "continuous", "计量资料", "计数资料"),
      n_control = res$n0, n_treated = res$n1,
      summary_control = res$summary0,
      summary_treated = res$summary1,
      effect_label = res$effect_label,
      effect = res$effect, ci_low = res$ci_low, ci_high = res$ci_high,
      p_value = res$p_value, test = res$test,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out$p_adjusted <- if (adjust_p == "BH") stats::p.adjust(out$p_value, method = "BH") else NA_real_
  out$p_display <- fmt_p(out$p_value)
  rownames(out) <- NULL
  out
}
