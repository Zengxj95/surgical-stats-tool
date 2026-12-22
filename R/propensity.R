# 倾向评分：PS 估计、PSM（最近邻 + 卡钳）、IPTW（ATE/ATT、稳定化、截尾）
# 核心实现只依赖 stats::glm，结果可复现；与 MatchIt/WeightIt 的口径一致：
# - PSM 卡钳值 = caliper × SD(logit PS)，默认 0.2（Austin 2011）
# - IPTW ATE 权重：干预组 1/PS，对照组 1/(1-PS)；ATT：干预组 1，对照组 PS/(1-PS)

build_ps_design <- function(df, covariates, categorical) {
  sub <- df[, covariates, drop = FALSE]
  for (v in covariates) {
    if (v %in% categorical || is.character(sub[[v]]) || is.factor(sub[[v]])) {
      sub[[v]] <- factor(sub[[v]])
    } else {
      sub[[v]] <- suppressWarnings(as.numeric(sub[[v]]))
    }
  }
  sub
}

#' 估计倾向评分（logistic 回归，完整病例）
estimate_ps <- function(df, treat_var, covariates, categorical = character(0)) {
  if (!length(covariates)) stop("请至少选择 1 个基线协变量用于倾向评分模型。")
  cc <- complete_case_subset(df, c(treat_var, covariates))
  d <- cc$data
  treat <- as_binary01(d[[treat_var]], treat_var)
  if (length(unique(treat)) < 2) stop("完整病例中只剩一个分组，无法估计倾向评分。")
  design <- build_ps_design(d, covariates, categorical)
  # 去掉常数列，避免 glm 别名问题
  constant <- vapply(design, function(x) length(unique(x[!is.na(x)])) < 2, logical(1))
  warns <- character(0)
  if (any(constant)) {
    warns <- c(warns, sprintf("协变量 %s 在完整病例中为常数，已从 PS 模型中剔除。",
                              paste(names(design)[constant], collapse = ", ")))
    design <- design[, !constant, drop = FALSE]
    covariates <- setdiff(covariates, names(constant)[constant])
  }
  if (!ncol(design)) stop("剔除常数变量后 PS 模型无可用协变量。")

  names(design) <- paste0(".x", seq_len(ncol(design)))  # 避免特殊列名破坏公式
  model_df <- data.frame(.treat = treat, design, check.names = FALSE)
  fit <- stats::glm(.treat ~ ., data = model_df, family = stats::binomial())
  ps <- as.numeric(stats::fitted(fit))
  # 完全分离/极端 PS 检查
  if (any(ps < 1e-6 | ps > 1 - 1e-6)) {
    warns <- c(warns, "PS 出现极端值（接近 0 或 1），提示完全分离或协变量与分组高度相关，IPTW 权重可能爆炸，请检查协变量选择。")
  }
  overlap <- tapply(ps, treat, range)
  if (overlap[[1]][2] < overlap[[2]][1] || overlap[[2]][2] < overlap[[1]][1]) {
    warns <- c(warns, "两组 PS 分布几乎无重叠（positivity 违背），倾向评分方法不适用，请重新审视研究设计。")
  }
  d$.treat01 <- treat
  d$.ps <- ps
  d$.logit_ps <- stats::qlogis(pmin(pmax(ps, 1e-9), 1 - 1e-9))
  list(data = d, model = fit, covariates_used = covariates,
       n_before = cc$n_before, n_after = cc$n_after, n_dropped = cc$n_dropped,
       warnings = warns)
}

#' 1:k 最近邻匹配（无放回，贪心；处理顺序由随机种子决定）
psm_match <- function(ps_result, treat_var, covariates, categorical = character(0),
                      ratio = 1, caliper = 0.2, seed = 20261222) {
  set.seed(seed)
  d <- ps_result$data
  caliper_width <- caliper * stats::sd(d$.logit_ps)
  treated_idx <- which(d$.treat01 == 1)
  control_idx <- which(d$.treat01 == 0)
  treated_order <- treated_idx[sample.int(length(treated_idx))]  # 防 sample(单个下标) 陷阱
  available <- control_idx
  pairs <- list()
  subclass <- 0L
  for (ti in treated_order) {
    if (!length(available)) break
    dists <- abs(d$.logit_ps[available] - d$.logit_ps[ti])
    ord <- order(dists)
    chosen <- available[ord][dists[ord] <= caliper_width]
    chosen <- utils::head(chosen, ratio)
    if (length(chosen) == ratio) {
      subclass <- subclass + 1L
      pairs[[length(pairs) + 1]] <- data.frame(
        subclass = subclass,
        row_index = c(ti, chosen),
        role = c("treated", rep("control", length(chosen))),
        stringsAsFactors = FALSE
      )
      available <- setdiff(available, chosen)
    }
  }
  if (!length(pairs)) {
    stop(sprintf("卡钳值 %.3f（logit PS 尺度）内无任何可匹配对。请放宽卡钳值或检查 PS 重叠情况。",
                 caliper_width))
  }
  pair_df <- do.call(rbind, pairs)
  matched <- d[pair_df$row_index, , drop = FALSE]
  matched$.subclass <- pair_df$subclass
  matched$.weights <- 1
  rownames(matched) <- NULL
  warns <- character(0)
  n_treated_total <- length(treated_idx)
  n_treated_matched <- subclass
  if (n_treated_matched < n_treated_total) {
    warns <- c(warns, sprintf("干预组 %d 例中 %d 例匹配成功（%.1f%%），未匹配者被剔除，估计目标已变为匹配人群效应（类似 ATT），外推时请注意。",
                              n_treated_total, n_treated_matched,
                              100 * n_treated_matched / n_treated_total))
  }
  smd <- smd_table(d, matched, treat_var, covariates, categorical)
  list(method = "psm", data = matched, before = d, smd = smd,
       diagnostics = list(
         n_before = nrow(d), n_after = nrow(matched),
         n_treated_before = n_treated_total, n_control_before = length(control_idx),
         n_treated_after = sum(matched$.treat01 == 1),
         n_control_after = sum(matched$.treat01 == 0),
         caliper_width_logit = caliper_width, ratio = ratio, caliper = caliper
       ),
       warnings = c(ps_result$warnings, warns, smd_warnings(smd)))
}

#' IPTW 权重
iptw_weights <- function(ps_result, treat_var, covariates, categorical = character(0),
                         estimand = c("ATE", "ATT"), stabilized = TRUE,
                         trim = FALSE, trim_quantiles = c(0.01, 0.99)) {
  estimand <- match.arg(estimand)
  d <- ps_result$data
  ps <- pmin(pmax(d$.ps, 1e-6), 1 - 1e-6)
  treat <- d$.treat01
  if (estimand == "ATE") {
    w <- ifelse(treat == 1, 1 / ps, 1 / (1 - ps))
    if (stabilized) {
      p_treat <- mean(treat)
      w <- ifelse(treat == 1, p_treat / ps, (1 - p_treat) / (1 - ps))
    }
  } else {
    w <- ifelse(treat == 1, 1, ps / (1 - ps))
    # ATT 稳定化与未稳定化等价（干预组权重恒为 1），此处不另行缩放
  }
  warns <- character(0)
  if (trim) {
    qs <- stats::quantile(w, probs = trim_quantiles, na.rm = TRUE, names = FALSE)
    w_trimmed <- pmin(pmax(w, qs[1]), qs[2])
    n_trimmed <- sum(w_trimmed != w)
    if (n_trimmed) {
      warns <- c(warns, sprintf("权重截尾（%.0f%%–%.0f%% 分位数）影响 %d 例，截尾会引入少量偏倚但降低方差，请在方法中报告。",
                                100 * trim_quantiles[1], 100 * trim_quantiles[2], n_trimmed))
    }
    w <- w_trimmed
  }
  if (max(w) > 10 * stats::median(w)) {
    warns <- c(warns, sprintf("存在极端权重（最大 %.1f，中位数 %.2f），有效样本量大幅下降，建议启用截尾或检查 PS 模型。",
                              max(w), stats::median(w)))
  }
  d$.weights <- w
  ess <- function(x) sum(x)^2 / sum(x^2)
  smd <- smd_table(d, d, treat_var, covariates, categorical, weights_after = w)
  list(method = "iptw", data = d, before = d, smd = smd,
       diagnostics = list(
         n_before = nrow(d), n_after = nrow(d),
         n_treated_before = sum(treat == 1), n_control_before = sum(treat == 0),
         estimand = estimand, stabilized = stabilized, trim = trim,
         weight_summary = summary(w),
         ess_total = ess(w), ess_treated = ess(w[treat == 1]),
         ess_control = ess(w[treat == 0])
       ),
       warnings = c(ps_result$warnings, warns, smd_warnings(smd)))
}

#' 统一入口：method = "none" / "psm" / "iptw"
run_propensity <- function(df, treat_var, covariates, categorical = character(0),
                           method = c("psm", "iptw", "none"),
                           ratio = 1, caliper = 0.2,
                           estimand = "ATE", stabilized = TRUE, trim = FALSE,
                           seed = 20261222) {
  method <- match.arg(method)
  # default_*_vars() 是候选名清单，只保留数据中实际存在的列
  covariates <- intersect(covariates, names(df))
  categorical <- intersect(categorical, names(df))
  if (!length(covariates)) stop("请至少选择 1 个数据中存在的基线协变量。")
  if (method == "none") {
    cc <- complete_case_subset(df, c(treat_var, covariates))
    d <- cc$data
    d$.treat01 <- as_binary01(d[[treat_var]], treat_var)
    d$.weights <- 1
    smd <- smd_table(d, NULL, treat_var, covariates, categorical)
    return(list(method = "none", data = d, before = d, smd = smd,
                diagnostics = list(n_before = cc$n_before, n_after = cc$n_after),
                warnings = smd_warnings(smd),
                params = list(method = method, covariates = covariates,
                              categorical = categorical, seed = seed,
                              n_complete_case_dropped = cc$n_dropped)))
  }
  ps_result <- estimate_ps(df, treat_var, covariates, categorical)
  result <- if (method == "psm") {
    psm_match(ps_result, treat_var, ps_result$covariates_used, categorical,
              ratio = ratio, caliper = caliper, seed = seed)
  } else {
    iptw_weights(ps_result, treat_var, ps_result$covariates_used, categorical,
                 estimand = estimand, stabilized = stabilized, trim = trim)
  }
  result$params <- list(method = method, covariates = covariates,
                        categorical = categorical, ratio = ratio,
                        caliper = caliper, estimand = estimand,
                        stabilized = stabilized, trim = trim, seed = seed,
                        n_complete_case_dropped = ps_result$n_dropped)
  result$ps_model <- ps_result$model
  result
}
