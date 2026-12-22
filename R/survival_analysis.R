# 远期生存分析：KM 曲线、log-rank、Cox 回归、PH 假设检验

#' @param covariates 多变量 Cox 的协变量（可选）
#' @param weights IPTW 权重（可选）；加权时 log-rank 不适用，改报 Cox Wald 检验
km_cox_analysis <- function(df, group_var, event_var, time_var,
                            weights = NULL,
                            covariates = character(0),
                            categorical = character(0),
                            cohort = "original") {
  if (!requireNamespace("survival", quietly = TRUE)) stop("生存分析需要 survival 包")
  keep <- stats::complete.cases(df[, c(group_var, event_var, time_var), drop = FALSE])
  d <- df[keep, , drop = FALSE]
  w <- if (is.null(weights)) NULL else weights[keep]
  treat <- as_binary01(d[[group_var]], group_var)
  if (length(unique(treat)) < 2) stop("分组变量只有一个水平，无法做生存比较。")
  event <- suppressWarnings(as.integer(as.character(d[[event_var]])))  # 防 factor 编码 1/2
  time <- suppressWarnings(as.numeric(d[[time_var]]))
  if (any(time <= 0, na.rm = TRUE)) stop("时间变量存在 ≤0 的值，请先修正数据。")
  if (!all(unique(event) %in% c(0, 1))) stop("事件变量必须为 0/1。")
  warns <- character(0)
  if (sum(event) < 10) {
    warns <- c(warns, sprintf("总事件数仅 %d，KM 曲线与 Cox 估计很不稳定，请谨慎解释。", sum(event)))
  }
  for (g in c(0, 1)) {
    if (sum(event[treat == g]) == 0) {
      warns <- c(warns, sprintf("%s组无事件发生，该组 KM 曲线恒为 1，Cox HR 可能无法估计。",
                                ifelse(g == 1, "干预", "对照")))
    }
  }

  sdf <- data.frame(.time = time, .event = event, .treat = treat)
  fit <- survival::survfit(survival::Surv(.time, .event) ~ .treat,
                           data = sdf, weights = w)
  median_tbl <- summary(fit)$table
  median_df <- data.frame(
    group = c("对照组 (0)", "干预组 (1)"),
    n = as.integer(median_tbl[, "records"]),
    events = as.integer(median_tbl[, "events"]),
    median_survival = as.numeric(median_tbl[, "median"]),
    median_ci_low = as.numeric(median_tbl[, "0.95LCL"]),
    median_ci_high = as.numeric(median_tbl[, "0.95UCL"]),
    stringsAsFactors = FALSE
  )

  weighted <- !is.null(w) && !all(w == 1)
  if (weighted) {
    logrank <- list(chisq = NA_real_, p_value = NA_real_,
                    note = "IPTW 加权队列不做普通 log-rank 检验，请看加权 Cox 的 Wald 检验。")
    warns <- c(warns, logrank$note)
  } else {
    sd <- survival::survdiff(survival::Surv(.time, .event) ~ .treat, data = sdf)
    logrank <- list(chisq = unname(sd$chisq),
                    p_value = 1 - stats::pchisq(sd$chisq, df = 1),
                    note = "log-rank 检验")
  }

  cox_df <- sdf
  design_names <- character(0)
  if (length(covariates)) {
    design <- build_ps_design(d, covariates, categorical)
    design_names <- names(design)
    names(design) <- paste0(".x", seq_len(ncol(design)))
    cox_df <- data.frame(sdf, design, check.names = FALSE)
  }
  formula <- stats::as.formula(paste("survival::Surv(.time, .event) ~",
                                     paste(setdiff(names(cox_df), c(".time", ".event")),
                                           collapse = " + ")))
  cox <- survival::coxph(formula, data = cox_df, weights = w, robust = weighted)
  cox_summary <- summary(cox)
  coef_tbl <- cox_summary$coefficients
  ci_tbl <- cox_summary$conf.int
  cox_table <- data.frame(
    term = rownames(coef_tbl),
    HR = as.numeric(ci_tbl[, "exp(coef)"]),
    ci_low = as.numeric(ci_tbl[, "lower .95"]),
    ci_high = as.numeric(ci_tbl[, "upper .95"]),
    p_value = as.numeric(coef_tbl[, grep("^Pr", colnames(coef_tbl))[1]]),
    stringsAsFactors = FALSE
  )
  cox_table$term[cox_table$term == ".treat"] <- paste0(group_var, "（干预 vs 对照）")
  if (length(design_names)) {
    # 把 .xK / .xK<水平> 还原成原始协变量名
    for (k in order(nchar(paste0(".x", seq_along(design_names))), decreasing = TRUE)) {  # 先换 .x11 再换 .x1，防前缀误匹配
      prefix <- paste0(".x", k)
      hit <- startsWith(cox_table$term, prefix)
      cox_table$term[hit] <- paste0(design_names[k],
                                    substring(cox_table$term[hit], nchar(prefix) + 1))
    }
  }

  ph <- tryCatch(survival::cox.zph(cox), error = function(e) NULL)
  ph_table <- NULL
  if (!is.null(ph)) {
    ph_table <- data.frame(term = rownames(ph$table),
                           chisq = as.numeric(ph$table[, "chisq"]),
                           p_value = as.numeric(ph$table[, "p"]),
                           stringsAsFactors = FALSE)
    global_p <- ph_table$p_value[ph_table$term == "GLOBAL"]
    if (length(global_p) && !is.na(global_p) && global_p < 0.05) {
      warns <- c(warns, sprintf(
        "比例风险假设检验 GLOBAL p = %.3f < 0.05，PH 假设可能不成立。HR 只能解释为随访期平均效应，建议考虑分层 Cox、时变系数或 RMST，并请统计师复核。",
        global_p))
    }
  } else {
    warns <- c(warns, "比例风险假设检验未能完成（事件太少或模型不收敛）。")
  }

  # 风险人数表（在若干时间点）
  max_time <- max(time)
  risk_times <- pretty(c(0, max_time), n = 6)
  risk_times <- risk_times[risk_times >= 0 & risk_times <= max_time]
  risk_summary <- summary(fit, times = risk_times, extend = TRUE)
  risk_table <- data.frame(
    time = risk_summary$time,
    group = ifelse(grepl("=0$", risk_summary$strata), "对照组 (0)", "干预组 (1)"),
    n_risk = as.integer(risk_summary$n.risk),
    n_event = as.integer(risk_summary$n.event),
    survival = round(risk_summary$surv, 3),
    stringsAsFactors = FALSE
  )

  list(cohort = cohort_label_cn(cohort), fit = fit, cox = cox,
       median_table = median_df, logrank = logrank, cox_table = cox_table,
       ph_table = ph_table, risk_table = risk_table, warnings = warns,
       n = nrow(d), events = sum(event),
       event_var = event_var, time_var = time_var, group_var = group_var)
}

#' KM 曲线（ggplot2 步阶图，含 95%CI 带）
plot_km <- function(km_result, title = "Kaplan-Meier 生存曲线",
                    x_label = "随访时间", y_label = "生存概率") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("KM 图需要 ggplot2 包")
  fit <- km_result$fit
  s <- summary(fit, extend = TRUE)
  plot_df <- data.frame(
    time = s$time, surv = s$surv, lower = s$lower, upper = s$upper,
    group = ifelse(grepl("=0$", s$strata), "对照组 (0)", "干预组 (1)"),
    stringsAsFactors = FALSE
  )
  # 补上 time=0, surv=1 起点
  start_df <- data.frame(time = 0, surv = 1, lower = 1, upper = 1,
                         group = unique(plot_df$group), stringsAsFactors = FALSE)
  plot_df <- rbind(start_df, plot_df)
  plot_df <- plot_df[order(plot_df$group, plot_df$time), ]

  p_value <- km_result$logrank$p_value
  subtitle <- if (!is.na(p_value)) {
    sprintf("log-rank p = %s | 队列：%s", fmt_p(p_value), km_result$cohort)
  } else {
    sprintf("队列：%s（加权 Cox 见结果表）", km_result$cohort)
  }

  ggplot2::ggplot(plot_df, ggplot2::aes(x = time, y = surv, colour = group, fill = group)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper),
                         alpha = 0.15, colour = NA, step = "hv") +
    ggplot2::geom_step(linewidth = 1) +
    ggplot2::scale_colour_manual(values = c("对照组 (0)" = "#2166AC", "干预组 (1)" = "#B2182B")) +
    ggplot2::scale_fill_manual(values = c("对照组 (0)" = "#2166AC", "干预组 (1)" = "#B2182B")) +
    ggplot2::ylim(0, 1) +
    ggplot2::labs(title = title, subtitle = subtitle, x = x_label, y = y_label,
                  colour = NULL, fill = NULL) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(legend.position = "top",
                   plot.title = ggplot2::element_text(face = "bold"))
}
