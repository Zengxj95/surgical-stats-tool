# v2.0 投稿图表：英文三线表（基线 Table 1 / 手术结局 Table 2）与英文投稿图
# 三线表规范：顶线、表头下线、底线，无竖线；Word 导出用 flextable + officer，
# 字体 Times New Roman。英文图：theme_classic、300 dpi、单栏/双栏宽度预设，
# 支持 PNG / TIFF / PDF。

# ---------- 英文变量标签 ----------
pub_label <- function(var, categorical = FALSE) {
  key <- tolower(var)
  labels <- c(
    age = "Age (years)", sex = "Sex", bmi = "BMI (kg/m²)",
    asa_score = "ASA physical status", hepatitis = "Hepatitis B",
    cirrhosis = "Liver cirrhosis", child_pugh = "Child-Pugh class",
    afp = "AFP elevated", afp_high = "AFP elevated",
    pivka_ii = "PIVKA-II elevated", pivka_high = "PIVKA-II elevated",
    tbil = "Total bilirubin (µmol/L)", alt = "ALT (U/L)",
    alb = "Albumin (g/L)", hb = "Hemoglobin (g/L)",
    plt = "Platelet count (×10⁹/L)", pt = "Prothrombin time (s)",
    pta = "Prothrombin activity (%)",
    tumor_size = "Tumor size category", tumor_size_large = "Tumor size >5 cm",
    tumor_number = "Tumor number", differentiated_degree = "Tumor differentiation",
    differentiation = "Tumor differentiation", mvi = "Microvascular invasion",
    operation_time = "Operative time (min)", conversion = "Conversion to open surgery",
    blood_loss = "Intraoperative blood loss (mL)",
    transfusion = "Intraoperative transfusion",
    intraoperative_blood_transfusion = "Intraoperative transfusion",
    intraoperative_incidents_2 = "Intraoperative incidents",
    r0 = "R0 resection",
    wound_infection = "Wound infection",
    intra_abdominal_bleeding = "Intra-abdominal bleeding",
    pneumonia = "Pneumonia", pleural_effusion = "Pleural effusion",
    ascites = "Ascites", liver_failure = "Post-hepatectomy liver failure",
    bile_leak = "Bile leak", bile_leak_grade = "Bile leak grade",
    complication = "Overall complications",
    cd_grade = "Clavien-Dindo grade", cd_grade_ge2 = "Clavien-Dindo grade ≥II",
    hospital_stay = "Postoperative hospital stay (days)",
    readmission = "Readmission", tols = "Textbook outcome (TOLS)",
    event = "Event", recurrence = "Recurrence"
  )
  if (key == "bmi" && categorical) return("BMI category")
  if (key %in% names(labels)) return(unname(labels[key]))
  # POD1_ALT 等术后化验
  m <- regmatches(var, regexec("^POD([0-9]+)_(.+)$", var))[[1]]
  if (length(m) == 3) {
    base <- pub_label(m[3])
    return(sprintf("%s on POD %s", sub(" \\(.*\\)$", "", base), m[2]))
  }
  pretty <- gsub("_", " ", var)
  paste0(toupper(substr(pretty, 1, 1)), substr(pretty, 2, nchar(pretty)))
}

pub_level_label <- function(var, level) {
  key <- tolower(var)
  if (key == "sex") {
    if (as.character(level) == "1") return("Male")
    if (as.character(level) == "2") return("Female")
  }
  if (key %in% c("child_pugh")) return(paste("Class", level))
  as.character(level)
}

# 按量级自适应小数位
pub_digits <- function(x) {
  ax <- abs(stats::median(x, na.rm = TRUE))
  if (is.na(ax)) 1 else if (ax >= 100) 0 else if (ax >= 10) 1 else 2
}

fmt_mean_sd <- function(x, w = NULL, digits = NULL) {
  x <- x[!is.na(x)]
  if (!length(x)) return("—")
  if (is.null(digits)) digits <- pub_digits(x)
  if (is.null(w)) {
    sprintf(paste0("%.", digits, "f ± %.", digits, "f"), mean(x), stats::sd(x))
  } else {
    sprintf(paste0("%.", digits, "f ± %.", digits, "f"),
            weighted_mean(x, w), sqrt(weighted_var(x, w)))
  }
}

fmt_median_iqr <- function(x, digits = NULL) {
  x <- x[!is.na(x)]
  if (!length(x)) return("—")
  if (is.null(digits)) digits <- pub_digits(x)
  qs <- stats::quantile(x, c(0.25, 0.5, 0.75), names = FALSE)
  sprintf(paste0("%.", digits, "f (%.", digits, "f, %.", digits, "f)"),
          qs[2], qs[1], qs[3])
}

fmt_n_pct <- function(n, denom, weighted_pct = NULL) {
  if (!is.null(weighted_pct)) return(sprintf("%.1f%%", weighted_pct))
  if (denom == 0) return("—")
  sprintf("%d (%.1f%%)", n, 100 * n / denom)
}

# ---------- Table 1：基线三线表 ----------
#' @return list(table, title, footnote, section_rows, n_*)
make_baseline_table <- function(df, group_var, covariates,
                                categorical = character(0), weights = NULL,
                                cohort = "original",
                                control_label = "Control",
                                treated_label = "Treatment",
                                include_p = TRUE, include_smd = TRUE) {
  covariates <- intersect(covariates, names(df))
  if (!length(covariates)) stop("请至少选择 1 个基线协变量。")
  treat <- as_binary01(df[[group_var]], group_var)
  weighted <- !is.null(weights) && !all(weights == 1)
  n_all <- nrow(df); n0 <- sum(treat == 0); n1 <- sum(treat == 1)

  smd_df <- smd_table(df, df, group_var, covariates, categorical,
                      weights_after = if (weighted) weights else NULL)
  smd_value <- function(var, level = "") {
    hit <- smd_df[smd_df$variable == var & smd_df$level == level, ]
    val <- if (weighted) hit$smd_after else hit$smd_before
    if (!length(val) || is.na(val[1])) NA_real_ else abs(val[1])
  }

  rows <- list(); section_rows <- integer(0)
  add_row <- function(characteristic, overall, control, treated, smd, p) {
    rows[[length(rows) + 1]] <<- data.frame(
      Characteristic = characteristic, Overall = overall,
      Control = control, Treatment = treated,
      SMD = if (is.na(smd)) "" else sprintf("%.3f", smd),
      `P value` = if (is.na(p)) "" else fmt_p(p),
      check.names = FALSE, stringsAsFactors = FALSE)
  }

  for (v in covariates) {
    is_cat <- v %in% categorical || is.character(df[[v]]) || is.factor(df[[v]])
    x <- df[[v]]
    if (!is_cat) {
      y <- suppressWarnings(as.numeric(x))
      normal <- is_approximately_normal(y)
      fmt <- if (normal) fmt_mean_sd else function(z, w = NULL) fmt_median_iqr(z)
      overall <- fmt(y, if (weighted) weights else NULL)
      control <- fmt(y[treat == 0], if (weighted) weights[treat == 0] else NULL)
      treated <- fmt(y[treat == 1], if (weighted) weights[treat == 1] else NULL)
      p <- if (include_p) {
        tryCatch(analyze_continuous_outcome(df, group_var, v, weights)$p_value,
                 error = function(e) NA_real_)
      } else NA_real_
      label <- sprintf("%s, %s", pub_label(v),
                       if (normal) "mean ± SD" else "median (IQR)")
      add_row(label, overall, control, treated, smd_value(v), p)
    } else {
      levels_v <- sort(unique(x[!is.na(x)]), method = "radix")
      p <- if (include_p) {
        tryCatch(analyze_categorical_outcome(df, group_var, v, weights)$p_value,
                 error = function(e) NA_real_)
      } else NA_real_
      if (length(levels_v) == 2) {
        pos <- levels_v[2]
        cell <- function(idx) {
          if (weighted) {
            fmt_n_pct(NULL, NULL, 100 * sum(weights[idx & x == pos], na.rm = TRUE) /
                        sum(weights[idx & !is.na(x)]))
          } else {
            fmt_n_pct(sum(idx & x == pos, na.rm = TRUE), sum(idx & !is.na(x)))
          }
        }
        add_row(sprintf("%s, n (%%)", pub_label(v, categorical = TRUE)),
                cell(rep(TRUE, n_all)), cell(treat == 0), cell(treat == 1),
                smd_value(v, as.character(pos)), p)
      } else {
        section_rows <- c(section_rows, length(rows) + 1)
        smd_max <- max(vapply(levels_v, function(lev) {
          val <- smd_value(v, as.character(lev))
          if (is.na(val)) 0 else val
        }, numeric(1)))
        add_row(sprintf("%s, n (%%)", pub_label(v, categorical = TRUE)),
                "", "", "", smd_max, p)
        for (lev in levels_v) {
          cell <- function(idx) {
            if (weighted) {
              fmt_n_pct(NULL, NULL, 100 * sum(weights[idx & x == lev], na.rm = TRUE) /
                          sum(weights[idx & !is.na(x)]))
            } else {
              fmt_n_pct(sum(idx & x == lev, na.rm = TRUE), sum(idx & !is.na(x)))
            }
          }
          add_row(paste0("    ", pub_level_label(v, lev)),
                  cell(rep(TRUE, n_all)), cell(treat == 0), cell(treat == 1),
                  smd_value(v, as.character(lev)), NA_real_)
        }
      }
    }
  }
  tbl <- do.call(rbind, rows)
  names(tbl)[3] <- sprintf("%s (n = %d)", control_label, n0)
  names(tbl)[4] <- sprintf("%s (n = %d)", treated_label, n1)
  names(tbl)[2] <- sprintf("Overall (n = %d)", n_all)
  if (!include_smd) tbl$SMD <- NULL
  if (!include_p) tbl[["P value"]] <- NULL

  cohort_en <- switch(cohort, original = "before matching/weighting",
                      psm = "after propensity score matching",
                      iptw = "after inverse probability of treatment weighting",
                      cohort)
  footnote <- paste0(
    "Values are mean ± SD, median (IQR), or n (%). ",
    if (weighted) "Percentages and summaries are weighted (IPTW). " else "",
    if (include_smd) "SMD, standardized mean difference; |SMD| ≤ 0.1 indicates good balance. " else "",
    "Denominators exclude missing values.")
  list(table = tbl, section_rows = section_rows,
       title = sprintf("Table 1. Baseline characteristics %s", cohort_en),
       footnote = footnote, n_overall = n_all, n_control = n0, n_treated = n1)
}

# ---------- Table 2：手术结局三线表 ----------
outcome_section <- function(var) {
  key <- tolower(var)
  intra <- c("operation_time", "conversion", "blood_loss", "transfusion",
             "intraoperative_blood_transfusion", "intraoperative_incidents_2", "r0")
  recovery <- c("hospital_stay", "readmission", "tols")
  if (key %in% intra) return("Intraoperative outcomes")
  if (key %in% recovery) return("Recovery outcomes")
  "Postoperative outcomes"
}

#' @param outcome_types 命名向量 categorical/continuous
make_outcome_table <- function(df, group_var, outcome_types, weights = NULL,
                               cohort = "original",
                               control_label = "Control",
                               treated_label = "Treatment",
                               adjust_covariates = character(0),
                               categorical_covariates = character(0)) {
  if (!length(outcome_types)) stop("请至少选择 1 个结局变量。")
  treat <- as_binary01(df[[group_var]], group_var)
  weighted <- !is.null(weights) && !all(weights == 1)
  n0 <- sum(treat == 0); n1 <- sum(treat == 1)
  analysis <- analyze_outcomes(df, group_var, outcome_types, weights = weights,
                               cohort = cohort,
                               adjust_covariates = adjust_covariates,
                               categorical_covariates = categorical_covariates)

  rows <- list(); section_rows <- integer(0); current_section <- ""
  add_row <- function(outcome, control, treated, effect, p) {
    rows[[length(rows) + 1]] <<- data.frame(
      Outcome = outcome, Control = control, Treatment = treated,
      `Effect estimate (95% CI)` = effect,
      `P value` = if (is.na(p)) "" else fmt_p(p),
      check.names = FALSE, stringsAsFactors = FALSE)
  }

  # 按分节排序，保持节内原顺序
  section_order <- c("Intraoperative outcomes", "Postoperative outcomes",
                     "Recovery outcomes")
  ordered <- names(outcome_types)[order(match(
    vapply(names(outcome_types), outcome_section, character(1)), section_order))]

  for (v in ordered) {
    section <- outcome_section(v)
    if (section != current_section) {
      current_section <- section
      section_rows <- c(section_rows, length(rows) + 1)
      add_row(section, "", "", "", NA_real_)
    }
    res <- analysis[analysis$outcome == v, ]
    x <- df[[v]]
    if (outcome_types[[v]] == "continuous") {
      y <- suppressWarnings(as.numeric(x))
      normal <- is_approximately_normal(y)
      fmt <- if (normal) fmt_mean_sd else function(z, w = NULL) fmt_median_iqr(z)
      control <- fmt(y[treat == 0], if (weighted) weights[treat == 0] else NULL)
      treated <- fmt(y[treat == 1], if (weighted) weights[treat == 1] else NULL)
      effect_prefix <- if (grepl("Hodges", res$effect_label)) "Median diff." else "Mean diff."
      effect <- sprintf("%s %.2f (%.2f to %.2f)", effect_prefix,
                        res$effect, res$ci_low, res$ci_high)
      add_row(sprintf("%s, %s", pub_label(v),
                      if (normal) "mean ± SD" else "median (IQR)"),
              control, treated, effect, res$p_value)
    } else {
      levels_v <- sort(unique(x[!is.na(x)]), method = "radix")
      if (length(levels_v) == 2) {
        pos <- levels_v[2]
        cell <- function(idx) {
          if (weighted) {
            fmt_n_pct(NULL, NULL, 100 * sum(weights[idx & x == pos], na.rm = TRUE) /
                        sum(weights[idx & !is.na(x)]))
          } else {
            fmt_n_pct(sum(idx & x == pos, na.rm = TRUE), sum(idx & !is.na(x)))
          }
        }
        effect <- sprintf("OR %.2f (%.2f to %.2f)",
                          res$effect, res$ci_low, res$ci_high)
        add_row(sprintf("%s, n (%%)", pub_label(v, categorical = TRUE)),
                cell(treat == 0), cell(treat == 1), effect, res$p_value)
      } else {
        add_row(sprintf("%s, n (%%)", pub_label(v, categorical = TRUE)),
                "", "", "—", res$p_value)
        for (lev in levels_v) {
          cell <- function(idx) {
            if (weighted) {
              fmt_n_pct(NULL, NULL, 100 * sum(weights[idx & x == lev], na.rm = TRUE) /
                          sum(weights[idx & !is.na(x)]))
            } else {
              fmt_n_pct(sum(idx & x == lev, na.rm = TRUE), sum(idx & !is.na(x)))
            }
          }
          add_row(paste0("    ", pub_level_label(v, lev)),
                  cell(treat == 0), cell(treat == 1), "", NA_real_)
        }
      }
    }
  }
  tbl <- do.call(rbind, rows)
  names(tbl)[2] <- sprintf("%s (n = %d)", control_label, n0)
  names(tbl)[3] <- sprintf("%s (n = %d)", treated_label, n1)
  cohort_en <- switch(cohort, original = "in the original cohort",
                      psm = "in the propensity score-matched cohort",
                      iptw = "in the IPTW-weighted cohort", cohort)
  footnote <- paste0(
    "Values are mean ± SD, median (IQR), or n (%). ",
    "OR, odds ratio (treatment vs control); ",
    if (length(adjust_covariates)) "effects are adjusted for baseline covariates. " else "",
    if (weighted) "Percentages are weighted; effects from weighted regression. " else "",
    "Denominators exclude missing values.")
  list(table = tbl, section_rows = section_rows, analysis = analysis,
       title = sprintf("Table 2. Surgical outcomes %s", cohort_en),
       footnote = footnote, n_control = n0, n_treated = n1)
}

# ---------- 三线表渲染：flextable / HTML / Word ----------
three_line_flextable <- function(tbl, section_rows = integer(0),
                                 font_size = 10) {
  if (!requireNamespace("flextable", quietly = TRUE)) {
    stop("三线表 Word 导出需要 flextable 包，请运行 scripts/install_packages.R")
  }
  ft <- flextable::flextable(tbl)
  ft <- flextable::border_remove(ft)
  thick <- officer::fp_border(width = 1.5)
  thin <- officer::fp_border(width = 0.75)
  ft <- flextable::hline_top(ft, border = thick, part = "header")
  ft <- flextable::hline_bottom(ft, border = thin, part = "header")
  ft <- flextable::hline_bottom(ft, border = thick, part = "body")
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = font_size, part = "all")
  ft <- flextable::bold(ft, part = "header")
  if (length(section_rows)) ft <- flextable::bold(ft, i = section_rows, j = 1)
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  if (ncol(tbl) > 1) {
    ft <- flextable::align(ft, j = 2:ncol(tbl), align = "center", part = "all")
  }
  ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
  flextable::autofit(ft)
}

#' 把一个或多个三线表导出为 Word（标题 + 表 + 脚注）
#' @param tables list of make_baseline_table / make_outcome_table results
export_three_line_docx <- function(tables, file) {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("Word 三线表需要 officer 与 flextable 包，请运行 scripts/install_packages.R")
  }
  if (!is.null(tables$table)) tables <- list(tables)
  doc <- officer::read_docx()
  for (i in seq_along(tables)) {
    tb <- tables[[i]]
    doc <- officer::body_add_par(doc, tb$title, style = "heading 2")
    doc <- officer::body_add_flextable(
      doc, three_line_flextable(tb$table, tb$section_rows))
    doc <- officer::body_add_par(doc, tb$footnote, style = "Normal")
    if (i < length(tables)) doc <- officer::body_add_break(doc)
  }
  print(doc, target = file)
  invisible(file)
}

#' 网页预览用三线表 HTML
three_line_html <- function(tbl, title = "", footnote = "",
                            section_rows = integer(0)) {
  header <- paste0("<th style='border-top:1.5pt solid #000;",
                   "border-bottom:0.75pt solid #000;padding:4px 10px;",
                   "text-align:center'>", escape_html(names(tbl)), "</th>",
                   collapse = "")
  body_rows <- vapply(seq_len(nrow(tbl)), function(i) {
    cells <- vapply(seq_along(tbl), function(j) {
      style <- if (j == 1) "text-align:left" else "text-align:center"
      if (i %in% section_rows && j == 1) style <- paste0(style, ";font-weight:bold")
      sprintf("<td style='%s;padding:3px 10px'>%s</td>", style,
              escape_html(tbl[i, j]))
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  paste0(
    if (nzchar(title)) sprintf("<p style='font-weight:bold;margin:8px 0'>%s</p>",
                               escape_html(title)) else "",
    "<table style='border-collapse:collapse;border-bottom:1.5pt solid #000;",
    "font-family:Times New Roman,serif;font-size:14px'>",
    "<thead><tr>", header, "</tr></thead><tbody>",
    paste(body_rows, collapse = "\n"), "</tbody></table>",
    if (nzchar(footnote)) sprintf(
      "<p style='font-size:12px;color:#444;margin-top:4px'>%s</p>",
      escape_html(footnote)) else ""
  )
}

# ---------- 英文投稿图 ----------
theme_publication <- function(base_size = 11) {
  ggplot2::theme_classic(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", hjust = 0),
      axis.title = ggplot2::element_text(face = "bold"),
      legend.title = ggplot2::element_blank(),
      legend.position = "top",
      panel.grid.major.x = ggplot2::element_line(colour = "grey92"),
      plot.margin = ggplot2::margin(6, 10, 6, 6)
    )
}

#' 英文 Love plot
love_plot_en <- function(smd_df, method = "psm") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("绘图需要 ggplot2 包")
  label <- vapply(seq_len(nrow(smd_df)), function(i) {
    base <- pub_label(smd_df$variable[i], categorical = smd_df$type[i] == "categorical")
    if (smd_df$level[i] == "") base else paste0(base, ": ", smd_df$level[i])
  }, character(1))
  after_label <- switch(method, psm = "After matching", iptw = "After weighting",
                        "After adjustment")
  long <- data.frame(label = label, stage = "Before matching/weighting",
                     abs_smd = smd_df$abs_smd_before, stringsAsFactors = FALSE)
  if ("abs_smd_after" %in% names(smd_df)) {
    long <- rbind(long, data.frame(label = label, stage = after_label,
                                   abs_smd = smd_df$abs_smd_after,
                                   stringsAsFactors = FALSE))
  }
  long <- long[!is.na(long$abs_smd), ]
  ord <- order(smd_df$abs_smd_before)
  long$label <- factor(long$label, levels = unique(label[ord]))
  long$stage <- factor(long$stage,
                       levels = c("Before matching/weighting", after_label))
  ggplot2::ggplot(long, ggplot2::aes(x = abs_smd, y = label,
                                     colour = stage, shape = stage)) +
    ggplot2::geom_vline(xintercept = 0.1, linetype = "dashed", colour = "grey40") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey70") +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::scale_colour_manual(values = c("#B2182B", "#2166AC")) +
    ggplot2::labs(title = "Covariate balance", x = "Absolute standardized mean difference",
                  y = NULL) +
    theme_publication()
}

#' 英文 KM 曲线（可选风险人数表）
km_plot_en <- function(km_result, control_label = "Control",
                       treated_label = "Treatment", time_unit = "months",
                       risk_table = TRUE, title = "Kaplan–Meier survival curve") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("绘图需要 ggplot2 包")
  fit <- km_result$fit
  s <- summary(fit, extend = TRUE)
  group <- ifelse(grepl("=0$", s$strata), control_label, treated_label)
  plot_df <- data.frame(time = s$time, surv = s$surv, lower = s$lower,
                        upper = s$upper, group = group, stringsAsFactors = FALSE)
  start_df <- data.frame(time = 0, surv = 1, lower = 1, upper = 1,
                         group = unique(group), stringsAsFactors = FALSE)
  plot_df <- rbind(start_df, plot_df)
  plot_df <- plot_df[order(plot_df$group, plot_df$time), ]
  plot_df$group <- factor(plot_df$group, levels = c(control_label, treated_label))

  p_value <- km_result$logrank$p_value
  hr_row <- km_result$cox_table[1, ]
  annotation <- paste0(
    if (!is.na(p_value)) sprintf("Log-rank P = %s\n", fmt_p(p_value)) else "",
    sprintf("HR %.2f (95%% CI %.2f–%.2f)", hr_row$HR, hr_row$ci_low, hr_row$ci_high))

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = time, y = surv,
                                             colour = group, fill = group)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper),
                         alpha = 0.12, colour = NA, step = "hv") +
    ggplot2::geom_step(linewidth = 0.9) +
    ggplot2::scale_colour_manual(values = c("#2166AC", "#B2182B")) +
    ggplot2::scale_fill_manual(values = c("#2166AC", "#B2182B")) +
    ggplot2::ylim(0, 1) +
    ggplot2::annotate("text", x = max(plot_df$time) * 0.98, y = 0.92,
                      label = annotation, hjust = 1, vjust = 1, size = 3.6) +
    ggplot2::labs(title = title,
                  x = sprintf("Follow-up time (%s)", time_unit),
                  y = "Survival probability") +
    theme_publication()

  if (!risk_table || is.null(km_result$risk_table) ||
      !requireNamespace("gridExtra", quietly = TRUE)) {
    return(p)
  }
  rt <- km_result$risk_table
  rt$group <- ifelse(grepl("对照", rt$group), control_label, treated_label)
  rt$group <- factor(rt$group, levels = c(control_label, treated_label))
  risk_plot <- ggplot2::ggplot(rt, ggplot2::aes(x = time, y = group,
                                                 label = n_risk, colour = group)) +
    ggplot2::geom_text(size = 3.4) +
    ggplot2::scale_colour_manual(values = c("#2166AC", "#B2182B"), guide = "none") +
    ggplot2::labs(x = NULL, y = "No. at risk") +
    ggplot2::theme_classic(base_size = 10) +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.ticks.x = ggplot2::element_blank(),
                   axis.line = ggplot2::element_blank(),
                   legend.position = "none",
                   plot.margin = ggplot2::margin(0, 10, 6, 6))
  gridExtra::grid.arrange(p, risk_plot, ncol = 1, heights = c(3.2, 1))
}

#' 英文森林图（二分类结局 OR）
forest_plot_en <- function(analysis, title = "Treatment effect on binary outcomes") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("绘图需要 ggplot2 包")
  binary <- analysis[analysis$type == "计数资料" & is.finite(analysis$effect) &
                       analysis$effect > 0, ]
  if (!nrow(binary)) stop("没有可绘制的二分类结局（需先运行结局分析）。")
  binary$label <- vapply(binary$outcome, function(v) pub_label(v, categorical = TRUE),
                         character(1))
  binary$label <- factor(binary$label, levels = rev(binary$label))
  binary$text <- sprintf("%.2f (%.2f–%.2f), P = %s", binary$effect,
                         binary$ci_low, binary$ci_high, fmt_p(binary$p_value))
  ggplot2::ggplot(binary, ggplot2::aes(x = effect, y = label)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
    ggplot2::geom_errorbarh(ggplot2::aes(xmin = ci_low, xmax = ci_high),
                            height = 0.18, colour = "#2166AC") +
    ggplot2::geom_point(size = 2.6, colour = "#2166AC") +
    ggplot2::geom_text(ggplot2::aes(x = max(ci_high) * 1.35, label = text),
                       hjust = 0, size = 3.4) +
    ggplot2::scale_x_log10() +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(title = title, x = "Odds ratio (log scale)", y = NULL) +
    theme_publication() +
    ggplot2::theme(plot.margin = ggplot2::margin(6, 130, 6, 6))
}

#' 按期刊宽度预设保存投稿图
#' @param width_preset single=85mm, medium=120mm, double=170mm
save_publication_figure <- function(plot, file, format = c("png", "tiff", "pdf"),
                                    width_preset = c("double", "single", "medium"),
                                    height_mm = NULL, dpi = 300) {
  format <- match.arg(format)
  width_preset <- match.arg(width_preset)
  width_mm <- switch(width_preset, single = 85, medium = 120, double = 170)
  if (is.null(height_mm)) height_mm <- width_mm * 0.72
  args <- list(filename = file, plot = plot, width = width_mm,
               height = height_mm, units = "mm", dpi = dpi)
  if (format == "tiff") args$compression <- "lzw"
  do.call(ggplot2::ggsave, args)
  invisible(file)
}
