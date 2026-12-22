# 标准化均数差（SMD）与 Love plot
# 定义：连续/二分类 SMD = (mean1 - mean0) / sqrt((var1 + var0)/2)
# 多分类变量按每个水平展开为哑变量分别计算（与 cobalt 的展示一致）。

weighted_mean <- function(x, w = NULL) {
  if (is.null(w)) return(mean(x, na.rm = TRUE))
  keep <- !is.na(x) & !is.na(w)
  sum(w[keep] * x[keep]) / sum(w[keep])
}

weighted_var <- function(x, w = NULL) {
  if (is.null(w)) return(stats::var(x, na.rm = TRUE))
  keep <- !is.na(x) & !is.na(w)
  x <- x[keep]; w <- w[keep]
  mu <- sum(w * x) / sum(w)
  # 可靠性权重无偏估计
  denom <- sum(w) - sum(w^2) / sum(w)
  if (denom <= 0) return(NA_real_)
  sum(w * (x - mu)^2) / denom
}

smd_numeric <- function(x, treat, weights = NULL) {
  x1 <- x[treat == 1]; x0 <- x[treat == 0]
  w1 <- if (is.null(weights)) NULL else weights[treat == 1]
  w0 <- if (is.null(weights)) NULL else weights[treat == 0]
  m1 <- weighted_mean(x1, w1); m0 <- weighted_mean(x0, w0)
  v1 <- weighted_var(x1, w1); v0 <- weighted_var(x0, w0)
  pooled <- sqrt((v1 + v0) / 2)
  if (is.na(pooled) || pooled == 0) return(NA_real_)
  (m1 - m0) / pooled
}

# 把协变量展开成数值矩阵列：连续原样，分类按水平展开（保留全部水平便于平衡诊断）
expand_covariates <- function(df, covariates, categorical = character(0)) {
  cols <- list()
  meta <- list()
  for (v in covariates) {
    x <- df[[v]]
    if (v %in% categorical || is.character(x) || is.factor(x)) {
      f <- factor(x)
      for (lev in levels(f)) {
        nm <- paste0(v, "=", lev)
        cols[[nm]] <- as.integer(f == lev)
        meta[[nm]] <- data.frame(variable = v, level = lev, type = "categorical",
                                 stringsAsFactors = FALSE)
      }
    } else {
      cols[[v]] <- suppressWarnings(as.numeric(x))
      meta[[v]] <- data.frame(variable = v, level = "", type = "continuous",
                              stringsAsFactors = FALSE)
    }
  }
  list(matrix = as.data.frame(cols, check.names = FALSE),
       meta = do.call(rbind, meta))
}

#' PS 前后 SMD 表
#' @param before 匹配/加权前数据（完整病例）
#' @param after  匹配后数据（PSM）或同一批数据（IPTW，配合 weights_after）
#' @param treat_var 分组变量名（0/1 或两水平标签）
smd_table <- function(before, after = NULL, treat_var, covariates,
                      categorical = character(0),
                      weights_before = NULL, weights_after = NULL) {
  treat_b <- as_binary01(before[[treat_var]], treat_var)
  exp_b <- expand_covariates(before, covariates, categorical)
  smd_before <- vapply(names(exp_b$matrix), function(nm) {
    smd_numeric(exp_b$matrix[[nm]], treat_b, weights_before)
  }, numeric(1))

  out <- data.frame(
    variable = exp_b$meta$variable,
    level = exp_b$meta$level,
    type = exp_b$meta$type,
    smd_before = unname(smd_before),
    abs_smd_before = abs(unname(smd_before)),
    stringsAsFactors = FALSE
  )

  if (!is.null(after)) {
    treat_a <- as_binary01(after[[treat_var]], treat_var)
    exp_a <- expand_covariates(after, covariates, categorical)
    # 分类水平以 before 为准，after 缺失的水平 SMD 记 NA 并提示
    smd_after <- vapply(names(exp_b$matrix), function(nm) {
      if (!nm %in% names(exp_a$matrix)) return(NA_real_)
      smd_numeric(exp_a$matrix[[nm]], treat_a, weights_after)
    }, numeric(1))
    out$smd_after <- unname(smd_after)
    out$abs_smd_after <- abs(unname(smd_after))
    out$balanced_after <- ifelse(is.na(out$abs_smd_after), NA, out$abs_smd_after <= 0.1)
  }
  out$balanced_before <- ifelse(is.na(out$abs_smd_before), NA, out$abs_smd_before <= 0.1)
  rownames(out) <- NULL
  out
}

smd_warnings <- function(smd_df) {
  warns <- character(0)
  if ("abs_smd_after" %in% names(smd_df)) {
    bad <- smd_df[!is.na(smd_df$abs_smd_after) & smd_df$abs_smd_after > 0.1, ]
    if (nrow(bad)) {
      warns <- c(warns, sprintf(
        "PS 后仍有 %d 个协变量水平 |SMD| > 0.1（最大 %.3f：%s%s）。建议调整混杂变量、卡钳值或改用 IPTW 后重算；也可继续，但须在论文中报告残余不平衡并做回归调整。",
        nrow(bad), max(bad$abs_smd_after), bad$variable[which.max(bad$abs_smd_after)],
        ifelse(bad$level[which.max(bad$abs_smd_after)] == "", "",
               paste0("=", bad$level[which.max(bad$abs_smd_after)]))))
    }
    if (anyNA(smd_df$abs_smd_after)) {
      warns <- c(warns, "部分分类水平在匹配后消失（该水平无样本），其 SMD 无法计算，请检查稀有水平是否应合并。")
    }
  }
  warns
}

#' Love plot（ggplot2）
love_plot <- function(smd_df, title = "协变量平衡（Love plot）") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Love plot 需要 ggplot2 包")
  label <- ifelse(smd_df$level == "", smd_df$variable,
                  paste0(smd_df$variable, " = ", smd_df$level))
  long <- data.frame(
    label = label,
    stage = "PS 前",
    abs_smd = smd_df$abs_smd_before,
    stringsAsFactors = FALSE
  )
  if ("abs_smd_after" %in% names(smd_df)) {
    long <- rbind(long, data.frame(label = label, stage = "PS 后",
                                   abs_smd = smd_df$abs_smd_after,
                                   stringsAsFactors = FALSE))
  }
  long <- long[!is.na(long$abs_smd), ]
  # 按 PS 前 |SMD| 从大到小排序
  ord <- order(smd_df$abs_smd_before)
  long$label <- factor(long$label, levels = unique(label[ord]))
  long$stage <- factor(long$stage, levels = c("PS 前", "PS 后"))

  ggplot2::ggplot(long, ggplot2::aes(x = abs_smd, y = label, colour = stage)) +
    ggplot2::geom_vline(xintercept = 0.1, linetype = "dashed", colour = "red") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
    ggplot2::geom_point(size = 2.6, alpha = 0.9) +
    ggplot2::scale_colour_manual(values = c("PS 前" = "#B2182B", "PS 后" = "#2166AC")) +
    ggplot2::labs(title = title, x = "|SMD|（虚线 = 0.1 平衡阈值）", y = NULL,
                  colour = NULL) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(legend.position = "top",
                   plot.title = ggplot2::element_text(face = "bold"))
}
