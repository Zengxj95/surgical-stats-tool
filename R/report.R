# 可复现报告：HTML（自包含，图片 base64 内嵌）与 Word（officer，可选）

html_table <- function(df, digits = 3) {
  if (is.null(df) || !nrow(df)) return("<p>（无数据）</p>")
  fmt <- function(x) {
    if (is.numeric(x)) {
      ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits))
    } else {
      escape_html(ifelse(is.na(x), "—", as.character(x)))
    }
  }
  header <- paste0("<th>", escape_html(names(df)), "</th>", collapse = "")
  rows <- apply(df, 1, function(r) {
    cells <- vapply(seq_along(r), function(i) {
      val <- if (is.numeric(df[[i]])) fmt(as.numeric(r[i])) else escape_html(r[i])
      paste0("<td>", val, "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  })
  paste0("<table><thead><tr>", header, "</tr></thead><tbody>",
         paste(rows, collapse = "\n"), "</tbody></table>")
}

embed_png <- function(path, alt = "") {
  if (is.null(path) || !file.exists(path)) return("")
  raw <- readBin(path, "raw", file.info(path)$size)
  b64 <- if (requireNamespace("base64enc", quietly = TRUE)) {
    base64enc::base64encode(raw)
  } else if (requireNamespace("openssl", quietly = TRUE)) {
    openssl::base64_encode(raw)
  } else {
    return(sprintf("<p>（图片 %s 未内嵌：缺少 base64enc 包）</p>", escape_html(alt)))
  }
  sprintf('<img alt="%s" style="max-width:100%%" src="data:image/png;base64,%s">',
          escape_html(alt), b64)
}

#' @param results list，含 data_summary, params, smd, outcomes, survival,
#'   love_plot_png, km_plot_png, warnings, seed
generate_html_report <- function(results, file, title = "外科临床研究统计分析报告") {
  info <- session_summary(seed = results$seed %||% NA)
  warnings_html <- if (length(results$warnings)) {
    paste0("<div class='warn'><strong>警告与限制</strong><ul>",
           paste0("<li>", escape_html(results$warnings), "</li>", collapse = ""),
           "</ul></div>")
  } else ""
  params_html <- if (!is.null(results$params)) {
    items <- vapply(names(results$params), function(nm) {
      sprintf("<li><strong>%s</strong>：%s</li>", escape_html(nm),
              escape_html(paste(results$params[[nm]], collapse = ", ")))
    }, character(1))
    paste0("<ul>", paste(items, collapse = ""), "</ul>")
  } else "<p>（无）</p>"

  survival_html <- ""
  if (!is.null(results$survival)) {
    sv <- results$survival
    survival_html <- paste0(
      "<h2>远期生存分析</h2>",
      sprintf("<p>事件变量 %s，时间变量 %s，队列 %s；n=%d，事件数=%d；log-rank p=%s。</p>",
              escape_html(sv$event_var), escape_html(sv$time_var),
              escape_html(sv$cohort), sv$n, sv$events,
              ifelse(is.na(sv$logrank$p_value), "—（加权队列）", fmt_p(sv$logrank$p_value))),
      embed_png(results$km_plot_png, "KM curve"),
      "<h3>中位生存时间</h3>", html_table(sv$median_table, 2),
      "<h3>Cox 回归</h3>", html_table(sv$cox_table, 3),
      "<h3>风险人数表</h3>", html_table(sv$risk_table, 3),
      if (!is.null(sv$ph_table)) paste0("<h3>比例风险假设检验（Schoenfeld）</h3>",
                                        html_table(sv$ph_table, 3)) else ""
    )
  }

  html <- paste0(
    "<!DOCTYPE html><html lang='zh-CN'><head><meta charset='utf-8'>",
    "<title>", escape_html(title), "</title><style>",
    "body{font-family:-apple-system,'PingFang SC','Microsoft YaHei',sans-serif;",
    "max-width:960px;margin:32px auto;padding:0 20px;line-height:1.65;color:#1a1a1a}",
    "table{border-collapse:collapse;width:100%;margin:12px 0;font-size:13px}",
    "th,td{border:1px solid #ccc;padding:5px 8px;text-align:left}",
    "th{background:#eef3f8}.warn{background:#fff4e5;border:1px solid #e0a800;",
    "padding:12px 16px;border-radius:6px}.disclaimer{background:#f5f5f5;",
    "padding:12px 16px;border-radius:6px;font-size:13px;color:#444}",
    "</style></head><body>",
    "<h1>", escape_html(title), "</h1>",
    sprintf("<p>生成时间：%s<br>随机种子：%s<br>R 版本：%s</p>",
            info$date, info$seed, escape_html(info$r_version)),
    "<h2>数据概况</h2><p>", escape_html(results$data_summary %||% "（无）"), "</p>",
    "<h2>分析参数</h2>", params_html,
    warnings_html,
    "<h2>协变量平衡（SMD）</h2>",
    embed_png(results$love_plot_png, "Love plot"),
    html_table(results$smd, 3),
    "<h2>结局统计分析</h2>", html_table(results$outcomes, 3),
    survival_html,
    "<h2>软件版本</h2>", html_table(info$packages, 3),
    "<div class='disclaimer'><strong>声明：</strong>本报告由外科临床研究在线统计工具自动生成，",
    "仅用于科研统计辅助，不替代统计师审核与伦理审查。所有数值均来自用户上传数据；",
    "倾向评分方法只能平衡已测量混杂，未测量混杂仍可能导致偏倚。</div>",
    "</body></html>"
  )
  writeLines(html, file, useBytes = TRUE)
  invisible(file)
}

#' Word 报告（需要 officer + flextable；未安装时给出明确提示）
generate_docx_report <- function(results, file, title = "外科临床研究统计分析报告") {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("Word 报告需要 officer 与 flextable 包，请安装后重试，或改用 HTML 报告。")
  }
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, title, style = "heading 1")
  doc <- officer::body_add_par(doc, results$data_summary %||% "", style = "Normal")
  add_table <- function(doc, df, heading) {
    if (is.null(df) || !nrow(df)) return(doc)
    doc <- officer::body_add_par(doc, heading, style = "heading 2")
    ft <- flextable::flextable(df)
    ft <- flextable::autofit(ft)
    officer::body_add_flextable(doc, ft)
  }
  doc <- add_table(doc, results$smd, "协变量平衡（SMD）")
  doc <- add_table(doc, results$outcomes, "结局统计分析")
  if (!is.null(results$survival)) {
    doc <- add_table(doc, results$survival$cox_table, "Cox 回归")
    doc <- add_table(doc, results$survival$median_table, "中位生存时间")
  }
  doc <- officer::body_add_par(
    doc,
    "声明：本报告仅用于科研统计辅助，不替代统计师审核与伦理审查。",
    style = "Normal")
  print(doc, target = file)
  invisible(file)
}
