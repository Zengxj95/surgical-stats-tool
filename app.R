# 外科临床研究在线统计工具（R Shiny）
# 运行：Rscript scripts/run_app.R  或  shiny::runApp()
# 流程：模板下载 -> 数据上传校验 -> 变量选择 -> PSM/IPTW -> SMD 预览决策
#       -> 结局分析 -> 生存分析 -> 报告导出

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
})

# 兼容从任意工作目录启动：定位 app.R 所在目录
app_dir <- local({
  # 经 scripts/run_app.R 启动时 --file 指向启动脚本而非 app.R，
  # 只有当该目录下确实有 R/ 源码时才信任它，否则用工作目录
  # （shiny::runApp 以应用目录为工作目录 source app.R）。
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  cand <- if (length(file_arg)) {
    dirname(normalizePath(sub("^--file=", "", file_arg[1]), mustWork = FALSE))
  } else {
    normalizePath(".")
  }
  if (file.exists(file.path(cand, "R", "utils.R"))) cand else normalizePath(".")
})
for (f in c("utils.R", "validation.R", "smd.R", "propensity.R",
            "outcomes.R", "survival_analysis.R", "template.R", "report.R",
            "publication.R")) {
  source(file.path(app_dir, "R", f), encoding = "UTF-8")
}

options(shiny.maxRequestSize = 30 * 1024^2)  # 上传上限 30 MB

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "外科临床研究统计工具"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("1. 模板下载", tabName = "template", icon = icon("download")),
      menuItem("2. 数据上传与校验", tabName = "upload", icon = icon("upload")),
      menuItem("3. 变量选择", tabName = "variables", icon = icon("list-check")),
      menuItem("4. PSM / IPTW", tabName = "propensity", icon = icon("scale-balanced")),
      menuItem("5. SMD 预览与决策", tabName = "smd", icon = icon("chart-bar")),
      menuItem("6. 结局分析", tabName = "outcomes", icon = icon("table")),
      menuItem("7. 生存分析", tabName = "survival", icon = icon("chart-line")),
      menuItem("8. 报告导出", tabName = "report", icon = icon("file-export")),
      menuItem("9. 投稿图表 (v2)", tabName = "publication", icon = icon("newspaper"))
    ),
    hr(),
    div(style = "padding: 0 15px; font-size: 12px; color: #b8c7ce;",
        "仅用于科研统计辅助，不替代统计师审核与伦理审查。禁止上传可识别患者身份的信息。")
  ),
  dashboardBody(
    tabItems(
      # ---------- 1. 模板 ----------
      tabItem(tabName = "template",
        fluidRow(box(width = 12, title = "标准化 Excel 模板", status = "primary", solidHeader = TRUE,
          p("下载模板，在 data sheet 中一行一位患者填写（缺失留空，分组 0/1，事件 0/1，时间>0），",
            "dictionary sheet 是变量说明，instructions sheet 是填写规范。"),
          downloadButton("download_template", "下载 Excel 模板"),
          downloadButton("download_example", "下载合成示例数据"),
          actionButton("load_example", "一键载入示例数据体验", icon = icon("play"),
                       class = "btn-success"),
          hr(),
          h4("变量字典预览"),
          tableOutput("dictionary_preview")
        ))
      ),
      # ---------- 2. 上传 ----------
      tabItem(tabName = "upload",
        fluidRow(
          box(width = 5, title = "上传数据", status = "primary", solidHeader = TRUE,
            fileInput("upload_file", "选择 .xlsx / .xls / .csv 文件",
                      accept = c(".xlsx", ".xls", ".csv")),
            selectInput("missing_strategy", "缺失值处理策略",
                        choices = c("完整病例（默认）" = "complete",
                                    "多重插补（需 mice 包，探索性）" = "mice")),
            actionButton("clear_data", "清除当前数据", icon = icon("trash"),
                         class = "btn-warning"),
            helpText("上传文件仅在当前会话内存中使用，不落盘存储；关闭页面或点清除即释放。")
          ),
          box(width = 7, title = "校验结果", status = "info", solidHeader = TRUE,
            verbatimTextOutput("validation_text"),
            h4("分组分布"), verbatimTextOutput("group_text")
          )
        ),
        fluidRow(box(width = 12, title = "变量类型与缺失情况（请核对推断类型，尤其编码型变量）",
                     status = "info", solidHeader = TRUE,
                     tableOutput("type_table"))),
        fluidRow(box(width = 12, title = "数据预览（前 20 行）", status = "info",
                     solidHeader = TRUE, tableOutput("data_preview")))
      ),
      # ---------- 3. 变量选择 ----------
      tabItem(tabName = "variables",
        fluidRow(
          box(width = 6, title = "分组与基线变量", status = "primary", solidHeader = TRUE,
            selectInput("id_var", "患者ID变量", choices = NULL),
            selectInput("group_var", "分组变量（干预/暴露，二分类）", choices = NULL),
            selectizeInput("baseline_vars", "基线协变量（进入倾向评分模型）",
                           choices = NULL, multiple = TRUE),
            selectizeInput("categorical_vars", "其中按分类变量处理的基线变量",
                           choices = NULL, multiple = TRUE),
            helpText("注意：BMI 若编码为 1/2、肿瘤大小编码为 0/1，必须勾选为分类变量；",
                     "结局变量、术后变量不要放入基线协变量。")
          ),
          box(width = 6, title = "结局与远期变量", status = "primary", solidHeader = TRUE,
            selectInput("primary_outcome", "主要结局变量", choices = NULL),
            selectizeInput("count_outcomes", "计数资料结局（卡方/Fisher）",
                           choices = NULL, multiple = TRUE),
            selectizeInput("continuous_outcomes", "计量资料结局（t / Mann-Whitney）",
                           choices = NULL, multiple = TRUE),
            selectInput("event_var", "远期事件变量（1=发生，0=未发生）", choices = NULL),
            selectInput("time_var", "随访时间变量（>0）", choices = NULL),
            textInput("time_unit", "时间单位", value = "月")
          )
        ),
        fluidRow(box(width = 12, verbatimTextOutput("variable_check_text"),
                     actionButton("goto_propensity", "下一步：PSM / IPTW",
                                  class = "btn-primary")))
      ),
      # ---------- 4. 倾向评分 ----------
      tabItem(tabName = "propensity",
        fluidRow(
          box(width = 5, title = "方法与参数", status = "primary", solidHeader = TRUE,
            radioButtons("ps_method", "倾向评分方法",
                         choices = c("PSM 最近邻匹配" = "psm",
                                     "IPTW 逆概率加权" = "iptw",
                                     "不做 PS（原始队列）" = "none"),
                         selected = "psm"),
            conditionalPanel("input.ps_method == 'psm'",
              numericInput("match_ratio", "匹配比例 1 : k", value = 1, min = 1, max = 4, step = 1),
              numericInput("caliper", "卡钳值（× SD(logit PS)，默认 0.2）",
                           value = 0.2, min = 0.01, max = 1, step = 0.05)),
            conditionalPanel("input.ps_method == 'iptw'",
              radioButtons("estimand", "估计目标", choices = c("ATE", "ATT"), selected = "ATE"),
              checkboxInput("stabilized", "稳定化权重（ATE）", value = TRUE),
              checkboxInput("trim_weights", "权重截尾（1%–99% 分位数）", value = FALSE)),
            numericInput("seed", "随机种子", value = 20261222),
            actionButton("run_ps", "计算倾向评分", icon = icon("calculator"),
                         class = "btn-primary btn-lg")
          ),
          box(width = 7, title = "计算结果与诊断", status = "info", solidHeader = TRUE,
            verbatimTextOutput("ps_result_text"))
        )
      ),
      # ---------- 5. SMD ----------
      tabItem(tabName = "smd",
        fluidRow(
          box(width = 7, title = "Love plot（PS 前后 |SMD|）", status = "primary",
              solidHeader = TRUE,
              plotOutput("love_plot", height = "520px"),
              downloadButton("download_love_png", "下载 PNG"),
              downloadButton("download_love_pdf", "下载 PDF")),
          box(width = 5, title = "决策", status = "warning", solidHeader = TRUE,
            verbatimTextOutput("smd_decision_text"),
            actionButton("back_to_variables", "返回调整混杂变量并重算",
                         icon = icon("arrow-left"), class = "btn-warning btn-block"),
            br(),
            actionButton("continue_to_outcomes", "平衡可接受，继续结局分析",
                         icon = icon("arrow-right"), class = "btn-success btn-block"),
            helpText("|SMD| ≤ 0.1 通常视为平衡良好。未达标不强制阻止，但须在论文中报告并考虑回归调整。"))
        ),
        fluidRow(box(width = 12, title = "SMD 表", status = "info", solidHeader = TRUE,
                     tableOutput("smd_table"),
                     downloadButton("download_smd_csv", "下载 SMD 表 (CSV)")))
      ),
      # ---------- 6. 结局 ----------
      tabItem(tabName = "outcomes",
        fluidRow(
          box(width = 4, title = "分析设置", status = "primary", solidHeader = TRUE,
            radioButtons("outcome_cohort", "分析队列",
                         choices = c("原始队列" = "original",
                                     "PS 队列（PSM 匹配 / IPTW 加权）" = "ps"),
                         selected = "ps"),
            checkboxInput("adjust_regression", "多变量回归调整（用基线协变量）", value = FALSE),
            selectInput("adjust_p", "多重比较校正",
                        choices = c("不校正" = "none", "Benjamini-Hochberg (FDR)" = "BH")),
            actionButton("run_outcomes", "运行结局分析", class = "btn-primary btn-lg"),
            hr(),
            downloadButton("download_outcomes_csv", "下载结果 CSV"),
            downloadButton("download_outcomes_xlsx", "下载结果 Excel")
          ),
          box(width = 8, title = "结局统计表", status = "info", solidHeader = TRUE,
            verbatimTextOutput("outcome_note"),
            tableOutput("outcome_table"))
        )
      ),
      # ---------- 7. 生存 ----------
      tabItem(tabName = "survival",
        fluidRow(
          box(width = 4, title = "生存分析设置", status = "primary", solidHeader = TRUE,
            radioButtons("survival_cohort", "分析队列",
                         choices = c("原始队列" = "original",
                                     "PS 队列（PSM 匹配 / IPTW 加权）" = "ps"),
                         selected = "ps"),
            checkboxInput("cox_adjust", "多变量 Cox（调整基线协变量）", value = FALSE),
            actionButton("run_survival", "绘制 KM 曲线并拟合 Cox",
                         class = "btn-primary btn-lg"),
            hr(),
            downloadButton("download_km_png", "下载 KM 图 PNG"),
            downloadButton("download_km_pdf", "下载 KM 图 PDF")
          ),
          box(width = 8, title = "Kaplan-Meier 曲线", status = "info", solidHeader = TRUE,
            plotOutput("km_plot", height = "460px"),
            verbatimTextOutput("survival_text"))
        ),
        fluidRow(
          box(width = 6, title = "中位生存时间 / Cox 回归", status = "info",
              solidHeader = TRUE,
              tableOutput("median_table"), tableOutput("cox_table")),
          box(width = 6, title = "风险人数表 / PH 假设检验", status = "info",
              solidHeader = TRUE,
              tableOutput("risk_table"), tableOutput("ph_table"))
        )
      ),
      # ---------- 8. 报告 ----------
      tabItem(tabName = "report",
        fluidRow(box(width = 12, title = "可复现报告导出", status = "primary",
                     solidHeader = TRUE,
          p("报告包含数据概况、变量与 PS 参数、SMD 图与表、结局表、KM 图、Cox 结果、",
            "随机种子与软件版本。建议先完成前面各步再导出。"),
          downloadButton("download_report_html", "下载 HTML 报告", class = "btn-primary"),
          downloadButton("download_report_docx", "下载 Word 报告（需 officer）"),
          downloadButton("download_analysis_data", "下载分析队列数据 (CSV，含权重)"),
          hr(),
          verbatimTextOutput("report_status")
        ))
      ),
      # ---------- 9. 投稿图表 (v2) ----------
      tabItem(tabName = "publication",
        fluidRow(
          box(width = 4, title = "投稿图表设置", status = "primary", solidHeader = TRUE,
            textInput("pub_control_label", "对照组英文名", value = "Control"),
            textInput("pub_treated_label", "干预组英文名", value = "Treatment"),
            radioButtons("pub_cohort", "分析队列",
                         choices = c("原始队列" = "original",
                                     "PS 队列（PSM 匹配 / IPTW 加权）" = "ps"),
                         selected = "ps"),
            checkboxInput("pub_include_smd", "基线表包含 SMD 列", value = TRUE),
            checkboxInput("pub_include_p", "基线表包含 P 值列", value = TRUE),
            selectInput("pub_width", "图宽预设",
                        choices = c("双栏 170 mm" = "double",
                                    "1.5 栏 120 mm" = "medium",
                                    "单栏 85 mm" = "single"),
                        selected = "double"),
            selectInput("pub_format", "图格式",
                        choices = c("PNG (300 dpi)" = "png",
                                    "TIFF (300 dpi)" = "tiff",
                                    "PDF (矢量)" = "pdf"),
                        selected = "png"),
            helpText("三线表为英文 Table 1 / Table 2，Word 导出需 officer + flextable；",
                     "英文图含 Love plot、KM 曲线（含风险人数表）与二分类结局森林图。")
          ),
          box(width = 8, title = "三线表预览与导出", status = "info", solidHeader = TRUE,
            uiOutput("baseline_three_line"),
            hr(),
            uiOutput("outcome_three_line"),
            hr(),
            downloadButton("download_table1_docx", "Table 1 基线三线表 (Word)"),
            downloadButton("download_table2_docx", "Table 2 结局三线表 (Word)"),
            downloadButton("download_tables_docx", "Table 1+2 合并 (Word)"),
            downloadButton("download_tables_xlsx", "三线表数据 (Excel)")
          )
        ),
        fluidRow(
          box(width = 12, title = "英文投稿图", status = "info", solidHeader = TRUE,
            tabsetPanel(
              tabPanel("Love plot", plotOutput("love_plot_en", height = "520px"),
                       downloadButton("download_love_en", "下载英文 Love plot")),
              tabPanel("KM curve", plotOutput("km_plot_en", height = "520px"),
                       downloadButton("download_km_en", "下载英文 KM 图")),
              tabPanel("Forest plot", plotOutput("forest_plot_en", height = "460px"),
                       downloadButton("download_forest_en", "下载英文森林图"))
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  state <- reactiveValues(
    data = NULL, validation = NULL, ps = NULL,
    outcomes = NULL, survival = NULL, warnings = character(0)
  )

  notify_error <- function(e) {
    showNotification(conditionMessage(e), type = "error", duration = 12)
  }

  set_data <- function(df, source_label) {
    state$data <- df
    state$ps <- NULL; state$outcomes <- NULL; state$survival <- NULL
    state$warnings <- character(0)
    vars <- names(df)
    pick <- function(candidates, fallback = vars[1]) {
      hit <- intersect(candidates, vars)
      if (length(hit)) hit[1] else fallback
    }
    group_default <- pick(c("group", "treatment", "exposure", "分组"))
    id_default <- pick(c("patient_id", "ID", "id", "pid"))
    baseline_default <- intersect(default_baseline_vars(), vars)
    if (!length(baseline_default)) {
      baseline_default <- setdiff(vars, c(id_default, group_default))
    }
    categorical_default <- intersect(default_categorical_vars(), baseline_default)
    outcome_default <- intersect(default_outcome_vars(), vars)
    type_tbl <- infer_variable_types(df)
    count_default <- intersect(outcome_default,
                               type_tbl$variable[type_tbl$suggested_type %in% c("binary", "categorical")])
    continuous_default <- setdiff(outcome_default, count_default)

    updateSelectInput(session, "id_var", choices = vars, selected = id_default)
    updateSelectInput(session, "group_var", choices = vars, selected = group_default)
    updateSelectizeInput(session, "baseline_vars", choices = vars, selected = baseline_default)
    updateSelectizeInput(session, "categorical_vars", choices = vars, selected = categorical_default)
    updateSelectInput(session, "primary_outcome", choices = vars,
                      selected = if (length(outcome_default)) outcome_default[1] else vars[1])
    updateSelectizeInput(session, "count_outcomes", choices = vars, selected = count_default)
    updateSelectizeInput(session, "continuous_outcomes", choices = vars,
                         selected = continuous_default)
    # 无事件/时间列时默认"(无)"，避免误选首列触发假校验错误
    updateSelectInput(session, "event_var", choices = c("(无)" = "", vars),
                      selected = pick(c("event", "Recurrence", "recurrence", "death"),
                                      fallback = ""))
    updateSelectInput(session, "time_var", choices = c("(无)" = "", vars),
                      selected = pick(c("time_months", "RFS", "time", "Follow_up", "follow_up"),
                                      fallback = ""))
    showNotification(sprintf("已载入%s：%d 行 × %d 列", source_label, nrow(df), ncol(df)),
                     type = "message")
    updateTabItems(session, "tabs", "upload")
  }

  # ---- 模板页 ----
  output$dictionary_preview <- renderTable({
    dict <- clinical_dictionary()
    dict[, c("field", "chinese_name", "role", "type", "unit", "required")]
  })
  output$download_template <- downloadHandler(
    filename = function() "clinical_template.xlsx",
    content = function(file) generate_template(file)
  )
  output$download_example <- downloadHandler(
    filename = function() "example_synthetic.xlsx",
    content = function(file) {
      example_path <- file.path(app_dir, "data", "example.xlsx")
      if (file.exists(example_path)) {
        file.copy(example_path, file, overwrite = TRUE)
      } else {
        writexl::write_xlsx(list(data = generate_example_data(),
                                 dictionary = clinical_dictionary()), file)
      }
    }
  )
  observeEvent(input$load_example, {
    set_data(generate_example_data(), "合成示例数据")
  })

  # ---- 上传页 ----
  observeEvent(input$upload_file, {
    req(input$upload_file)
    tryCatch({
      df <- read_clinical_file(input$upload_file$datapath, input$upload_file$name)
      set_data(df, sprintf("文件 %s", input$upload_file$name))
    }, error = notify_error)
  })
  observeEvent(input$clear_data, {
    state$data <- NULL; state$validation <- NULL; state$ps <- NULL
    state$outcomes <- NULL; state$survival <- NULL; state$warnings <- character(0)
    showNotification("当前数据已清除。", type = "message")
  })

  current_validation <- reactive({
    req(state$data)
    validate_dataset(state$data, id_var = input$id_var, group_var = input$group_var,
                     event_var = input$event_var, time_var = input$time_var)
  })

  output$validation_text <- renderPrint({
    if (is.null(state$data)) { cat("尚未载入数据。请下载模板填写后上传，或一键载入示例数据。"); return() }
    v <- current_validation()
    cat(sprintf("样本量 n=%d，变量数 p=%d\n", v$n, v$p))
    if (length(v$errors)) {
      cat("\n【错误，必须修正】\n"); cat(paste0("- ", v$errors, collapse = "\n"), "\n")
    } else {
      cat("\n校验通过：无阻断性错误。\n")
    }
    if (length(v$warnings)) {
      cat("\n【警告】\n"); cat(paste0("- ", v$warnings, collapse = "\n"), "\n")
    }
  })
  output$group_text <- renderPrint({
    req(state$data, input$group_var)
    print(table(state$data[[input$group_var]], useNA = "ifany"))
  })
  output$type_table <- renderTable({
    req(state$data)
    infer_variable_types(state$data)
  })
  output$data_preview <- renderTable({
    req(state$data)
    utils::head(state$data, 20)
  })

  # ---- 变量页 ----
  output$variable_check_text <- renderPrint({
    if (is.null(state$data)) { cat("请先上传数据。"); return() }
    overlap <- intersect(input$count_outcomes, input$continuous_outcomes)
    baseline_outcome_overlap <- intersect(input$baseline_vars,
                                          c(input$count_outcomes, input$continuous_outcomes))
    cat(sprintf("分组：%s | 基线协变量 %d 个（分类 %d 个）| 计数结局 %d 个 | 计量结局 %d 个\n",
                input$group_var %||% "未选", length(input$baseline_vars),
                length(input$categorical_vars), length(input$count_outcomes),
                length(input$continuous_outcomes)))
    if (length(overlap)) {
      cat(sprintf("警告：%s 同时出现在计数与计量结局中，请只保留一处。\n",
                  paste(overlap, collapse = ", ")))
    }
    if (length(baseline_outcome_overlap)) {
      cat(sprintf("警告：%s 同时是基线协变量与结局变量，倾向评分协变量不应包含结局/术后变量。\n",
                  paste(baseline_outcome_overlap, collapse = ", ")))
    }
    if (!length(overlap) && !length(baseline_outcome_overlap)) cat("变量选择无冲突。\n")
  })
  observeEvent(input$goto_propensity, updateTabItems(session, "tabs", "propensity"))

  # ---- 倾向评分 ----
  analysis_data <- reactive({
    req(state$data)
    df <- state$data
    if (identical(input$missing_strategy, "mice")) {
      vars <- unique(c(input$baseline_vars, input$count_outcomes,
                       input$continuous_outcomes))
      df <- impute_with_mice(df, vars, seed = input$seed)
      # isolate 读，避免 reactive 自我失效导致重复插补
      state$warnings <- union(isolate(state$warnings), attr(df, "imputation_note"))
    }
    df
  })

  observeEvent(input$run_ps, {
    req(state$data)
    v <- validate_dataset(state$data, id_var = input$id_var,
                          group_var = input$group_var)
    if (length(v$errors)) {
      showNotification(paste("数据校验未通过：", v$errors[1]), type = "error", duration = 12)
      return()
    }
    tryCatch({
      withProgress(message = "正在计算倾向评分…", {
        state$ps <- run_propensity(
          analysis_data(), treat_var = input$group_var,
          covariates = input$baseline_vars,
          categorical = intersect(input$categorical_vars, input$baseline_vars),
          method = input$ps_method,
          ratio = input$match_ratio, caliper = input$caliper,
          estimand = input$estimand, stabilized = isTRUE(input$stabilized),
          trim = isTRUE(input$trim_weights), seed = input$seed
        )
      })
      state$warnings <- union(state$warnings, state$ps$warnings)
      showNotification("倾向评分计算完成，请查看 SMD 预览。", type = "message")
      updateTabItems(session, "tabs", "smd")
    }, error = notify_error)
  })

  output$ps_result_text <- renderPrint({
    if (is.null(state$ps)) { cat("尚未计算。选择方法与参数后点「计算倾向评分」。"); return() }
    ps <- state$ps; d <- ps$diagnostics
    cat(sprintf("方法：%s\n", toupper(ps$method)))
    cat(sprintf("完整病例：%d -> %d（剔除 %d）\n",
                d$n_before %||% NA, d$n_after %||% NA,
                ps$params$n_complete_case_dropped %||% 0))
    if (ps$method == "psm") {
      cat(sprintf("匹配：干预 %d/%d 例成功，对照 %d 例，1:%d，卡钳宽度(logit)=%.3f\n",
                  d$n_treated_after, d$n_treated_before, d$n_control_after,
                  d$ratio, d$caliper_width_logit))
    }
    if (ps$method == "iptw") {
      cat(sprintf(" estimand=%s，稳定化=%s，截尾=%s\n", d$estimand, d$stabilized, d$trim))
      cat("权重摘要：\n"); print(d$weight_summary)
      cat(sprintf("有效样本量 ESS：总 %.0f（干预 %.0f / 对照 %.0f），原始 n=%d\n",
                  d$ess_total, d$ess_treated, d$ess_control, d$n_before))
    }
    if (length(ps$warnings)) {
      cat("\n【警告】\n"); cat(paste0("- ", ps$warnings, collapse = "\n"), "\n")
    }
  })

  # ---- SMD ----
  love_plot_obj <- reactive({
    req(state$ps)
    love_plot(state$ps$smd)
  })
  output$love_plot <- renderPlot(love_plot_obj())
  output$smd_table <- renderTable({
    req(state$ps)
    tbl <- state$ps$smd
    tbl[, intersect(c("variable", "level", "type", "smd_before", "abs_smd_before",
                      "smd_after", "abs_smd_after", "balanced_after"), names(tbl))]
  }, digits = 3)
  output$smd_decision_text <- renderPrint({
    if (is.null(state$ps)) { cat("尚未计算倾向评分。"); return() }
    smd <- state$ps$smd
    cat(sprintf("PS 前最大 |SMD| = %.3f\n", max(smd$abs_smd_before, na.rm = TRUE)))
    if ("abs_smd_after" %in% names(smd)) {
      cat(sprintf("PS 后最大 |SMD| = %.3f，|SMD|>0.1 的水平数 = %d / %d\n",
                  max(smd$abs_smd_after, na.rm = TRUE),
                  sum(smd$abs_smd_after > 0.1, na.rm = TRUE), nrow(smd)))
    }
    if (length(state$ps$warnings)) {
      cat("\n"); cat(paste0("- ", state$ps$warnings, collapse = "\n"), "\n")
    }
  })
  observeEvent(input$back_to_variables, updateTabItems(session, "tabs", "variables"))
  observeEvent(input$continue_to_outcomes, updateTabItems(session, "tabs", "outcomes"))
  output$download_smd_csv <- downloadHandler(
    filename = function() "smd_table.csv",
    content = function(file) utils::write.csv(state$ps$smd, file, row.names = FALSE,
                                              fileEncoding = "UTF-8")
  )
  output$download_love_png <- downloadHandler(
    filename = function() "love_plot.png",
    content = function(file) ggplot2::ggsave(file, love_plot_obj(),
                                             width = 9, height = 7, dpi = 300)
  )
  output$download_love_pdf <- downloadHandler(
    filename = function() "love_plot.pdf",
    content = function(file) ggplot2::ggsave(file, love_plot_obj(),
                                             width = 9, height = 7)
  )

  # ---- 队列解析（结局/生存共用）----
  resolve_cohort <- function(choice) {
    if (identical(choice, "original") || is.null(state$ps) ||
        identical(state$ps$method, "none")) {
      list(data = analysis_data(), weights = NULL, cohort = "original")
    } else {
      list(data = state$ps$data, weights = state$ps$data$.weights,
           cohort = state$ps$method)
    }
  }

  # ---- 结局 ----
  observeEvent(input$run_outcomes, {
    req(state$data)
    tryCatch({
      cohort <- resolve_cohort(input$outcome_cohort)
      outcome_types <- c(
        stats::setNames(rep("categorical", length(input$count_outcomes)), input$count_outcomes),
        stats::setNames(rep("continuous", length(input$continuous_outcomes)),
                        input$continuous_outcomes)
      )
      outcome_types <- outcome_types[!duplicated(names(outcome_types))]
      state$outcomes <- analyze_outcomes(
        cohort$data, group_var = input$group_var, outcome_types = outcome_types,
        weights = cohort$weights, cohort = cohort$cohort,
        adjust_covariates = if (isTRUE(input$adjust_regression)) input$baseline_vars else character(0),
        categorical_covariates = intersect(input$categorical_vars, input$baseline_vars),
        adjust_p = input$adjust_p
      )
      showNotification(sprintf("结局分析完成（队列：%s）。",
                               cohort_label_cn(cohort$cohort)), type = "message")
    }, error = notify_error)
  })
  output$outcome_note <- renderPrint({
    if (is.null(state$outcomes)) {
      cat("选择队列后点「运行结局分析」。计数资料自动在卡方/Fisher 间选择；",
          "计量资料按正态性在 Welch t 与 Mann-Whitney 间选择。")
      return()
    }
    cat(sprintf("队列：%s。效应量方向均为干预组 vs 对照组。\n",
                unique(state$outcomes$cohort)[1]))
  })
  output$outcome_table <- renderTable({
    req(state$outcomes)
    tbl <- state$outcomes
    data.frame(
      结局 = tbl$outcome, 类型 = tbl$type,
      对照组 = tbl$summary_control, 干预组 = tbl$summary_treated,
      效应量 = ifelse(is.na(tbl$effect), "—（多分类整体检验）",
                      sprintf("%s = %.3f (%.3f, %.3f)", tbl$effect_label,
                              tbl$effect, tbl$ci_low, tbl$ci_high)),
      p值 = tbl$p_display,
      校正p = ifelse(is.na(tbl$p_adjusted), "—", fmt_p(tbl$p_adjusted)),
      检验 = tbl$test, check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  output$download_outcomes_csv <- downloadHandler(
    filename = function() "outcome_results.csv",
    content = function(file) {
      req(state$outcomes)
      utils::write.csv(state$outcomes, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  output$download_outcomes_xlsx <- downloadHandler(
    filename = function() "outcome_results.xlsx",
    content = function(file) {
      req(state$outcomes)
      sheets <- list(outcomes = state$outcomes)
      if (!is.null(state$ps)) sheets$smd <- state$ps$smd
      writexl::write_xlsx(sheets, file)
    }
  )

  # ---- 生存 ----
  observeEvent(input$run_survival, {
    req(state$data)
    if (!nzchar(input$event_var %||% "") || !nzchar(input$time_var %||% "")) {
      showNotification("请先在变量选择页选定事件变量与随访时间变量。", type = "error", duration = 12)
      return()
    }
    tryCatch({
      cohort <- resolve_cohort(input$survival_cohort)
      state$survival <- km_cox_analysis(
        cohort$data, group_var = input$group_var,
        event_var = input$event_var, time_var = input$time_var,
        weights = cohort$weights,
        covariates = if (isTRUE(input$cox_adjust)) input$baseline_vars else character(0),
        categorical = intersect(input$categorical_vars, input$baseline_vars),
        cohort = cohort$cohort
      )
      state$warnings <- union(state$warnings, state$survival$warnings)
      showNotification("生存分析完成。", type = "message")
    }, error = notify_error)
  })
  km_plot_obj <- reactive({
    req(state$survival)
    plot_km(state$survival, x_label = sprintf("随访时间（%s）", input$time_unit))
  })
  output$km_plot <- renderPlot({
    if (is.null(state$survival)) {
      plot.new(); text(0.5, 0.5, "尚未运行生存分析", cex = 1.4)
    } else {
      km_plot_obj()
    }
  })
  output$survival_text <- renderPrint({
    if (is.null(state$survival)) { cat("选择事件/时间变量与队列后运行。"); return() }
    sv <- state$survival
    cat(sprintf("队列：%s | n=%d，事件数=%d | log-rank p=%s\n", sv$cohort, sv$n, sv$events,
                ifelse(is.na(sv$logrank$p_value), "—（加权队列）", fmt_p(sv$logrank$p_value))))
    if (length(sv$warnings)) cat(paste0("- ", sv$warnings, collapse = "\n"), "\n")
  })
  output$median_table <- renderTable({ req(state$survival); state$survival$median_table }, digits = 2)
  output$cox_table <- renderTable({ req(state$survival); state$survival$cox_table }, digits = 3)
  output$risk_table <- renderTable({ req(state$survival); state$survival$risk_table }, digits = 3)
  output$ph_table <- renderTable({ req(state$survival); state$survival$ph_table }, digits = 3)
  output$download_km_png <- downloadHandler(
    filename = function() "km_curve.png",
    content = function(file) ggplot2::ggsave(file, km_plot_obj(),
                                             width = 9, height = 6.5, dpi = 300)
  )
  output$download_km_pdf <- downloadHandler(
    filename = function() "km_curve.pdf",
    content = function(file) ggplot2::ggsave(file, km_plot_obj(), width = 9, height = 6.5)
  )

  # ---- 报告 ----
  collect_results <- function() {
    love_png <- NULL; km_png <- NULL
    if (!is.null(state$ps)) {
      love_png <- tempfile(fileext = ".png")
      ggplot2::ggsave(love_png, love_plot(state$ps$smd), width = 9, height = 7, dpi = 200)
    }
    if (!is.null(state$survival)) {
      km_png <- tempfile(fileext = ".png")
      ggplot2::ggsave(km_png, km_plot_obj(), width = 9, height = 6.5, dpi = 200)
    }
    list(
      data_summary = if (is.null(state$data)) "尚未载入数据" else sprintf(
        "n=%d，变量 %d 个；分组变量 %s；基线协变量：%s；计数结局：%s；计量结局：%s；事件/时间：%s / %s（%s）。",
        nrow(state$data), ncol(state$data), input$group_var,
        paste(input$baseline_vars, collapse = ", "),
        paste(input$count_outcomes, collapse = ", "),
        paste(input$continuous_outcomes, collapse = ", "),
        input$event_var, input$time_var, input$time_unit),
      params = if (is.null(state$ps)) list(方法 = "未运行倾向评分") else state$ps$params,
      smd = if (is.null(state$ps)) NULL else state$ps$smd,
      outcomes = state$outcomes,
      survival = state$survival,
      love_plot_png = love_png, km_plot_png = km_png,
      warnings = state$warnings, seed = input$seed
    )
  }
  output$report_status <- renderPrint({
    cat(sprintf("数据：%s\n倾向评分：%s\n结局分析：%s\n生存分析：%s\n",
                ifelse(is.null(state$data), "未载入", sprintf("%d 行", nrow(state$data))),
                ifelse(is.null(state$ps), "未运行", toupper(state$ps$method)),
                ifelse(is.null(state$outcomes), "未运行",
                       sprintf("%d 个结局", nrow(state$outcomes))),
                ifelse(is.null(state$survival), "未运行", "已完成")))
  })
  output$download_report_html <- downloadHandler(
    filename = function() sprintf("clinical_stats_report_%s.html",
                                  format(Sys.Date(), "%Y%m%d")),
    content = function(file) generate_html_report(collect_results(), file)
  )
  output$download_report_docx <- downloadHandler(
    filename = function() sprintf("clinical_stats_report_%s.docx",
                                  format(Sys.Date(), "%Y%m%d")),
    content = function(file) generate_docx_report(collect_results(), file)
  )
  output$download_analysis_data <- downloadHandler(
    filename = function() "analysis_cohort.csv",
    content = function(file) {
      cohort <- resolve_cohort("ps")
      utils::write.csv(cohort$data, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # ---- 投稿图表 (v2) ----
  pub_cohort <- reactive(resolve_cohort(input$pub_cohort))
  baseline_pub <- reactive({
    req(state$data, input$group_var, length(input$baseline_vars) > 0)
    cohort <- pub_cohort()
    make_baseline_table(
      cohort$data, group_var = input$group_var,
      covariates = input$baseline_vars,
      categorical = intersect(input$categorical_vars, input$baseline_vars),
      weights = cohort$weights, cohort = cohort$cohort,
      control_label = input$pub_control_label,
      treated_label = input$pub_treated_label,
      include_p = isTRUE(input$pub_include_p),
      include_smd = isTRUE(input$pub_include_smd))
  })
  outcome_pub <- reactive({
    req(state$data, input$group_var)
    outcome_types <- c(
      stats::setNames(rep("categorical", length(input$count_outcomes)), input$count_outcomes),
      stats::setNames(rep("continuous", length(input$continuous_outcomes)),
                      input$continuous_outcomes))
    outcome_types <- outcome_types[!duplicated(names(outcome_types))]
    req(length(outcome_types) > 0)
    cohort <- pub_cohort()
    make_outcome_table(
      cohort$data, group_var = input$group_var, outcome_types = outcome_types,
      weights = cohort$weights, cohort = cohort$cohort,
      control_label = input$pub_control_label,
      treated_label = input$pub_treated_label,
      categorical_covariates = intersect(input$categorical_vars, input$baseline_vars))
  })
  output$baseline_three_line <- renderUI({
    if (is.null(state$data)) return(p("请先载入数据并选择基线变量。"))
    tb <- tryCatch(baseline_pub(), error = function(e) e)
    if (inherits(tb, "error")) return(p(paste("基线表生成失败：", conditionMessage(tb))))
    HTML(three_line_html(tb$table, tb$title, tb$footnote, tb$section_rows))
  })
  output$outcome_three_line <- renderUI({
    if (is.null(state$data)) return(p("请先载入数据并选择结局变量。"))
    tb <- tryCatch(outcome_pub(), error = function(e) e)
    if (inherits(tb, "error")) return(p(paste("结局表生成失败：", conditionMessage(tb))))
    HTML(three_line_html(tb$table, tb$title, tb$footnote, tb$section_rows))
  })
  output$download_table1_docx <- downloadHandler(
    filename = function() "Table1_baseline.docx",
    content = function(file) export_three_line_docx(baseline_pub(), file))
  output$download_table2_docx <- downloadHandler(
    filename = function() "Table2_outcomes.docx",
    content = function(file) export_three_line_docx(outcome_pub(), file))
  output$download_tables_docx <- downloadHandler(
    filename = function() "Tables_baseline_outcomes.docx",
    content = function(file) export_three_line_docx(
      list(baseline_pub(), outcome_pub()), file))
  output$download_tables_xlsx <- downloadHandler(
    filename = function() "publication_tables.xlsx",
    content = function(file) writexl::write_xlsx(
      list(Table1_baseline = baseline_pub()$table,
           Table2_outcomes = outcome_pub()$table), file))

  love_en_obj <- reactive({
    req(state$ps)
    love_plot_en(state$ps$smd, method = state$ps$method)
  })
  km_en_obj <- reactive({
    req(state$survival)
    km_plot_en(state$survival, control_label = input$pub_control_label,
               treated_label = input$pub_treated_label,
               time_unit = if (identical(input$time_unit, "月")) "months" else input$time_unit)
  })
  forest_en_obj <- reactive(forest_plot_en(outcome_pub()$analysis))
  output$love_plot_en <- renderPlot({
    if (is.null(state$ps)) { plot.new(); text(0.5, 0.5, "请先运行 PSM/IPTW", cex = 1.3) }
    else love_en_obj()
  })
  output$km_plot_en <- renderPlot({
    if (is.null(state$survival)) { plot.new(); text(0.5, 0.5, "请先运行生存分析", cex = 1.3) }
    else km_en_obj()
  })
  output$forest_plot_en <- renderPlot({
    if (is.null(state$data)) { plot.new(); text(0.5, 0.5, "请先载入数据", cex = 1.3) }
    else forest_en_obj()
  })
  pub_fig_download <- function(plot_obj, stem, height_mm = NULL) {
    downloadHandler(
      filename = function() sprintf("%s.%s", stem, input$pub_format),
      content = function(file) save_publication_figure(
        plot_obj(), file, format = input$pub_format,
        width_preset = input$pub_width, height_mm = height_mm))
  }
  output$download_love_en <- pub_fig_download(love_en_obj, "Figure_love_plot", 150)
  output$download_km_en <- pub_fig_download(km_en_obj, "Figure_km_curve", 130)
  output$download_forest_en <- pub_fig_download(forest_en_obj, "Figure_forest_plot", 110)
}

shinyApp(ui = ui, server = server)
