# 外科临床研究在线统计工具

面向临床研究者的 Web 统计工具：下载标准化 Excel 模板 → 填入脱敏数据回传 →
基线比较与倾向评分（PSM / IPTW）→ SMD 可视化预览与决策 → 计数/计量结局分析 →
远期生存分析（KM / log-rank / Cox）→ 导出可复现报告。

统计核心用 R 实现（`stats::glm` 估计倾向评分、最近邻匹配、IPTW 加权、
`survival` 做 KM/Cox），口径与 MatchIt / WeightIt / cobalt 一致；
这些包列为可选依赖，可用于交叉验证。

## 功能一览

| 模块 | 内容 |
|---|---|
| 模板下载 | Excel 模板（data / dictionary / instructions 三个 sheet），字段可增删 |
| 数据上传校验 | xlsx/xls/csv；重复 ID、分组缺失、事件非 0/1、时间 ≤0 均指出 Excel 行号；疑似身份列触发脱敏警告 |
| 变量选择 | 分组单选、基线协变量多选并确认分类/计量、计数与计量结局分开选、event/time 选择 |
| PSM | 最近邻匹配，卡钳默认 0.2×SD(logit PS)，1:k 可配，固定随机种子 |
| IPTW | ATE/ATT、稳定化权重、1%–99% 截尾可选，输出权重分布与有效样本量 ESS |
| SMD 预览 | PS 前后 SMD 表 + Love plot；\|SMD\|>0.1 警告；可返回调整混杂变量重算或继续 |
| 结局分析 | 计数：卡方/Fisher（自动按期望频数选）+ OR 及 95%CI；计量：正态性判断后 Welch t / Mann-Whitney + 效应量及 95%CI；可选多变量回归与 BH 校正；结果标注队列来源 |
| 生存分析 | KM 曲线（95%CI 带）+ 风险人数表、log-rank、Cox HR 及 95%CI、多变量 Cox、Schoenfeld PH 假设检验；PNG/PDF 导出 |
| 报告导出 | 自包含 HTML（图内嵌）/ Word（需 officer）；含参数、种子、软件版本与免责声明 |
| 投稿图表 (v2) | 英文三线表 Table 1 基线 / Table 2 手术结局（Word/Excel 导出）；英文 Love plot、KM 曲线（含风险人数表）、OR 森林图，PNG/TIFF/PDF 300 dpi、单栏/双栏宽度预设 |

## 快速开始（本地）

需要 R ≥ 4.3。

```bash
git clone <your-repo-url> surgical-stats-tool
cd surgical-stats-tool
Rscript scripts/install_packages.R   # 安装核心 + 可选包
Rscript scripts/run_app.R            # 打开 http://127.0.0.1:3838
```

或在 RStudio 中打开 `app.R` 点 Run App。首次体验可点「一键载入示例数据」
（`data/example.xlsx`，n=300 合成数据，固定种子生成，不含真实患者信息）。

## Docker 部署

```bash
docker build -t surgical-stats-tool .
docker run --rm -p 3838:3838 surgical-stats-tool
# 打开 http://localhost:3838
```

生产环境请在前面加反向代理（Nginx/Caddy）做 HTTPS 与登录认证，
并限制上传大小；应用本身不落盘存储上传数据（仅会话内存），
但服务器日志与代理日志仍需按机构规范管理。

## 部署到 shinyapps.io / Posit Connect

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")
rsconnect::deployApp(appDir = ".", appName = "surgical-stats-tool")
```

注意：免费版 shinyapps.io 有活跃时长与内存限制，大样本/多用户请用自建服务器或 Posit Connect。

## GitHub Actions

`.github/workflows/ci.yml` 在 push/PR 时：安装依赖 → 跑 testthat 单元测试 →
语法检查 `app.R` → 构建 Docker 镜像。把仓库推到 GitHub 后自动生效。

## 项目结构

```
surgical-stats-tool/
├── app.R                        # Shiny UI + server（左侧 9 步导航）
├── R/
│   ├── utils.R                  # 二分类转换、格式化、会话信息
│   ├── validation.R             # 读取、类型推断、校验、完整病例/插补入口
│   ├── smd.R                    # SMD 计算与 Love plot
│   ├── propensity.R             # PS 估计、PSM、IPTW
│   ├── outcomes.R               # 计数/计量结局分析
│   ├── survival_analysis.R      # KM、log-rank、Cox、PH 检验
│   ├── template.R               # 变量字典、模板生成、合成示例数据
│   ├── report.R                 # HTML / Word 报告
│   └── publication.R            # v2 英文三线表与投稿图
├── data/example.{xlsx,csv}      # 合成示例数据（n=300）
├── templates/clinical_template.xlsx
├── examples/example-report.html # 合成数据示例报告
├── inst/report/report.Rmd       # R Markdown 报告模板（可选路径）
├── tests/testthat/              # 单元测试 + 端到端测试
├── scripts/                     # 安装包、启动、重新生成模板/示例
├── docs/                        # 部署与统计方法说明
├── Dockerfile
└── .github/workflows/ci.yml
```

## 统计口径与注意事项

详见 [docs/statistical-methods.md](docs/statistical-methods.md)。要点：

- SMD = (mean₁−mean₀)/√((var₁+var₀)/2)，多分类变量逐水平展开；\|SMD\|≤0.1 视为平衡良好。
- PSM 卡钳 = 0.2×SD(logit PS)（Austin 2011）；未匹配的干预组被剔除后，
  估计目标接近 ATT，外推需谨慎。
- IPTW ATE 权重 1/PS 与 1/(1−PS)（可稳定化）；ATT 对照组权重 PS/(1−PS)。
  极端权重会使 ESS 大幅下降，工具会警告并可截尾。
- IPTW 队列的结局 p 值来自加权回归（模型法标准误）；正式发表建议用稳健
  三明治标准误复核。加权队列不报普通 log-rank，改看加权 Cox。
- 缺失默认完整病例并报告剔除数；缺失 >20% 的变量会警告。
  多重插补为可选探索路径（需 mice），正式分析请用 Rubin 规则合并。
- 编码型变量（如 BMI 编码 1/2、肿瘤大小 0/1）必须在变量选择页确认按分类处理，
  否则会被当作连续变量进入 PS 模型。
- 结局/术后变量不要放入倾向评分协变量；工具会检测基线与结局重叠并警告。

## 安全与合规

- **禁止上传可识别患者身份的信息**（姓名、住院号、身份证号、电话等）；
  工具会检测疑似身份列并警告，但不能替代上传前的脱敏。
- 上传文件仅在当前 Shiny 会话内存中使用，不写入磁盘；可点「清除当前数据」
  立即释放，关闭页面后会话结束即释放。
- 生产部署建议：登录认证、HTTPS、审计日志、定期清理服务器临时文件。
- 研究须经伦理审查；本工具仅做科研统计辅助，**不替代统计师审核**，
  倾向评分只能平衡已测量混杂。

## 测试

```bash
Rscript tests/testthat.R
```

覆盖：校验错误定位、SMD 手工公式核对、PSM 平衡改善与种子复现、
IPTW 权重性质（ATE 稳定化均值≈1、ATT 干预组权重=1）、Fisher 自动选择、
KM/Cox/PH 输出、以及「示例数据→IPTW→结局→生存→HTML 报告」端到端流程。

## 许可证

MIT，见 [LICENSE](LICENSE)。贡献指南见 [CONTRIBUTING.md](CONTRIBUTING.md)。
