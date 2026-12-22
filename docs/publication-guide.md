# 投稿图表指南（v2.0）

第 9 步「投稿图表」生成英文三线表与投稿图，面向期刊投稿（Table 1 / Table 2 /
Figure）。

## 三线表

- **Table 1 基线三线表**：Characteristic | Overall | Control | Treatment |
  SMD | P value。连续变量按正态性自动选 mean ± SD 或 median (IQR)；
  二分类变量一行 n (%)，多分类变量分节展开逐水平 n (%)。
  SMD 与 P 值列可开关；PSM/IPTW 队列显示匹配/加权后的 SMD，
  IPTW 时百分比与汇总为加权值，脚注自动注明。
- **Table 2 手术结局三线表**：按 Intraoperative / Postoperative / Recovery
  三节组织；二分类结局给 OR (95% CI)，计量结局给均值差或中位数差 (95% CI)，
  效应方向均为干预组 vs 对照组。
- 格式：顶线 1.5pt、表头下线 0.75pt、底线 1.5pt，无竖线；
  Times New Roman，表头加粗，分节行加粗，数字居中、首列左对齐。
- 导出：Word（Table 1、Table 2 或合并，含标题与脚注，需 officer + flextable）、
  Excel（表格数据，便于再编辑）。
- 组名可在页面改成具体术式名，如 Control → Open hepatectomy、
  Treatment → Laparoscopic hepatectomy。
- 变量英文名自动映射（含 Age/Sex/BMI 编码型、Child_Pugh、POD1_ALT 等
  肝胆胰常见命名）；未收录的变量按列名美化显示，建议列名本身用英文。

## 英文投稿图

- **Love plot**：英文变量标签，Before / After matching（或 weighting）
  双色点，|SMD| = 0.1 虚线阈值。
- **KM curve**：英文图例（可改组名）、95% CI 带、图内标注 log-rank P 与
  Cox HR (95% CI)、下方风险人数表（需 gridExtra，缺失时自动只出曲线）。
- **Forest plot**：二分类结局 OR 森林图，对数轴，右侧标注 OR (95% CI) 与 P 值。
- 导出：PNG / TIFF（300 dpi，TIFF 为 LZW 压缩）/ PDF（矢量）；
  宽度预设单栏 85 mm、1.5 栏 120 mm、双栏 170 mm，
  覆盖多数外科期刊的图宽要求；投稿前请对照目标期刊的作者指南微调。

## 注意事项

- Table 1 是否报告 P 值各期刊要求不一（随机对照试验多不报，
  观察性研究常用 SMD 代替或并报），页面开关可控。
- IPTW 表格的百分比是加权百分比，不是原始例数占比，脚注已注明，
  正文方法部分也应说明。
- 森林图只纳入二分类结局；计量结局效应量纲不同，不宜混在同一森林图。
