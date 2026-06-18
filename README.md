# CHARLS 纵向研究工作台

面向 CHARLS 与 Harmonized CHARLS 的临床研究型 Shiny 项目。系统围绕一个完整工作流组织：研究设计、官方数据包准备、本地文件上传、队列清洗、纵向分析、出版级图表、结果表格与论文写作模板。

界面采用 CDCWonder 与 Basicpicture 同类的全宽工作台结构：顶部状态栏、左侧固定控制台、右侧结果工作区、紧凑下载区和对应图表下方导出按钮。页面不再使用居中窄版容器，适合在大屏上连续完成下载、上传、分析和写作。

本项目不分发 CHARLS 受限原始数据。用户需自行从官方渠道下载并遵守对应数据使用协议。

## 工作流

界面包含 5 个标签页，左侧固定导航栏提供快捷跳转：

1. **研究设计**  
   确认 CHARLS 是否适合当前问题，明确人群、暴露、结局、波次和写作边界。内置研究适配度判断（优先/谨慎/不建议选题）。

2. **数据包**  
   6 个预置研究主题（多病共存与抑郁、睡眠与抑郁、社会参与与认知等）。根据主题生成官方数据页链接、Harmonized CHARLS 入口、上传前核对项和下载清单。支持导出变量记录模板和可复现 R 代码。

3. **上传清洗**  
   支持 CHARLS / Harmonized CHARLS 本地文件上传（CSV/DTA/SAV/RDS/XLSX），自动识别常见字段、统一变量命名、生成字段体检摘要和清洗报告。内置 1400 人×5 波次演示数据可离线体验完整链路。

4. **图表分析**  
   输出样本流程、变量完整性、随访结构、基线表、纵向轨迹、基线健康画像、模型阶梯、转归矩阵、健康域热图、年龄风险梯度、健康域相关矩阵和亚组森林图（共 11 张出版级 PNG）。模型阶梯包含 crude / demographics / adjusted 三层。

5. **写作导出**  
   生成 Title / Abstract / Methods / Results / Discussion 论文模板、结果解读和投稿核对清单。

## 数据输入

官方入口：

- CHARLS 官方数据页：https://charls.charlsdata.com/pages/data/111/en.html
- G2 Harmonized Data：https://g2aging.org/harmonized-data/overview

支持格式：

- CSV / TSV / TXT
- Stata DTA
- SPSS SAV
- RDS
- Excel XLSX / XLS

推荐最小字段：

```text
id, wave/year, age, sex, education, residence/urban, weight, exposure, outcome
```

系统会尝试识别常见 CHARLS 字段，包括 ID、wave/year、年龄、性别、城乡、教育、婚姻、权重、慢病、CES-D、ADL/IADL、认知、睡眠、社会参与、BMI 和握力。Harmonized CHARLS 常见 `r1*` 到 `r5*` 宽表字段会尝试转换为纵向长表。

## 项目结构

```text
CHARLS/
  app.R                     Shiny 主界面（UI + server 一体化）
  DESCRIPTION               项目依赖与元信息
  R/
    data.R                  数据读取、字段标准化、演示数据、下载清单、变量模板、主题目录
    analysis.R              清洗建模、统计分析、11 张图形输出、报告与论文骨架生成
  www/
    css/charls-workbench.css 全宽工作台样式（hero、侧边栏、软卡片、图区、响应式）
  scripts/
    run_shiny.R             启动 Shiny（默认端口 3846）
    run_pipeline.R          命令行批处理（生成 CSV + TXT + PNG 到 outputs/）
    launch_shiny.ps1        Windows 快捷启动脚本
  tests/
    smoke.R                 核心流程烟测（数据生成→标准化→清洗→建模→所有图形输出）
  docs/
    INTEGRATION.md          集成与部署说明
  outputs/                  命令行示例输出
```

## 启动界面

```powershell
Rscript scripts/run_shiny.R 3846 127.0.0.1
```

打开：

```text
http://127.0.0.1:3846
```

Windows 下也可以运行：

```powershell
powershell -ExecutionPolicy Bypass -File scripts/launch_shiny.ps1
```

## 命令行批处理

使用内置演示数据：

```powershell
Rscript scripts/run_pipeline.R
```

使用本地 CHARLS 文件：

```powershell
Rscript scripts/run_pipeline.R path\to\charls_export.csv outputs
```

主要输出：

```text
outputs/
  charls_clean_analysis_ready.csv
  charls_table1.csv
  charls_model_ladder.csv
  charls_subgroup_forest_table.csv
  charls_analysis_report.txt
  charls_manuscript_draft.txt
  figure_cohort_flow.png
  figure_trajectory.png
  figure_cohort_retention.png
  figure_baseline_clinical_profile.png
  figure_model_ladder.png
  figure_transition.png
  figure_health_domain_matrix.png
  figure_age_risk_gradient.png
  figure_health_domain_correlation.png
  figure_subgroup_forest.png
```

## 质量检查

```powershell
Rscript tests/smoke.R
```

烟测覆盖：示例数据生成（900 人×5 波次）、字段标准化、下载清单、清洗分析、基线表、模型阶梯、样本流程、轨迹图、随访结构、基线画像、年龄梯度、健康域热图、相关矩阵和论文模板。

## R 依赖

核心包（`DESCRIPTION` Imports）：

- **shiny**, **htmltools** — Web 界面
- **ggplot2**, **scales** — 出版级图表

可选包（`DESCRIPTION` Suggests）：

- **haven** — 读取 Stata DTA / SPSS SAV
- **readxl** — 读取 Excel XLSX / XLS
- **patchwork** — 组合图表布局
- **ragg** — 高质量抗锯齿 PNG 输出

```r
install.packages(c("shiny", "htmltools", "ggplot2", "scales", "haven", "readxl", "patchwork", "ragg"))
```

## 数据治理

CHARLS 是人群追踪调查数据，适合老年健康、慢病、功能、认知、心理健康和社会因素相关的横断面或纵向研究。治疗疗效、手术比较、院内结局和强因果结论应使用更合适的数据源或研究设计。

正式投稿前应逐项复核 codebook、变量定义、缺失编码、权重选择、排除标准和图表脚注。
