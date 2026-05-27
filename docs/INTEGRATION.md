# CHARLS 集成说明

CHARLS 是一个独立 Shiny 应用，可作为临床数据库工具集中的单独入口接入。界面采用五段式研究流程：研究设计、数据包、上传清洗、图表分析、写作导出。

当前版本的界面按 CDCWonder 与 Basicpicture 的工作台模式组织：顶部状态栏、全宽页面、左侧固定控制台、右侧工作区。外层容器不再限制最大宽度，适合数据库工具集内作为成熟业务工具使用。

## 启动

```powershell
Rscript scripts/run_shiny.R 3846 127.0.0.1
```

默认访问地址：

```text
http://127.0.0.1:3846
```

Windows 快捷启动：

```powershell
powershell -ExecutionPolicy Bypass -File scripts/launch_shiny.ps1
```

## 导航入口

建议在总导航中使用以下名称：

```text
CHARLS 纵向研究工作台
```

推荐描述：

```text
CHARLS / Harmonized CHARLS 数据包配置、上传清洗、纵向分析、出版级图表与论文模板。
```

## 输入契约

官方链接：

- CHARLS 数据页：https://charls.charlsdata.com/pages/data/111/en.html
- G2 Harmonized Data：https://g2aging.org/harmonized-data/overview

支持文件：

- CSV / TSV / TXT
- DTA
- SAV
- RDS
- XLSX / XLS

推荐上传长表。最小字段结构：

```text
id, wave/year, age, sex, education, residence/urban, weight, exposure, outcome
```

Harmonized CHARLS 宽表若包含常见 `r1*` 到 `r5*` 字段，系统会尝试转换为长表。正式分析仍应以 codebook 复核变量定义、缺失编码和量表方向。

## 输出资产

界面下载项：

- 官方下载清单 CSV
- 变量记录模板 CSV
- 可复现 R 代码
- 清洗后分析数据 CSV
- 清洗报告 TXT
- Table 1 CSV
- 模型结果 CSV
- 结果解读 TXT
- 论文模板 TXT
- 投稿核对清单 CSV
- 样本流程、完整性、随访结构、轨迹、基线健康画像、模型、转归、健康域、年龄风险梯度、相关矩阵、森林图 PNG

命令行批处理输出目录默认为：

```text
outputs/
```

## 运行检查

```powershell
Rscript -e "invisible(parse(file='app.R'))"
Rscript tests/smoke.R
Rscript scripts/run_pipeline.R
```

检查目标：

- Shiny 主文件可解析
- 示例数据能完整进入清洗和分析
- Table 1、模型表和完整图版均可生成
- 命令行模式能产出报告、表格和 PNG 图

## 数据治理

本项目只处理用户本地合规数据，不提供 CHARLS 受限原始数据，也不绕过官方权限。研究报告应明确数据版本、波次、变量定义、权重选择、缺失处理和样本排除流程。
