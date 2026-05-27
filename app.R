library(shiny)
library(htmltools)

options(sass.cache = FALSE, shiny.maxRequestSize = 300 * 1024^2)

source(file.path("R", "data.R"), encoding = "UTF-8")
source(file.path("R", "analysis.R"), encoding = "UTF-8")

soft_badge <- function(text, cls = "badge-mint") {
  span(class = paste("soft-badge", cls), text)
}

metric_card <- function(label, value, sub = NULL) {
  div(class = "metric-card", div(class = "metric-label", label), div(class = "metric-value", value), if (!is.null(sub)) div(class = "metric-sub", sub))
}

compact_table <- function(data) {
  data_expr <- substitute(data)
  data_env <- parent.frame()
  renderTable({
    eval(data_expr, data_env)
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%")
}

section_head <- function(step, title, desc) {
  div(class = "step-head", span(class = "step-badge", step), div(div(class = "step-title", title), div(class = "step-desc", desc)))
}

tip_box <- function(title, body, type = "info") {
  div(class = paste("tip-box", type), div(class = "tip-title", title), div(class = "tip-body", body))
}

resource_button <- function(output_id, label) {
  downloadButton(output_id, label, class = "download-btn")
}

path_card <- function(step, title, text) {
  div(class = "path-card", div(class = "path-step", step), div(class = "path-title", title), div(class = "path-text", text))
}

hero_action <- function(id, title, sub = NULL, cls = "primary") {
  actionButton(
    id,
    label = tagList(span(class = "hero-action-title", title), if (!is.null(sub)) span(class = "hero-action-sub", sub)),
    class = paste("hero-action", cls)
  )
}

template_card <- function(title, tag, body) {
  div(
    class = "template-card",
    div(class = "template-card-head", h4(title), span(class = "template-tag", tag)),
    div(class = "template-card-body", body)
  )
}

empty_state <- function(title, text) {
  div(class = "empty-state", div(class = "empty-ring"), h4(title), p(text))
}

simple_table_ui <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(div(class = "empty-state", "暂无可显示内容"))
  tags$table(
    class = "table shiny-table table-striped table-hover",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, , drop = FALSE], tags$td))))
  )
}

download_plan_panel <- function(topic) {
  manifest <- charls_download_manifest(topic)
  pick <- function(key) {
    val <- manifest$value[manifest$item == key]
    if (length(val) == 0 || is.na(val[[1]])) "" else val[[1]]
  }
  div(
    class = "download-console",
    div(
      class = "download-console-main",
      div(
        div(class = "eyebrow", "DATA PACKAGE"),
        div(class = "download-title", "CHARLS 官方数据包配置"),
        div(class = "download-sub", "先确认授权与 codebook，再导出本地文件并上传分析。")
      ),
      div(class = "download-actions",
        tags$a("CHARLS 数据页", href = charls_data_url(), target = "_blank", class = "mini-link primary-link"),
        tags$a("G2 Harmonized", href = harmonized_charls_url(), target = "_blank", class = "mini-link")
      )
    ),
    div(
      class = "package-brief",
      div(class = "brief-item", span("数据源"), strong(pick("推荐数据"))),
      div(class = "brief-item", span("波次"), strong(pick("波次"))),
      div(class = "brief-item", span("模块"), strong(pick("核心模块"))),
      div(class = "brief-item", span("格式"), strong(pick("导出格式")))
    ),
    div(class = "download-steps",
      div(class = "download-step active", span("01"), div(strong("申请与授权"), p("注册账号，确认数据使用协议。"))),
      div(class = "download-step", span("02"), div(strong("导出数据"), p("优先 Harmonized CHARLS；复杂问题补充原始波次模块。"))),
      div(class = "download-step", span("03"), div(strong("保留字典"), p("同步保存 codebook、变量名、缺失编码与量表方向。"))),
      div(class = "download-step", span("04"), div(strong("上传分析"), p("CSV/DTA/SAV/RDS/XLSX 均可进入清洗流程。")))
    )
  )
}

official_cards <- function(topic) {
  rows <- charls_download_manifest(topic)
  pick <- function(key) {
    val <- rows$value[rows$item == key]
    if (length(val) == 0 || is.na(val[[1]])) "" else val[[1]]
  }
  div(
    class = "source-board",
    div(
      class = "source-card recommended",
      div(class = "source-tag", "OFFICIAL"),
      h4("CHARLS 官方数据页"),
      p("原始波次、问卷模块与官方说明。用于复核变量定义、抽样权重和数据版本。"),
      tags$a("进入官网", href = charls_data_url(), target = "_blank", class = "mini-link primary-link")
    ),
    div(
      class = "source-card",
      div(class = "source-tag", "HARMONIZED"),
      h4("Harmonized CHARLS"),
      p("推荐作为首选分析入口。变量命名更稳定，适合纵向队列与跨波次清洗。"),
      tags$a("进入 G2", href = harmonized_charls_url(), target = "_blank", class = "mini-link")
    ),
    div(
      class = "source-card",
      div(class = "source-tag", "UPLOAD"),
      h4("本地上传规格"),
      p("保留原始变量名。系统会自动识别 ID、wave/year、年龄、暴露、结局与协变量。"),
      tags$a("跳到上传", href = "#", onclick = "$('#jump_upload').click(); return false;", class = "mini-link")
    ),
    div(
      class = "package-table-wrap",
      div(class = "section-title", "上传前核对"),
      div(
        class = "preflight-grid",
        div(class = "preflight-item", span("Data"), strong(pick("推荐数据")), p("原始波次或 Harmonized CHARLS。")),
        div(class = "preflight-item", span("Key"), strong(pick("合并键")), p("纵向合并必须保留。")),
        div(class = "preflight-item", span("Minimum"), strong("ID / wave-year / exposure / outcome"), p("缺一项会影响模型。")),
        div(class = "preflight-item", span("Format"), strong(pick("导出格式")), p("保留原始变量名。"))
      )
    )
  )
}

study_blueprint_panel <- function() {
  div(
    class = "blueprint-card",
    div(class = "blueprint-head",
      div(div(class = "eyebrow", "STUDY BLUEPRINT"), h3("CHARLS 研究设计确认")),
      span(class = "status-pill", "Longitudinal cohort")
    ),
    div(class = "blueprint-grid",
      div(class = "blueprint-item", span("Population"), strong("45+ community-dwelling adults"), p("中老年社区人群，不定位院内诊疗场景。")),
      div(class = "blueprint-item", span("Exposure"), strong("health behavior / function / chronic disease"), p("慢病、睡眠、体力、社会参与、功能状态。")),
      div(class = "blueprint-item", span("Outcome"), strong("depression / cognition / ADL / multimorbidity"), p("结局建议具有清晰阈值或量表方向。")),
      div(class = "blueprint-item", span("Time"), strong("2011-2020 waves"), p("横断面可做描述；纵向研究建议至少两个波次。"))
    )
  )
}

study_fit_panel <- function() {
  div(
    class = "fit-board",
    div(class = "fit-card fit-good", span("优先选题"), h4("纵向关联 / 轨迹 / 老年健康"), p("暴露与结局都能在多个波次稳定识别。")),
    div(class = "fit-card fit-mid", span("谨慎选题"), h4("预测模型 / 复杂中介"), p("需要外部验证、缺失处理和透明报告。")),
    div(class = "fit-card fit-bad", span("不建议"), h4("治疗疗效 / 手术比较 / 医院结局"), p("CHARLS 不是临床试验或院内注册数据库。"))
  )
}

deliverable_panel <- function() {
  div(
    class = "deliverable-strip",
    div(strong("交付路径"), span("上传数据 -> 清洗质控 -> Table 1 -> 纵向图 -> 模型表 -> 论文骨架")),
    div(strong("审稿口径"), span("Methods 写清数据版本、波次、变量定义、权重与缺失处理。"))
  )
}

panel_head <- function(step, title, desc = NULL) {
  div(
    class = "panel-head",
    span(class = "step", step),
    div(h2(title), if (!is.null(desc)) p(desc))
  )
}

style_block <- tags$style(HTML("
  body {
    background:
      linear-gradient(135deg, rgba(222, 242, 237, 0.72) 0%, rgba(255,255,255,0) 36%),
      linear-gradient(225deg, rgba(255, 236, 222, 0.62) 0%, rgba(255,255,255,0) 34%),
      linear-gradient(180deg, #fbfcfb 0%, #f5f8f7 54%, #f8fbfa 100%);
    font-family: 'Noto Sans SC', 'Microsoft YaHei', Arial, sans-serif;
    color: #24343b;
  }
  @keyframes riseIn { from { opacity:0; transform: translateY(8px); } to { opacity:1; transform: translateY(0); } }
  .app-shell { max-width: 1360px; margin: 18px auto; padding: 0 12px 34px; }
  .hero { background: linear-gradient(135deg, rgba(255,255,255,0.86) 0%, rgba(236,247,243,0.84) 55%, rgba(255,246,238,0.82) 100%); backdrop-filter: blur(18px); -webkit-backdrop-filter: blur(18px); border: 1px solid rgba(220,235,230,0.78); border-radius: 18px; padding: 34px 36px; margin-bottom: 12px; box-shadow: 0 26px 64px rgba(91, 119, 110, 0.13); display: grid; grid-template-columns: minmax(0,1.55fr) minmax(320px,.72fr); gap: 28px; align-items: center; animation: riseIn .45s ease both; }
  .hero-kicker { display:inline-flex; align-items:center; gap:8px; color:#5f8077; font-size:13px; font-weight:850; letter-spacing:.04em; text-transform:uppercase; margin-bottom:10px; }
  .hero-title { font-size: 38px; font-weight: 860; color: #17313a; margin-bottom: 12px; letter-spacing: 0; line-height:1.18; }
  .hero-subtitle { max-width: 780px; font-size: 17px; color: #53686f; line-height: 1.75; }
  .hero-actions { display:flex; gap:12px; flex-wrap:wrap; margin-top:22px; }
  .hero-action { min-width:166px; min-height:56px; border-radius:12px; border:1px solid rgba(211,228,222,.9); box-shadow:0 12px 26px rgba(98,126,118,.10); padding:11px 16px; text-align:left; transition: transform .18s ease, box-shadow .18s ease, border-color .18s ease; }
  .hero-action:hover { transform: translateY(-2px); box-shadow:0 18px 34px rgba(98,126,118,.16); border-color:#c1d8d0; }
  .hero-action.primary { background:linear-gradient(135deg,#dff1ea,#e8eefb 60%,#fff1e7); color:#274249; }
  .hero-action.secondary { background:rgba(255,255,255,.82); color:#33474d; }
  .hero-action-title { display:block; font-weight:850; font-size:15px; line-height:1.25; }
  .hero-action-sub { display:block; font-size:12px; color:#6f8086; margin-top:4px; line-height:1.25; }
  .hero-stats { display: grid; grid-template-columns: repeat(2, minmax(120px, 1fr)); gap: 12px; min-width: 0; }
  .hero-stat { background: rgba(255,255,255,0.68); backdrop-filter: blur(14px); border: 1px solid rgba(230,239,236,0.86); border-radius: 14px; padding: 18px 14px; text-align: center; transition: transform .18s ease, box-shadow .18s ease; }
  .hero-stat:hover { transform: translateY(-2px); box-shadow:0 12px 24px rgba(98,126,118,.12); }
  .hero-stat .num { font-size: 30px; font-weight: 860; color: #ea580c; line-height:1; }
  .hero-stat .label { font-size: 13px; color: #687a80; margin-top: 8px; }
  .difficulty { background: rgba(255,248,240,.78); backdrop-filter: blur(14px); border: 1px solid rgba(253,228,199,.82); border-radius: 999px; color: #7c2d12; padding: 9px 16px; margin: 0 0 12px; line-height: 1.45; font-size: 14px; font-weight:680; display:inline-flex; align-items:center; max-width:100%; }
  .learning-rail { background: rgba(255,255,255,0.74); backdrop-filter: blur(16px); border:1px solid rgba(230,239,236,.86); border-radius:16px; padding: 12px; margin-bottom:18px; display:grid; grid-template-columns: repeat(5,minmax(0,1fr)); gap:8px; box-shadow:0 10px 26px rgba(119,145,137,0.06); }
  .path-card { position:relative; background:rgba(255,255,255,.58); border:1px solid rgba(231,239,236,.88); border-radius:12px; padding:14px 14px 13px; min-height:92px; transition: transform .18s ease, box-shadow .18s ease; }
  .path-card:hover { transform: translateY(-2px); box-shadow:0 14px 28px rgba(98,126,118,.10); }
  .path-step { display:inline-flex; align-items:center; justify-content:center; width:32px; height:32px; border-radius:999px; background:#edf7f3; color:#5c7f76; font-weight:850; margin-bottom:8px; font-size:12px; }
  .path-title { font-weight:850; color:#0f2533; font-size:16px; margin-bottom:4px; }
  .path-text { color:#65767c; font-size:13px; line-height:1.45; }
  .nav-pills { margin-bottom: 16px; }
  .nav-pills > li { margin-right: 8px; margin-bottom: 8px; }
  .nav-pills > li > a, .nav-pills .nav-link { border-radius: 10px; color: #586b71; background: rgba(255,255,255,0.72); backdrop-filter: blur(12px); border: 1px solid #e3ece9; font-weight: 760; transition: transform .18s ease, box-shadow .18s ease, background .18s ease; }
  .nav-pills > li > a:hover, .nav-pills .nav-link:hover { transform: translateY(-1px); box-shadow:0 10px 22px rgba(98,126,118,.10); }
  .nav-pills > li.active > a, .nav-pills > li.active > a:focus, .nav-pills > li.active > a:hover, .nav-pills .nav-link.active { color: #3b3f42; background: linear-gradient(135deg, #dff1ea 0%, #e8eefb 60%, #fff1e7 100%); border: 1px solid #d7e7e2; }
  .soft-card { background: rgba(255,255,255,0.76); backdrop-filter: blur(16px); -webkit-backdrop-filter: blur(16px); border: 1px solid rgba(231,239,236,0.86); border-radius: 10px; padding: 20px 21px; margin-bottom: 16px; box-shadow: 0 16px 38px rgba(119,145,137,0.08); animation: riseIn .38s ease both; }
  .card-input { background: linear-gradient(180deg, rgba(255,255,255,0.96), rgba(250,252,251,0.96)); }
  .card-note { background: linear-gradient(180deg, rgba(255,255,255,0.96), rgba(255,250,245,0.96)); }
  .step-head { display: flex; align-items: center; gap: 16px; padding-bottom: 17px; margin-bottom: 18px; border-bottom: 2px dashed #e2e8e6; }
  .step-badge { display:inline-flex; align-items:center; justify-content:center; min-width:90px; min-height:40px; padding: 8px 14px; background: linear-gradient(135deg,#ef5b21,#e22b2b); color:#fff; border-radius: 999px; font-weight: 820; font-size: 13px; box-shadow: 0 9px 22px rgba(234,88,12,0.18); }
  .step-title { font-size: 25px; font-weight: 820; color: #0f2533; line-height: 1.25; }
  .step-desc { color: #65767c; line-height: 1.65; margin-top: 4px; font-size:15px; }
  .section-title { font-size: 19px; font-weight: 820; color: #39484e; margin: 0 0 13px; }
  .form-label, .control-label { font-weight: 670; color: #3c4c52; }
  .form-control, .form-select, select { border-radius: 8px !important; border: 1px solid #dce9e5; min-height: 42px; background: #fcfefd; }
  .calc-btn, .download-btn, .secondary-btn { width: 100%; min-height: 44px; border-radius: 10px; font-weight: 780; color: #3f535a; border: 1px solid #dce8e4; box-shadow: none !important; margin-bottom: 10px; transition: transform .18s ease, box-shadow .18s ease, background .18s ease; }
  .calc-btn, .download-btn { background: linear-gradient(135deg, #dff1ea 0%, #e8eefb 54%, #fff1e7 100%); }
  .secondary-btn { background: #fff; }
  .calc-btn:hover, .download-btn:hover, .secondary-btn:hover { background: linear-gradient(135deg, #d8ece5 0%, #e3ebfa 55%, #feecdf 100%); border-color: #cbded8; transform: translateY(-1px); box-shadow: 0 10px 22px rgba(98,126,118,.12) !important; }
  .soft-badge { display:inline-block; padding: 6px 11px; border-radius:999px; font-size:12px; font-weight:720; margin: 0 6px 8px 0; }
  .badge-mint { background:#edf7f3; color:#5c7f76; } .badge-lilac{background:#f3eefc;color:#74658a;} .badge-peach{background:#fff1e7;color:#9b6b4c;} .badge-sky{background:#edf5ff;color:#58748f;}
  .module-grid, .analysis-grid, .resource-grid, .info-grid, .timeline-grid { display:grid; grid-template-columns: repeat(3, minmax(0,1fr)); gap: 14px; }
  .gate-grid, .action-grid-lite { display:grid; grid-template-columns: repeat(4,minmax(0,1fr)); gap:12px; margin: 12px 0 4px; }
  .gate-card, .action-card-lite { background:rgba(255,255,255,.78); border:1px solid rgba(231,239,236,.92); border-radius:14px; padding:16px; min-height:108px; transition: transform .18s ease, box-shadow .18s ease; }
  .gate-card:hover, .action-card-lite:hover { transform: translateY(-2px); box-shadow:0 16px 30px rgba(98,126,118,.10); }
  .gate-num { display:inline-flex; width:34px; height:34px; align-items:center; justify-content:center; border-radius:999px; background:#fff1e7; color:#a34918; font-weight:850; margin-bottom:10px; }
  .gate-title, .action-card-lite h4 { margin:4px 0 7px; font-size:17px; color:#0f2533; font-weight:850; }
  .gate-body, .action-card-lite p { margin:0; font-size:14px; color:#607177; line-height:1.5; }
  .result-dock { background:rgba(255,255,255,.72); border:1px solid rgba(226,236,232,.92); border-radius:12px; padding:16px; margin-top:12px; box-shadow:0 18px 38px rgba(98,126,118,.07); }
  .analysis-workspace .nav-pills { display:flex; flex-wrap:wrap; gap:8px; margin:12px 0 16px; border-bottom:0; }
  .analysis-workspace .nav-pills > li { float:none; margin:0; }
  .analysis-workspace .nav-pills > li > a { border:1px solid #dce8e4; border-radius:9px; color:#40565d; background:#fff; font-weight:830; padding:9px 14px; }
  .analysis-workspace .nav-pills > li.active > a, .analysis-workspace .nav-pills > li.active > a:focus, .analysis-workspace .nav-pills > li.active > a:hover { color:#0f2533; background:linear-gradient(135deg,#e7f5f0,#fff3e9); border-color:#cfded9; box-shadow:0 10px 20px rgba(98,126,118,.09); }
  .analysis-section { border:1px solid #e5eeeb; border-radius:10px; background:#fff; padding:14px; margin:12px 0; }
  .analysis-section-head { display:flex; align-items:center; justify-content:space-between; gap:12px; margin-bottom:12px; }
  .analysis-section-head h4 { margin:0; color:#0f2533; font-size:16px; font-weight:850; }
  .analysis-section-head span { color:#72848a; font-size:12px; }
  .download-row { display:grid; grid-template-columns: repeat(3,minmax(0,1fr)); gap:10px; align-items:center; }
  .compact-downloads { grid-template-columns: minmax(190px,280px) 1fr; }
  .compact-result-downloads { margin-bottom:10px; }
  .metric-grid { display:grid; grid-template-columns: repeat(4,minmax(0,1fr)); gap:12px; margin-bottom: 12px; }
  .metric-card { background: linear-gradient(180deg,#ffffff,#fbfdfc); border:1px solid #e2ece8; border-radius:10px; padding:14px; }
  .metric-label { color:#6d7d83; font-size:12px; font-weight:730; }
  .metric-value { color:#0f2533; font-size:24px; font-weight:850; margin-top:6px; }
  .metric-sub { color:#74868c; font-size:12px; margin-top:5px; }
  .table-scroll { overflow:auto; max-width:100%; }
  .table { background:#fff; border-radius:10px; overflow:hidden; font-size:13px; }
  .table th { background:#f1f7f5; color:#263a40; white-space:nowrap; }
  .table td { vertical-align:middle !important; color:#344a52; }
  .plot-wrap { background:#fff; border:1px solid #e4eeeb; border-radius:10px; padding:8px; overflow:hidden; }
  .plot-wrap-flow { background:#f7faf8; }
  .tip-box { border-radius:10px; padding:13px 15px; margin:10px 0; line-height:1.65; border:1px solid #dceae5; background:#f4faf8; color:#465f66; }
  .tip-box.warning { background:#fff7ed; border-color:#fed7aa; color:#7c2d12; }
  .tip-title { font-weight:850; color:#263a40; margin-bottom:4px; }
  .tip-body { font-size:13px; }
  .download-plan { background:rgba(255,255,255,.76); border:1px solid #e4eeeb; border-radius:12px; padding:16px; }
  .download-plan-head { display:flex; align-items:flex-start; justify-content:space-between; gap:14px; }
  .mini-link, .file-rec-actions a { display:inline-flex; align-items:center; justify-content:center; min-height:34px; padding:7px 12px; border-radius:9px; background:#fff7ed; border:1px solid #fed7aa; color:#8a3f18; text-decoration:none; font-weight:780; font-size:12px; }
  .muted-line { color:#66787e; line-height:1.65; margin:0; }
  .keyword-strip { display:flex; flex-wrap:wrap; gap:8px; margin:12px 0; }
  .keyword-pill { padding:6px 10px; border-radius:999px; background:#eef7f3; color:#4d746b; font-size:12px; font-weight:760; }
  .route-steps { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
  .route-step { background:#fbfdfc; border:1px solid #e5eeeb; border-radius:10px; padding:12px; display:flex; gap:10px; align-items:flex-start; }
  .route-num { display:inline-flex; align-items:center; justify-content:center; min-width:28px; height:28px; border-radius:999px; background:#fff1e7; color:#9a4a18; font-weight:850; }
  .route-step p { margin:4px 0 0; color:#687b81; font-size:12px; line-height:1.45; }
  .file-rec-grid { display:grid; grid-template-columns: repeat(3,minmax(0,1fr)); gap:14px; margin-top:14px; }
  .file-rec-card { background:#fff; border:1px solid #e3ece9; border-radius:12px; padding:15px; min-height:190px; box-shadow:0 12px 26px rgba(98,126,118,.06); }
  .recommended-file-card { border-color:#f2c7a7; background:linear-gradient(180deg,#fff,#fff8f1); }
  .file-rec-top { display:flex; justify-content:space-between; gap:10px; align-items:center; margin-bottom:8px; }
  .file-rec-module, .file-rec-pos { font-size:11px; font-weight:820; color:#5c7f76; background:#edf7f3; border-radius:999px; padding:4px 8px; }
  .file-rec-card h4 { margin:8px 0; color:#0f2533; font-weight:850; font-size:16px; }
  .file-rec-card p, .file-rec-vars { color:#61757c; line-height:1.55; font-size:13px; }
  .file-rec-actions { display:flex; gap:8px; flex-wrap:wrap; margin-top:10px; }
  .empty-state { min-height:150px; display:flex; flex-direction:column; align-items:center; justify-content:center; text-align:center; background:linear-gradient(135deg,rgba(247,251,250,.86),rgba(255,250,246,.78)); border:1px dashed rgba(195,216,209,.95); border-radius:12px; padding:22px; color:#607177; margin:10px 0 14px; }
  .empty-ring { width:46px; height:46px; border:5px solid #e5f2ee; border-top-color:#ea580c; border-radius:999px; margin-bottom:10px; }
  .upload-status { border-radius:10px; padding:12px 14px; font-size:13px; line-height:1.5; margin:10px 0; border:1px solid #e1ebe7; }
  .upload-status.success { background:#f0faf6; color:#32675d; border-color:#cce5dc; }
  .upload-status.idle { background:#fff7ed; color:#7c2d12; border-color:#fed7aa; }
  .error-box { background:#fff5f5; border:1px solid #f4c7c1; color:#8f1f1f; border-radius:10px; padding:12px; margin:10px 0; }
  .template-card { background:#fff; border:1px solid #e3ece9; border-radius:12px; padding:15px; margin-bottom:14px; }
  .template-card-head { display:flex; align-items:center; justify-content:space-between; gap:10px; border-bottom:1px solid #edf2f0; padding-bottom:10px; margin-bottom:10px; }
  .template-card h4 { margin:0; font-size:16px; font-weight:850; color:#0f2533; }
  .template-tag { background:#fff1e7; color:#9b4f1f; border-radius:999px; padding:5px 10px; font-size:12px; font-weight:820; }
  .template-card-body, .template-box { white-space:pre-wrap; color:#40565d; line-height:1.72; font-size:14px; }
  .home-note { color:#60747b; font-size:16px; line-height:1.75; margin:0; }
  body {
    background: linear-gradient(180deg, #f6faf8 0%, #f3f7f6 100%);
  }
  .app-shell { max-width: 1320px; }
  .hero {
    background: #ffffff;
    border-radius: 14px;
    padding: 30px 34px;
    margin-bottom: 10px;
    border-color: #dfe9e5;
    box-shadow: 0 18px 45px rgba(34, 64, 58, 0.08);
  }
  .hero-kicker { color:#54746b; letter-spacing:.08em; font-size:12px; margin-bottom:11px; }
  .hero-title { font-size: 34px; color:#102a35; margin-bottom: 10px; line-height:1.28; }
  .hero-subtitle { max-width: 660px; font-size: 16px; line-height: 1.58; color:#53656b; }
  .hero-actions { margin-top: 20px; }
  .hero-action { min-height:52px; border-radius:10px; box-shadow:none; }
  .hero-action.primary { background:#15343f; color:#fff; border-color:#15343f; }
  .hero-action.primary .hero-action-sub { color:rgba(255,255,255,.72); }
  .hero-action.secondary { background:#f8fbfa; }
  .hero-stat { border-radius:10px; background:#f8fbfa; box-shadow:none; padding:17px 12px; }
  .hero-stat .num { color:#15343f; font-size:28px; }
  .hero-stat .label { color:#607178; font-size:12px; }
  .governance-strip {
    display:flex;
    align-items:center;
    justify-content:space-between;
    gap:14px;
    background:#ffffff;
    border:1px solid #dfe9e5;
    border-radius:12px;
    padding:12px 16px;
    margin:0 0 12px;
    color:#43565c;
    box-shadow:0 10px 26px rgba(34,64,58,.05);
  }
  .governance-strip strong { color:#15343f; font-weight:860; }
  .governance-strip span { color:#6a7b80; font-size:13px; }
  .learning-rail { border-radius:12px; box-shadow:none; background:#fff; }
  .path-card { min-height:82px; border-radius:9px; padding:13px 13px 12px; background:#fbfdfc; }
  .path-step { width:28px; height:28px; margin-bottom:7px; }
  .path-title { font-size:15px; }
  .path-text { font-size:12px; }
  .soft-card { border-radius:12px; background:#ffffff; box-shadow:0 14px 34px rgba(34,64,58,.06); }
  .step-head { gap:14px; border-bottom:1px solid #e7efec; padding-bottom:15px; }
  .step-badge { min-width:74px; min-height:34px; border-radius:8px; background:#15343f; box-shadow:none; }
  .step-title { font-size:24px; color:#102a35; }
  .step-desc { font-size:14px; line-height:1.55; color:#66767c; }
  .eyebrow { color:#6a837c; font-size:11px; font-weight:880; letter-spacing:.10em; text-transform:uppercase; margin-bottom:6px; }
  .executive-grid { display:grid; grid-template-columns:minmax(0,1.15fr) minmax(320px,.85fr); gap:16px; }
  .blueprint-card {
    background:linear-gradient(180deg,#ffffff,#f9fcfb);
    border:1px solid #e2ece8;
    border-radius:12px;
    padding:18px;
  }
  .blueprint-head { display:flex; align-items:flex-start; justify-content:space-between; gap:16px; margin-bottom:14px; }
  .blueprint-head h3 { margin:0; color:#102a35; font-size:22px; font-weight:880; }
  .status-pill { display:inline-flex; align-items:center; min-height:28px; padding:6px 10px; border-radius:999px; background:#eef7f3; color:#4c746b; font-size:12px; font-weight:820; white-space:nowrap; }
  .blueprint-grid { display:grid; grid-template-columns:repeat(2,minmax(0,1fr)); gap:10px; }
  .blueprint-item { border:1px solid #e5eeeb; border-radius:10px; padding:13px; background:#fff; min-height:126px; }
  .blueprint-item span { display:block; color:#6f8187; font-size:11px; font-weight:820; text-transform:uppercase; margin-bottom:6px; }
  .blueprint-item strong { display:block; color:#102a35; font-size:15px; line-height:1.35; margin-bottom:8px; }
  .blueprint-item p { margin:0; color:#607278; font-size:13px; line-height:1.5; }
  .fit-board { display:grid; grid-template-columns:1fr; gap:10px; }
  .fit-card { border:1px solid #e4eeeb; border-left:4px solid #86b7aa; border-radius:10px; padding:14px 15px; background:#fff; }
  .fit-card span { color:#6b7d83; font-size:12px; font-weight:820; }
  .fit-card h4 { margin:5px 0 6px; color:#102a35; font-size:16px; font-weight:880; }
  .fit-card p { margin:0; color:#65767c; font-size:13px; line-height:1.5; }
  .fit-good { border-left-color:#4d8f7f; }
  .fit-mid { border-left-color:#d6a35f; }
  .fit-bad { border-left-color:#d36b51; }
  .deliverable-strip {
    display:grid;
    grid-template-columns:1fr 1fr;
    gap:12px;
    margin-top:16px;
  }
  .deliverable-strip > div {
    border:1px solid #e4eeeb;
    border-radius:10px;
    padding:13px 14px;
    background:#fbfdfc;
  }
  .deliverable-strip strong { display:block; color:#102a35; font-size:14px; margin-bottom:5px; }
  .deliverable-strip span { color:#65777d; font-size:13px; line-height:1.45; }
  .download-control { position:sticky; top:12px; }
  .control-panel-note { margin:10px 0 14px; color:#65777d; line-height:1.55; font-size:13px; }
  .download-console {
    background:#fff;
    border:1px solid #e1ebe7;
    border-radius:12px;
    padding:18px;
  }
  .download-console-main { display:flex; align-items:flex-start; justify-content:space-between; gap:16px; margin-bottom:15px; }
  .download-title { color:#102a35; font-size:22px; font-weight:880; line-height:1.25; }
  .download-sub { color:#66777d; font-size:13px; line-height:1.45; margin-top:6px; }
  .download-actions { display:flex; gap:8px; flex-wrap:wrap; justify-content:flex-end; }
  .primary-link { background:#15343f !important; border-color:#15343f !important; color:#fff !important; }
  .package-brief { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; margin-bottom:14px; }
  .brief-item { background:#f8fbfa; border:1px solid #e5eeeb; border-radius:10px; padding:12px; min-height:84px; }
  .brief-item span { display:block; color:#718188; font-size:11px; font-weight:820; text-transform:uppercase; margin-bottom:6px; }
  .brief-item strong { color:#102a35; font-size:13px; line-height:1.4; }
  .download-steps { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
  .download-step { border:1px solid #e5eeeb; border-radius:10px; padding:12px; background:#fff; display:flex; gap:10px; align-items:flex-start; }
  .download-step.active { border-color:#cfded8; background:#f2f8f5; }
  .download-step span { display:inline-flex; align-items:center; justify-content:center; min-width:30px; height:30px; border-radius:8px; background:#15343f; color:#fff; font-size:12px; font-weight:850; }
  .download-step strong { color:#102a35; font-size:14px; }
  .download-step p { margin:4px 0 0; color:#66777d; font-size:12px; line-height:1.45; }
  .source-board { display:grid; grid-template-columns:repeat(3,minmax(0,1fr)); gap:12px; }
  .source-card { background:#fff; border:1px solid #e3ece9; border-radius:12px; padding:16px; min-height:172px; }
  .source-card.recommended { border-color:#cfded8; background:linear-gradient(180deg,#ffffff,#f6faf8); }
  .source-tag { display:inline-flex; padding:5px 8px; border-radius:999px; background:#eef7f3; color:#5f7f76; font-size:11px; font-weight:850; margin-bottom:9px; }
  .source-card h4 { margin:0 0 8px; color:#102a35; font-size:17px; font-weight:880; }
  .source-card p { color:#607278; font-size:13px; line-height:1.55; min-height:60px; margin:0 0 12px; }
  .package-table-wrap { grid-column:1 / -1; background:#fff; border:1px solid #e3ece9; border-radius:12px; padding:16px; }
  .package-table { width:100%; border-collapse:collapse; font-size:13px; }
  .package-table th { width:120px; color:#102a35; background:#f3f8f6; font-weight:850; white-space:nowrap; }
  .package-table th, .package-table td { border-bottom:1px solid #edf2f0; padding:10px 11px; vertical-align:top; }
  .package-table td { color:#52676e; line-height:1.45; }
  .package-table tr:last-child th, .package-table tr:last-child td { border-bottom:0; }
  .preflight-grid { display:grid; grid-template-columns:repeat(4,minmax(0,1fr)); gap:10px; }
  .preflight-item { border:1px solid #e5eeeb; border-radius:10px; background:#fbfdfc; padding:12px; min-height:112px; }
  .preflight-item span { display:block; color:#6d827b; font-size:11px; font-weight:860; text-transform:uppercase; margin-bottom:6px; }
  .preflight-item strong { display:block; color:#102a35; font-size:13px; line-height:1.35; margin-bottom:7px; }
  .preflight-item p { margin:0; color:#66777d; font-size:12px; line-height:1.45; }
  @media (max-width: 980px) {
    .hero, .home-main { grid-template-columns:1fr; }
    .learning-rail, .route-steps, .file-rec-grid, .metric-grid, .download-row, .gate-grid, .executive-grid, .blueprint-grid, .deliverable-strip, .package-brief, .download-steps, .source-board, .preflight-grid { grid-template-columns:1fr; }
    .governance-strip, .download-console-main { flex-direction:column; align-items:flex-start; }
    .download-actions { justify-content:flex-start; }
    .hero-title { font-size:30px; }
  }
"))

exposure_choices <- c(
  "多病共存（>=2种慢病）" = "multimorbidity",
  "慢病数量" = "chronic_count",
  "高血压" = "hypertension",
  "糖尿病" = "diabetes",
  "短睡眠（<6小时）" = "sleep_short",
  "社会活动不足" = "social_inactive",
  "BMI" = "bmi",
  "握力" = "grip_strength"
)

outcome_choices <- c(
  "抑郁症状（CES-D10 >=10）" = "depressive_symptoms",
  "ADL/IADL 功能受限" = "adl_any",
  "低认知功能" = "cognition_low",
  "多病共存" = "multimorbidity",
  "抑郁量表分数" = "depression_score",
  "认知总分" = "cognition_score"
)

ui <- fluidPage(
  style_block,
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "css/charls-workbench.css?v=20260526-basicpicture")
  ),
  div(
    class = "app-shell",
    tags$header(
      class = "topbar",
      div(
        class = "topbar-left",
        h1("CHARLS 纵向研究工作台"),
        span(class = "topbar-sub", "Clinical Longitudinal Research Workbench")
      ),
      div(
        class = "flow-line",
        span(class = "is-active", "定题"),
        span("下载"),
        span("上传"),
        span("分析"),
        span("写作")
      )
    ),
    tags$section(
      class = "command-hero",
      div(
        class = "command-copy",
        div(class = "hero-kicker", "CHARLS OPERATIONS"),
        div(class = "hero-title", "从官方数据到论文交付的一键式工作流"),
        div(class = "hero-subtitle", "面向 CHARLS / Harmonized CHARLS 的下载规格、字段清洗、纵向分析、出版级图表、表格和写作模板。")
      ),
      div(
        class = "hero-actions",
        hero_action("jump_download", "配置数据包", "官方路径与变量规格", "primary"),
        hero_action("jump_upload", "上传分析", "CSV/DTA/SAV/RDS/XLSX", "secondary"),
        hero_action("jump_results", "查看结果", "Table 1 + Figures", "secondary")
      ),
      div(class = "summary-strip",
        div(class = "summary-card", span("Waves"), strong("5"), tags$small("2011-2020")),
        div(class = "summary-card", span("Domains"), strong("12+"), tags$small("health modules")),
        div(class = "summary-card", span("Figures"), strong("10"), tags$small("publication PNG")),
        div(class = "summary-card", span("Pipeline"), strong("1"), tags$small("clean to write"))
      )
    ),
    tabsetPanel(
      id = "main_tab",
      type = "pills",
      tabPanel(
        title = "研究设计",
        value = "design",
        div(class = "workbench-grid",
          tags$aside(class = "panel input-panel",
            div(class = "panel-section",
              panel_head("01", "研究边界", "先判断 CHARLS 是否匹配问题"),
              div(class = "status-msg info", "适合老年健康、慢病、功能、认知、心理健康和社会因素的横断面或纵向研究。")
            ),
            div(class = "panel-section",
              panel_head("02", "最小口径", "ID / wave-year / exposure / outcome"),
              div(class = "keyword-strip",
                span(class = "keyword-pill", "45+ 社区人群"),
                span(class = "keyword-pill", "至少 2 个波次"),
                span(class = "keyword-pill", "codebook 复核"),
                span(class = "keyword-pill", "缺失透明报告")
              )
            ),
            div(class = "panel-section panel-section-action",
              actionButton("jump_download_design", "进入数据包配置", class = "btn-generate")
            )
          ),
          tags$section(class = "center-panel",
            div(class = "overview-panel",
              panel_head("概览", "研究设计控制台", "确认人群、暴露、结局与波次，确保问题可被数据支撑。"),
              div(class = "summary-strip",
                div(class = "summary-card", span("Population"), strong("45+"), tags$small("community adults")),
                div(class = "summary-card", span("Design"), strong("Longitudinal"), tags$small("cohort waves")),
                div(class = "summary-card", span("Output"), strong("Tables"), tags$small("figures + report")),
                div(class = "summary-card", span("Review"), strong("Codebook"), tags$small("before submit"))
              )
            ),
            tags$article(class = "analysis-card",
              div(class = "executive-grid",
                study_blueprint_panel(),
                div(study_fit_panel(), deliverable_panel())
              )
            )
          )
        )
      ),
      tabPanel(
        title = "数据包",
        value = "download",
        div(class = "workbench-grid",
          tags$aside(class = "panel input-panel",
            div(class = "panel-section",
              panel_head("01", "主题配置", "生成下载规格"),
              selectInput("download_topic", "研究主题", choices = setNames(charls_topic_catalog()$topic, charls_topic_catalog()$title), selected = "multimorbidity_depression"),
              div(class = "control-panel-note", "导出数据后同步保存 codebook，上传阶段会自动识别常见 CHARLS 与 Harmonized CHARLS 字段。")
            ),
            div(class = "panel-section",
              panel_head("02", "本地模板", "清单、变量记录和复现代码"),
              resource_button("download_official_manifest", "官方清单 CSV"),
              resource_button("download_variable_template", "变量记录模板"),
              resource_button("download_analysis_code", "可复现 R 代码")
            ),
            div(class = "panel-section panel-section-action",
              actionButton("jump_upload_download", "进入上传清洗", class = "btn-generate")
            )
          ),
          tags$section(class = "center-panel",
            div(class = "overview-panel", uiOutput("download_plan_ui")),
            tags$article(class = "analysis-card",
              div(class = "analysis-head", h3("官方路径与文件规格"), span("links / codebook / upload rules")),
              uiOutput("official_cards_ui")
            )
          )
        )
      ),
      tabPanel(
        title = "上传清洗",
        value = "upload",
        div(class = "workbench-grid",
          tags$aside(class = "panel input-panel",
            div(class = "panel-section",
              panel_head("01", "数据来源", "演示数据或本地文件"),
              radioButtons("data_source", "数据来源", choices = c("演示数据" = "demo", "上传本地文件" = "upload"), selected = "demo"),
              conditionalPanel(
                "input.data_source == 'upload'",
                fileInput("charls_file", "上传 CHARLS 文件", accept = c(".csv", ".tsv", ".txt", ".dta", ".sav", ".rds", ".xlsx", ".xls"))
              ),
              resource_button("download_example_csv", "下载演示数据 CSV")
            ),
            div(class = "panel-section",
              panel_head("02", "变量口径", "暴露、结局和年龄窗口"),
              selectInput("exposure", "暴露变量", choices = exposure_choices, selected = "multimorbidity"),
              selectInput("outcome", "结局变量", choices = outcome_choices, selected = "depressive_symptoms"),
              numericInput("min_age", "最低年龄", value = 45, min = 18, max = 100, step = 1),
              fluidRow(
                column(6, numericInput("start_year", "开始年份", value = 2011, step = 1)),
                column(6, numericInput("end_year", "结束年份", value = 2020, step = 1))
              )
            ),
            div(class = "panel-section panel-section-action",
              actionButton("run_analysis", "重新生成分析", class = "btn-generate"),
              uiOutput("upload_status_ui"),
              uiOutput("data_error_ui")
            )
          ),
          tags$section(class = "center-panel",
            div(class = "overview-panel",
              panel_head("概览", "字段体检", "自动识别核心字段、样本规模、年份范围和当前分析口径。"),
              uiOutput("auto_mapping_ui"),
              div(class = "table-scroll", uiOutput("file_inventory_ui")),
              uiOutput("cleaning_report_ui")
            ),
            tags$article(class = "analysis-card",
              div(class = "analysis-head", h3("数据预览"), span("first 12 rows")),
              div(class = "table-scroll", tableOutput("data_preview"))
            )
          )
        )
      ),
      tabPanel(
        title = "图表分析",
        value = "analysis",
        div(class = "workbench-grid",
          tags$aside(class = "panel input-panel",
            div(class = "panel-section",
              panel_head("01", "结果结构", "表格、模型和报告"),
              div(class = "keyword-strip",
                span(class = "keyword-pill", "Table 1"),
                span(class = "keyword-pill", "model ladder"),
                span(class = "keyword-pill", "clean report"),
                span(class = "keyword-pill", "manuscript text")
              ),
              div(class = "status-msg info", "下载按钮放在对应表格或图形下方，避免误下错文件。")
            ),
            div(class = "panel-section",
              panel_head("02", "图形清单", "10 张出版级 PNG"),
              div(class = "keyword-strip",
                span(class = "keyword-pill", "flow"),
                span(class = "keyword-pill", "retention"),
                span(class = "keyword-pill", "trajectory"),
                span(class = "keyword-pill", "profile"),
                span(class = "keyword-pill", "correlation"),
                span(class = "keyword-pill", "forest")
              )
            ),
            div(class = "panel-section panel-section-action",
              actionButton("jump_write_analysis", "进入写作导出", class = "btn-generate")
            )
          ),
          tags$section(class = "center-panel",
            div(class = "overview-panel",
              panel_head("概览", "图表分析工作区", "样本流程、Table 1、纵向轨迹、模型阶梯、转归矩阵、热图和森林图。")
            ),
            tags$article(class = "analysis-card", uiOutput("analysis_workspace_ui"))
          )
        )
      ),
      tabPanel(
        title = "写作导出",
        value = "writing",
        div(class = "workbench-grid",
          tags$aside(class = "panel input-panel",
            div(class = "panel-section",
              panel_head("01", "写作材料", "论文骨架与投稿核对"),
              resource_button("download_template", "下载论文模板 TXT"),
              resource_button("download_checklist", "下载投稿核对清单 CSV"),
              resource_button("download_resources", "下载资源目录 CSV"),
              resource_button("download_analysis_report", "下载分析报告 TXT")
            ),
            div(class = "panel-section",
              panel_head("02", "投稿提醒", "正式稿前人工复核"),
              div(class = "status-msg warning", "自动写作内容是结构化初稿。投稿前请逐项复核变量定义、缺失编码、权重、排除标准和图注。")
            )
          ),
          tags$section(class = "center-panel",
            div(class = "overview-panel",
              panel_head("概览", "写作与投稿材料", "把自动结果当作骨架，正式投稿前按 codebook 和研究方案复核。")
            ),
            tags$article(class = "analysis-card", uiOutput("abstract_template_ui")),
            tags$article(class = "analysis-card", uiOutput("methods_template_ui")),
            tags$article(class = "analysis-card", uiOutput("results_template_ui")),
            tags$article(class = "analysis-card", uiOutput("discussion_template_ui")),
            tags$article(class = "analysis-card", div(class = "analysis-head", h3("投稿核对清单"), span("submission checklist")), div(class = "table-scroll", tableOutput("checklist_table")))
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  analysis_error <- reactiveVal(NULL)
  upload_status <- reactiveVal(list(state = "idle", message = "当前使用内置演示数据。上传 CHARLS 文件后会自动识别字段。"))

  observeEvent(input$jump_download, updateTabsetPanel(session, "main_tab", selected = "download"), ignoreInit = TRUE)
  observeEvent(input$jump_download_design, updateTabsetPanel(session, "main_tab", selected = "download"), ignoreInit = TRUE)
  observeEvent(input$jump_upload, updateTabsetPanel(session, "main_tab", selected = "upload"), ignoreInit = TRUE)
  observeEvent(input$jump_upload_download, updateTabsetPanel(session, "main_tab", selected = "upload"), ignoreInit = TRUE)
  observeEvent(input$jump_results, updateTabsetPanel(session, "main_tab", selected = "analysis"), ignoreInit = TRUE)
  observeEvent(input$jump_write_analysis, updateTabsetPanel(session, "main_tab", selected = "writing"), ignoreInit = TRUE)

  raw_data <- reactive({
    if (identical(input$data_source, "upload")) {
      req(input$charls_file)
      upload_status(list(state = "success", message = paste0("已上传：", input$charls_file$name)))
      read_charls_file(input$charls_file$datapath, input$charls_file$name)
    } else {
      upload_status(list(state = "idle", message = "当前使用内置演示数据。可直接查看完整清洗、分析、绘图与写作链路。"))
      standardize_charls_data(make_example_charls())
    }
  })

  observe({
    d <- raw_data()
    yrs <- sort(unique(d$year[is.finite(d$year)]))
    if (length(yrs) > 0) {
      updateNumericInput(session, "start_year", value = min(yrs))
      updateNumericInput(session, "end_year", value = max(yrs))
    }
  })

  result <- reactive({
    d <- raw_data()
    tryCatch({
      analysis_error(NULL)
      analyze_charls(
        d,
        exposure = input$exposure %||% "multimorbidity",
        outcome = input$outcome %||% "depressive_symptoms",
        min_age = input$min_age %||% 45,
        start_year = input$start_year,
        end_year = input$end_year
      )
    }, error = function(err) {
      analysis_error(conditionMessage(err))
      NULL
    })
  })

  observeEvent(input$run_analysis, {
    r <- result()
    if (is.null(r)) {
      showNotification("未生成分析，请检查上传数据、年份和变量口径。", type = "error", duration = 3)
    } else {
      upload_status(list(state = "success", message = paste0("已生成分析：", r$clean$exposure_label, " -> ", r$clean$outcome_label, "；N=", r$clean$respondent_n, "。")))
      showNotification("分析集已生成", type = "message", duration = 3)
    }
  }, ignoreInit = TRUE)

  output$fit_table <- compact_table(charls_database_fit_table())
  output$readiness_table <- compact_table(charls_readiness_questions())
  output$official_steps_table <- compact_table(charls_official_steps())
  output$download_plan_ui <- renderUI(download_plan_panel(input$download_topic %||% "multimorbidity_depression"))
  output$official_cards_ui <- renderUI(official_cards(input$download_topic %||% "multimorbidity_depression"))

  output$data_error_ui <- renderUI({
    err <- analysis_error()
    if (is.null(err)) return(NULL)
    div(class = "error-box", paste("未生成：", err))
  })

  output$upload_status_ui <- renderUI({
    st <- upload_status()
    div(class = paste("upload-status", st$state), st$message)
  })

  output$auto_mapping_ui <- renderUI({
    d <- raw_data()
    r <- result()
    tagList(
      div(class = "upload-status success", paste0("已识别：", format(nrow(d), big.mark = ","), " 条波次记录；", format(length(unique(d$id)), big.mark = ","), " 名受访者；年份 ", min(d$year, na.rm = TRUE), "-", max(d$year, na.rm = TRUE), "。")),
      div(class = "tip-box info", if (is.null(r)) "请检查左侧变量口径。" else paste0("当前分析：", r$clean$exposure_label, " -> ", r$clean$outcome_label, "；baseline 到 latest。"))
    )
  })

  output$file_inventory_ui <- renderUI({
    div(class = "table-scroll compact-table", simple_table_ui(charls_field_summary(raw_data())))
  })

  output$cleaning_report_ui <- renderUI({
    r <- result()
    if (is.null(r)) return(NULL)
    div(
      class = "result-dock",
      div(class = "metric-grid",
        metric_card("原始记录", format(r$clean$raw_n, big.mark = ","), "导入后"),
        metric_card("分析记录", format(r$clean$records_n, big.mark = ","), "关键变量完整"),
        metric_card("受访者", format(r$clean$respondent_n, big.mark = ","), "baseline/latest"),
        metric_card("年份", paste0(r$clean$start_year, "-", r$clean$end_year), paste0("age >= ", r$clean$min_age))
      ),
      div(class = "download-row",
        downloadButton("download_clean_data_step3", "清洗后数据 CSV", class = "download-btn"),
        downloadButton("download_clean_report_step3", "清洗报告 TXT", class = "download-btn"),
        actionButton("go_results", "进入图表与报告", class = "btn calc-btn")
      )
    )
  })

  observeEvent(input$go_results, updateTabsetPanel(session, "main_tab", selected = "analysis"), ignoreInit = TRUE)

  output$data_preview <- compact_table(head(result()$clean$analysis, 12))

  output$analysis_workspace_ui <- renderUI({
    r <- result()
    if (is.null(r)) return(empty_state("暂无结果", "先上传 CHARLS 文件或使用演示数据，并确认暴露、结局、年龄和年份。"))
    div(
      class = "analysis-workspace",
      tabsetPanel(
        id = "analysis_tab",
        type = "pills",
        tabPanel(
          "总览",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("样本质控"), span("记录数、受访者、波次和变量完整性")),
            uiOutput("quality_metrics")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("样本流程"), span("Figure 1")),
            div(class = "plot-wrap plot-wrap-flow", plotOutput("flow_plot", height = "620px")),
            br(),
            div(class = "table-scroll", tableOutput("flow_table_analysis")),
            br(),
            downloadButton("download_flow", "下载 Figure 1 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("变量完整性"), span("关键字段缺失率")),
            div(class = "plot-wrap", plotOutput("missingness_plot", height = "580px")),
            br(),
            downloadButton("download_missingness", "下载完整性图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("样本保留与随访结构"), span("wave-level retention")),
            div(class = "plot-wrap", plotOutput("retention_plot", height = "620px")),
            br(),
            downloadButton("download_retention", "下载随访结构图 PNG", class = "download-btn")
          )
        ),
        tabPanel(
          "Table 1",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("基线特征"), span("按暴露组")),
            div(class = "table-scroll", tableOutput("table1")),
            br(),
            downloadButton("download_table1", "下载 Table 1 CSV", class = "download-btn")
          )
        ),
        tabPanel(
          "模型",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("模型阶梯"), span("crude / demographics / adjusted")),
            div(class = "plot-wrap", plotOutput("model_ladder_plot", height = "560px")),
            br(),
            downloadButton("download_model_plot", "下载模型阶梯图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("模型结果表"), span("baseline-to-latest")),
            div(class = "table-scroll", tableOutput("model_table")),
            br(),
            downloadButton("download_model", "下载模型结果 CSV", class = "download-btn")
          )
        ),
        tabPanel(
          "图形",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("纵向轨迹图"), span("wave-level trajectory")),
            div(class = "plot-wrap", plotOutput("trajectory_plot", height = "620px")),
            br(),
            downloadButton("download_trajectory", "下载轨迹图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("基线健康画像"), span("clinical profile matrix")),
            div(class = "plot-wrap", plotOutput("baseline_profile_plot", height = "680px")),
            br(),
            downloadButton("download_baseline_profile", "下载基线画像 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("baseline-latest 转归矩阵"), span("transition")),
            div(class = "plot-wrap", plotOutput("transition_plot", height = "560px")),
            br(),
            div(class = "table-scroll", tableOutput("transition_table")),
            br(),
            downloadButton("download_transition", "下载转归图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("健康域热图"), span("depression / ADL / cognition / sleep")),
            div(class = "plot-wrap", plotOutput("health_profile_plot", height = "620px")),
            br(),
            downloadButton("download_health_profile", "下载健康域热图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("年龄-风险梯度"), span("age x exposure risk")),
            div(class = "plot-wrap", plotOutput("age_gradient_plot", height = "560px")),
            br(),
            downloadButton("download_age_gradient", "下载年龄风险图 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("健康域相关矩阵"), span("correlation map")),
            div(class = "plot-wrap", plotOutput("health_correlation_plot", height = "720px")),
            br(),
            downloadButton("download_health_correlation", "下载相关矩阵 PNG", class = "download-btn")
          ),
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("亚组森林图"), span("sex / age / residence / education")),
            div(class = "plot-wrap", plotOutput("forest_plot", height = "660px")),
            br(),
            div(class = "table-scroll", tableOutput("forest_table")),
            br(),
            downloadButton("download_forest", "下载森林图 PNG", class = "download-btn")
          )
        ),
        tabPanel(
          "报告",
          div(class = "analysis-section",
            div(class = "analysis-section-head", h4("结果解读"), span("可改写进 Results")),
            uiOutput("interpretation_ui"),
            br(),
            downloadButton("download_interpretation", "下载结果解读 TXT", class = "download-btn")
          )
        )
      )
    )
  })

  output$quality_metrics <- renderUI({
    r <- result()
    if (is.null(r)) return(empty_state("等待数据", "上传后显示质控。"))
    div(class = "metric-grid",
      metric_card("原始记录", format(r$clean$raw_n, big.mark = ","), "导入后"),
      metric_card("分析记录", format(r$clean$records_n, big.mark = ","), "关键变量完整"),
      metric_card("受访者", format(r$clean$respondent_n, big.mark = ","), "唯一 ID"),
      metric_card("波次/年份", paste0(r$clean$start_year, "-", r$clean$end_year), paste0(r$clean$exposure_label, " -> ", r$clean$outcome_label))
    )
  })

  output$flow_table_analysis <- compact_table(result()$flow)
  output$table1 <- compact_table(result()$table1)
  output$model_table <- compact_table(result()$model_table)
  output$transition_table <- compact_table(result()$transition)
  output$forest_table <- compact_table({
    f <- result()$forest
    if (is.null(f) || nrow(f) == 0) data.frame(提示 = "当前亚组样本或事件数不足，森林图表暂不生成。", stringsAsFactors = FALSE) else f[, c("Subgroup", "N", "Events", "OR (95% CI)", "p"), drop = FALSE]
  })

  output$flow_plot <- renderPlot(draw_charls_flow_plot(result()), res = 110, execOnResize = TRUE)
  output$missingness_plot <- renderPlot(draw_missingness_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$retention_plot <- renderPlot(draw_retention_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$trajectory_plot <- renderPlot(draw_trajectory_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$baseline_profile_plot <- renderPlot(draw_baseline_profile_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$model_ladder_plot <- renderPlot(draw_model_ladder_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$transition_plot <- renderPlot(draw_transition_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$health_profile_plot <- renderPlot(draw_health_profile_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$age_gradient_plot <- renderPlot(draw_age_gradient_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$health_correlation_plot <- renderPlot(draw_health_correlation_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)
  output$forest_plot <- renderPlot(draw_forest_plot(result(), preview = TRUE), res = 100, execOnResize = TRUE)

  output$interpretation_ui <- renderUI({
    div(class = "template-box", paste(c("结果解读", result()$insights, "", "写作提醒", "1. Methods 必须写清 CHARLS 数据版本、波次、变量定义和缺失处理。", "2. 图注需说明 baseline/latest 的定义、暴露组、结局阈值和调整变量。", "3. 自动结果是初稿，正式投稿前要按 codebook 逐项复核。"), collapse = "\n\n"))
  })

  output$abstract_template_ui <- renderUI({
    paper <- result()$paper
    tagList(
      template_card("标题模板（Title）", "Template", paper$title),
      template_card("摘要模板（Abstract）", "4 段式", paste(paper$abstract, collapse = "\n\n"))
    )
  })
  output$methods_template_ui <- renderUI(template_card("Methods 方法学模板", "CHARLS longitudinal", paste(result()$paper$methods, collapse = "\n\n")))
  output$results_template_ui <- renderUI(template_card("Results 结果写作模板", "Table 1 + 轨迹 + 模型", paste(result()$paper$results, collapse = "\n\n")))
  output$discussion_template_ui <- renderUI(template_card("Discussion 讨论模板", "人工润色", paste(result()$paper$discussion, collapse = "\n\n")))
  output$checklist_table <- compact_table(charls_submission_checklist())

  output$download_example_csv <- downloadHandler(filename = function() "charls_longitudinal_demo.csv", content = function(file) write_csv_excel(make_example_charls(), file))
  output$download_official_manifest <- downloadHandler(filename = function() "charls_official_download_manifest.csv", content = function(file) write_csv_excel(charls_download_manifest(input$download_topic %||% "multimorbidity_depression"), file))
  output$download_variable_template <- downloadHandler(filename = function() "charls_variable_record_template.csv", content = function(file) write_csv_excel(charls_variable_template(), file))
  output$download_analysis_code <- downloadHandler(filename = function() "charls_reproducible_analysis.R", content = function(file) writeLines(make_analysis_code(), file, useBytes = TRUE))
  output$download_clean_data <- downloadHandler(filename = function() "charls_clean_analysis_ready.csv", content = function(file) write_csv_excel(result()$clean$analysis, file))
  output$download_clean_data_step3 <- downloadHandler(filename = function() "charls_clean_analysis_ready.csv", content = function(file) write_csv_excel(result()$clean$analysis, file))
  output$download_clean_report <- downloadHandler(filename = function() "charls_cleaning_report.txt", content = function(file) writeLines(cleaning_report_lines(result()), file, useBytes = TRUE))
  output$download_clean_report_step3 <- downloadHandler(filename = function() "charls_cleaning_report.txt", content = function(file) writeLines(cleaning_report_lines(result()), file, useBytes = TRUE))
  output$download_analysis_report <- downloadHandler(filename = function() "charls_analysis_report.txt", content = function(file) writeLines(analysis_report_lines(result()), file, useBytes = TRUE))
  output$download_table1 <- downloadHandler(filename = function() "charls_table1.csv", content = function(file) write_csv_excel(result()$table1, file))
  output$download_model <- downloadHandler(filename = function() "charls_model_ladder.csv", content = function(file) write_csv_excel(result()$model_table, file))
  output$download_interpretation <- downloadHandler(filename = function() "charls_result_interpretation.txt", content = function(file) writeLines(c("结果解读", result()$insights), file, useBytes = TRUE))
  output$download_template <- downloadHandler(filename = function() "charls_manuscript_template.txt", content = function(file) writeLines(manuscript_text_lines(result()), file, useBytes = TRUE))
  output$download_checklist <- downloadHandler(filename = function() "charls_submission_checklist.csv", content = function(file) write_csv_excel(charls_submission_checklist(), file))
  output$download_resources <- downloadHandler(filename = function() "charls_resource_catalog.csv", content = function(file) write_csv_excel(charls_resource_catalog(), file))

  output$download_flow <- downloadHandler(filename = function() "charls_cohort_flow.png", content = function(file) { open_plot_device(file, width = 3600, height = 2500, res = 360); draw_charls_flow_plot(result()); dev.off() })
  output$download_missingness <- downloadHandler(filename = function() "charls_variable_completeness.png", content = function(file) { open_plot_device(file, width = 3600, height = 2400, res = 360); draw_missingness_plot(result()); dev.off() })
  output$download_retention <- downloadHandler(filename = function() "charls_cohort_retention.png", content = function(file) { open_plot_device(file, width = 4300, height = 2500, res = 360); draw_retention_plot(result()); dev.off() })
  output$download_trajectory <- downloadHandler(filename = function() "charls_longitudinal_trajectory.png", content = function(file) { open_plot_device(file, width = 3900, height = 2500, res = 360); draw_trajectory_plot(result()); dev.off() })
  output$download_baseline_profile <- downloadHandler(filename = function() "charls_baseline_clinical_profile.png", content = function(file) { open_plot_device(file, width = 3700, height = 2900, res = 360); draw_baseline_profile_plot(result()); dev.off() })
  output$download_model_plot <- downloadHandler(filename = function() "charls_model_ladder.png", content = function(file) { open_plot_device(file, width = 3700, height = 2400, res = 360); draw_model_ladder_plot(result()); dev.off() })
  output$download_transition <- downloadHandler(filename = function() "charls_baseline_latest_transition.png", content = function(file) { open_plot_device(file, width = 3700, height = 2400, res = 360); draw_transition_plot(result()); dev.off() })
  output$download_health_profile <- downloadHandler(filename = function() "charls_health_domain_matrix.png", content = function(file) { open_plot_device(file, width = 3900, height = 2500, res = 360); draw_health_profile_plot(result()); dev.off() })
  output$download_age_gradient <- downloadHandler(filename = function() "charls_age_risk_gradient.png", content = function(file) { open_plot_device(file, width = 3700, height = 2300, res = 360); draw_age_gradient_plot(result()); dev.off() })
  output$download_health_correlation <- downloadHandler(filename = function() "charls_health_domain_correlation.png", content = function(file) { open_plot_device(file, width = 3800, height = 3300, res = 360); draw_health_correlation_plot(result()); dev.off() })
  output$download_forest <- downloadHandler(filename = function() "charls_subgroup_forest.png", content = function(file) { open_plot_device(file, width = 3700, height = 2600, res = 360); draw_forest_plot(result()); dev.off() })
}

shinyApp(ui, server)
