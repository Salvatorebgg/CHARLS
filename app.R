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

side_nav_ui <- function() {
  tab_button <- function(step, label, tab, active = FALSE) {
    tags$button(
      type = "button",
      class = paste("nav-step charls-side-step", if (active) "active" else ""),
      `data-step` = step,
      `data-tab` = tab,
      onclick = paste0("Shiny.setInputValue('side_nav', '", tab, "', {priority: 'event'});"),
      label
    )
  }
  div(
    class = "side-nav",
    div(class = "brand-mark", "CHARLS分析工具", span(class = "brand-subtitle", "数据下载 · 清洗 · 结果")),
    div(
      class = "step-list",
      div(class = "step-item", tab_button("download", "1. 数据下载", "STEP 01 数据下载", TRUE)),
      div(class = "step-item", tab_button("preprocess", "2. 数据预处理", "STEP 02 数据预处理")),
      div(class = "step-item", tab_button("analysis", "3. 结果", "STEP 03 结果"))
    )
  )
}

charls_download_card <- function(title, desc, url, label = "进入下载") {
  is_local <- grepl("^data/", url)
  div(
    class = "charls-example-item",
    div(
      class = "charls-example-copy",
      strong(title),
      span(desc)
    ),
    tags$a(
      label,
      href = url,
      target = if (is_local) NA else "_blank",
      rel = if (is_local) NA else "noopener noreferrer",
      download = if (is_local) NA else NULL,
      class = "home-xpt-name"
    )
  )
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
    div(strong("交付路径"), span("上传数据 -> 清洗质控 -> 基线表 -> 纵向图 -> 模型表 -> 论文骨架")),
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


# ---- Result-area helpers (aligned with GBD: single active plot + hover download) ----

# Always-visible format buttons for the active visualization plot.
# Server-side downloadHandlers re-render the active plot in the chosen format.
chart_download_menu <- function() {
  div(
    class = "chart-fmt-bar",
    tags$span(class = "chart-fmt-label", "下载当前图："),
    downloadButton("dl_viz_png",  "PNG",  class = "chart-fmt-btn"),
    downloadButton("dl_viz_svg",  "SVG",  class = "chart-fmt-btn"),
    downloadButton("dl_viz_tiff", "TIFF", class = "chart-fmt-btn"),
    downloadButton("dl_viz_pdf",  "PDF",  class = "chart-fmt-btn")
  )
}

appearance_slider <- function(id, label, min, max, value, step) {
  div(
    class = "appearance-section",
    tags$label(class = "appearance-label", label),
    div(
      class = "slider-row",
      tags$input(type = "range", class = "app-slider", id = id, min = min, max = max, value = value, step = step),
      span(class = "slider-val", id = paste0("val_", id), as.character(value))
    )
  )
}

appearance_color <- function(id, label, value = "#2F7775") {
  div(
    class = "appearance-section",
    tags$label(class = "appearance-label", label),
    div(
      class = "color-input-row",
      tags$input(type = "color", class = "app-color", id = id, value = value),
      span(class = "color-chip", id = paste0("chip_", id), toupper(value))
    )
  )
}

# Shared visualization settings panel (live theme / title / colors / size).
viz_settings_panel <- function() {
  tags$aside(
    class = "chart-settings-panel",
    tags$h4("图形参数"),
    div(class = "appearance-section", tags$label(class = "appearance-label", "图表主题"),
      tags$select(class = "form-select", id = "viz_theme",
        lapply(names(charls_theme_presets()), function(nm) tags$option(value = nm, nm))
      )
    ),
    div(class = "appearance-section", tags$label(class = "appearance-label", "图表标题"),
      tags$input(type = "text", class = "form-select", id = "viz_title", placeholder = "留空使用默认标题")
    ),
    appearance_color("viz_color_a", "系列A色", "#2F7775"),
    appearance_color("viz_color_b", "系列B色", "#D95F33"),
    appearance_slider("viz_width",  "图宽 (px)", 640, 1100, 900, 10),
    appearance_slider("viz_height", "图高 (px)", 420, 900, 620, 10)
  )
}

# Visualization tab button bar (sets input$viz_plot_choice; only the active plot renders).
viz_tab_buttons <- function(reg, active_key) {
  div(class = "chart-variant-tabs viz-tabs",
    lapply(seq_len(nrow(reg)), function(i) {
      tags$button(
        type = "button",
        class = paste("chart-variant-tab viz-tab", if (reg$key[[i]] == active_key) "active" else ""),
        `data-key` = reg$key[[i]],
        onclick = paste0("Shiny.setInputValue('viz_plot_choice','", reg$key[[i]], "',{priority:'event'});"),
        reg$label[[i]]
      )
    })
  )
}

text_workbench <- function(..., side = NULL, cls = "") {
  div(
    class = paste("text-workbench", cls),
    div(class = "text-preview-main", ...),
    if (!is.null(side)) tags$aside(class = "chart-settings-panel text-settings-panel", side)
  )
}

variant_tabs <- function(group, items, actions = NULL) {
  div(
    class = "result-view-stack",
    div(
      class = "chart-variant-tabs-row",
      div(
        class = "chart-variant-tabs",
        lapply(seq_along(items), function(i) {
          item <- items[[i]]
          tags$button(
            type = "button",
            class = paste("chart-variant-tab", if (i == 1) "active" else ""),
            `data-group` = group,
            `data-target` = item$id,
            item$label
          )
        })
      ),
      if (!is.null(actions)) div(class = "variant-tabs-actions", actions)
    ),
    div(
      class = "variant-pane-host",
      lapply(seq_along(items), function(i) {
        item <- items[[i]]
        div(class = paste("variant-pane", if (i == 1) "active" else ""), id = item$id, `data-group` = group,
          item$body
        )
      })
    )
  )
}

# ---- JS: sidebar sync + variant tabs + download menu (aligned with NHANES_fix_zhong) ----
statdesc_sync_script <- tags$script(HTML("
  (function() {
    var tabToStep = {
      'STEP 01 数据下载': 'download',
      'STEP 02 数据预处理': 'preprocess',
      'STEP 03 结果': 'analysis'
    };

    window.syncCharlsSideNav = function(tab) {
      var step = tabToStep[tab] || 'download';
      document.querySelectorAll('.charls-side-step').forEach(function(btn) {
        btn.classList.toggle('active', btn.getAttribute('data-step') === step);
      });
    };

    document.addEventListener('shiny:inputchanged', function(event) {
      if (event && event.name === 'main_tab') window.syncCharlsSideNav(event.value);
    });
    Shiny.addCustomMessageHandler('syncSideNav', function(tab) { window.syncCharlsSideNav(tab); });

    // variant tab switching (discussion sub-tabs; pure CSS, no server roundtrip)
    document.addEventListener('click', function(event) {
      var tab = event.target && event.target.closest ? event.target.closest('.chart-variant-tab:not(.viz-tab)') : null;
      if (!tab) return;
      var group = tab.getAttribute('data-group');
      var target = tab.getAttribute('data-target');
      if (!group || !target) return;
      document.querySelectorAll('.chart-variant-tab[data-group=\"' + group + '\"]').forEach(function(b) {
        b.classList.toggle('active', b === tab);
      });
      document.querySelectorAll('.variant-pane[data-group=\"' + group + '\"]').forEach(function(p) {
        p.classList.toggle('active', p.id === target);
      });
    });

    // visualization tab buttons: toggle active class (Shiny input set via onclick)
    document.addEventListener('click', function(event) {
      var tab = event.target && event.target.closest ? event.target.closest('.viz-tab') : null;
      if (!tab) return;
      document.querySelectorAll('.viz-tab').forEach(function(b) { b.classList.toggle('active', b === tab); });
    });

    // slider value display
    document.addEventListener('input', function(event) {
      var el = event.target;
      if (el && el.classList && el.classList.contains('app-slider')) {
        var valEl = document.getElementById('val_' + el.id);
        if (valEl) valEl.textContent = el.value;
      }
    });
    // color chip display
    document.addEventListener('input', function(event) {
      var el = event.target;
      if (el && el.classList && el.classList.contains('app-color')) {
        var chip = document.getElementById('chip_' + el.id);
        if (chip) chip.textContent = el.value.toUpperCase();
      }
    });

    // ---- Native <input type=\"color\"> Shiny input binding ----
    var colorBinding = new Shiny.InputBinding();
    $.extend(colorBinding, {
      find: function(scope) { return $(scope).find('input[type=\"color\"].app-color'); },
      getId: function(el) { return el.id; },
      getValue: function(el) { return el.value; },
      setValue: function(el, value) { el.value = value; $(el).trigger('change'); },
      subscribe: function(el, callback) {
        $(el).on('change.colorBinding input.colorBinding', function(e) { callback(true); });
      },
      unsubscribe: function(el) { $(el).off('.colorBinding'); }
    });
    Shiny.inputBindings.register(colorBinding, 'charls.colorBinding');

    // ---- Native <input type=\"range\"> Shiny input binding (width/height sliders) ----
    var rangeBinding = new Shiny.InputBinding();
    $.extend(rangeBinding, {
      find: function(scope) { return $(scope).find('input[type=\"range\"].app-slider'); },
      getId: function(el) { return el.id; },
      getValue: function(el) { return parseInt(el.value, 10); },
      setValue: function(el, value) { el.value = value; $(el).trigger('change'); },
      subscribe: function(el, callback) {
        $(el).on('change.rangeBinding input.rangeBinding', function(e) { callback(true); });
      },
      unsubscribe: function(el) { $(el).off('.rangeBinding'); }
    });
    Shiny.inputBindings.register(rangeBinding, 'charls.rangeBinding');

    // Update color-chip label on change
    document.addEventListener('input', function(event) {
      var el = event.target;
      if (el && el.type === 'color') {
        var chip = document.getElementById('chip_' + el.id);
        if (chip) chip.textContent = el.value.toUpperCase();
      }
    });

    // Theme preset -> set the two color pickers + notify Shiny
    var THEME_PRESETS = {
      '期刊蓝绿': { a: '#2F7775', b: '#D95F33' },
      '临床蓝':   { a: '#1F73FF', b: '#0EA5E9' },
      '稳健灰':   { a: '#52687A', b: '#8C5A4A' }
    };
    document.addEventListener('change', function(event) {
      var sel = event.target;
      if (sel && sel.id === 'viz_theme') {
        var pre = THEME_PRESETS[sel.value];
        if (!pre) return;
        ['viz_color_a', 'viz_color_b'].forEach(function(id, i) {
          var el = document.getElementById(id);
          if (el) {
            el.value = i === 0 ? pre.a : pre.b;
            el.dispatchEvent(new Event('change', { bubbles: true }));
            var chip = document.getElementById('chip_' + id);
            if (chip) chip.textContent = el.value.toUpperCase();
          }
        });
      }
    });
  })();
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
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title("CHARLS 纵向研究工作台"),
    tags$link(rel = "stylesheet", href = "css/charls-workbench.css?v=20260617-zhong-v6"),
    statdesc_sync_script
  ),
  div(
    class = "app-shell",
    side_nav_ui(),
    tabsetPanel(
      id = "main_tab",
      type = "pills",
      selected = "STEP 01 数据下载",

      # ---- STEP 01: 数据下载 ----
      tabPanel(
        title = "STEP 01 数据下载",
        value = "STEP 01 数据下载",
        div(class = "charls-download-page",
          div(class = "charls-download-simple",
            # Left: 官网链接
            div(class = "charls-download-column",
              div(class = "beginner-column-head",
                span(class = "beginner-column-number", "01 官网链接"),
              ),
              div(class = "charls-guide-list",
                div(class = "charls-guide-item",
                  span(class = "home-flow-number", "1"),
                  div(strong("注册 CHARLS 账号"), p("进入 CHARLS 官方数据页，使用邮箱注册并登录，按页面要求确认数据使用协议。"))
                ),
                div(class = "charls-guide-item",
                  span(class = "home-flow-number", "2"),
                  div(strong("选择数据入口"), p("按研究需要选择原始波次数据或 Harmonized CHARLS；下载前记录数据版本、波次和下载日期。"))
                ),
                div(class = "charls-guide-item",
                  span(class = "home-flow-number", "3"),
                  div(strong("保留原始文件"), p("下载后不要改列名；同步保存 codebook/questionnaire，上传到本工具后再清洗分析。"))
                )
              ),
              div(class = "charls-download-actions",
                tags$a("打开 CHARLS 官网数据界面", href = charls_data_url(), target = "_blank", rel = "noopener noreferrer", class = "download-link primary-link")
              )
            ),
            # Right: 示例数据
            div(class = "charls-download-column",
              div(class = "beginner-column-head",
                span(class = "beginner-column-number", "02 示例数据"),
              ),
              div(class = "charls-example-list",
                charls_download_card("Harmonized CHARLS（推荐首选）", "全5波次纵向数据 · 2011-2020 · 变量已标准化 · 适合纵向轨迹、模型阶梯、森林图", "data/H_CHARLS_D_Data.dta", "下载 DTA (131 MB)"),
                charls_download_card("CHARLS 2020 健康与功能", "Wave 5 · CES-D 抑郁量表 · ADL/IADL · 慢病 · BMI · 握力 · 睡眠", "data/Health_Status_and_Functioning.dta", "下载 DTA (49 MB)"),
                charls_download_card("CHARLS 2020 人口学背景", "Wave 5 · 年龄 · 性别 · 教育 · 婚姻 · 城乡 · 省份", "data/Demographic_Background.dta", "下载 DTA (2.7 MB)"),
                charls_download_card("CHARLS 2020 权重文件", "Wave 5 · 个体/家庭抽样权重 · 用于加权基线表和回归模型", "data/Weights.dta", "下载 DTA (1.2 MB)"),
                charls_download_card("CHARLS 2018 认知模块", "Wave 4 · 认知评估 · 记忆 · 执行功能 · 配合抑郁/ADL 做认知相关研究", "data/Cognition.dta", "下载 DTA (5.9 MB)")
              )
            )
          )
        )
      ),

      # ---- STEP 02: 数据预处理 ----
      tabPanel(
        title = "STEP 02 数据预处理",
        value = "STEP 02 数据预处理",
        div(class = "soft-card beginner-preprocess-page",
          div(class = "beginner-preprocess-grid",
            # Left column: upload
            div(class = "beginner-preprocess-column",
              div(class = "beginner-column-head",
                span(class = "beginner-column-number", "01 数据上传"),
              ),
              div(class = "beginner-upload-actions",
                fileInput("charls_file", "选择 DTA / CSV / SAV / RDS / XLSX（可多选批量上传）",
                  accept = c(".csv", ".tsv", ".txt", ".dta", ".sav", ".rds", ".xlsx", ".xls"),
                  multiple = TRUE, buttonLabel = "选择文件", placeholder = "未选择文件"
                )
              ),
              uiOutput("upload_status_ui"),
              uiOutput("data_error_ui"),
              div(class = "preprocess-subhead", "数据预览"),
              div(style = "overflow-x: auto;", tableOutput("data_preview"))
            ),
            # Right column: variable config (shown after upload)
            div(class = "beginner-preprocess-column",
              div(class = "beginner-column-head",
                span(class = "beginner-column-number", "02 确认变量"),
              ),
              uiOutput("variable_config_ui")
            )
          )
        )
      ),

      # ---- STEP 03: 结果 ----
      tabPanel(
        title = "STEP 03 结果",
        value = "STEP 03 结果",
        div(class = "soft-card analysis-page-card zhong-clean-page",
          uiOutput("analysis_workspace_ui")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  # ---- Reactive state ----
  analysis_error <- reactiveVal(NULL)
  upload_status <- reactiveVal(list(state = "idle", message = "等待上传 CHARLS 文件（DTA / CSV / SAV / RDS / XLSX）。"))
  result <- reactiveVal(NULL)  # stored after analysis completes

  observeEvent(input$side_nav, {
    req(input$side_nav)
    updateTabsetPanel(session, "main_tab", selected = input$side_nav)
    session$sendCustomMessage("syncSideNav", input$side_nav)
  }, ignoreInit = TRUE)

  observeEvent(input$jump_download, updateTabsetPanel(session, "main_tab", selected = "STEP 01 数据下载"), ignoreInit = TRUE)
  observeEvent(input$jump_download_design, updateTabsetPanel(session, "main_tab", selected = "STEP 01 数据下载"), ignoreInit = TRUE)
  observeEvent(input$jump_upload, updateTabsetPanel(session, "main_tab", selected = "STEP 02 数据预处理"), ignoreInit = TRUE)
  observeEvent(input$jump_upload_download, updateTabsetPanel(session, "main_tab", selected = "STEP 02 数据预处理"), ignoreInit = TRUE)
  observeEvent(input$jump_results, updateTabsetPanel(session, "main_tab", selected = "STEP 03 结果"), ignoreInit = TRUE)
  observeEvent(input$go_results, updateTabsetPanel(session, "main_tab", selected = "STEP 03 结果"), ignoreInit = TRUE)

  raw_data <- reactive({
    f <- input$charls_file
    req(f)
    if (nrow(f) > 1) {
      upload_status(list(state = "success", message = paste0("已上传 ", nrow(f), " 个文件，正在合并标准化…")))
    } else {
      upload_status(list(state = "success", message = paste0("已上传：", f$name[[1]])))
    }
    # Batch: read & standardize each uploaded file, then row-bind into one long table.
    stds <- lapply(seq_len(nrow(f)), function(i) {
      tryCatch(read_charls_file(f$datapath[[i]], f$name[[i]]), error = function(e) NULL)
    })
    stds <- stds[!vapply(stds, is.null, logical(1))]
    if (length(stds) == 0) return(NULL)
    if (length(stds) == 1) return(stds[[1]])
    cols <- unique(unlist(lapply(stds, names)))
    stds <- lapply(stds, function(df) {
      for (cc in setdiff(cols, names(df))) df[[cc]] <- NA
      df[, cols, drop = FALSE]
    })
    out <- do.call(rbind, stds)
    rownames(out) <- NULL
    out
  })

  observe({
    d <- raw_data()
    if (is.null(d) || nrow(d) == 0) return()
    yrs <- sort(unique(d$year[is.finite(d$year)]))
    if (length(yrs) > 0) {
      updateNumericInput(session, "start_year", value = suppressWarnings(min(yrs)))
      updateNumericInput(session, "end_year", value = suppressWarnings(max(yrs)))
    }
  })

  observeEvent(input$run_analysis, {
    d <- raw_data()
    req(d, nrow(d) > 0)
    # Clear previous result
    result(NULL)
    analysis_error(NULL)
    upload_status(list(state = "running", message = "正在分析，请稍候..."))

    r <- tryCatch({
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

    if (is.null(r)) {
      upload_status(list(state = "error", message = paste0("分析失败：", analysis_error())))
      showNotification("分析失败，请检查上传数据、年份和变量口径。", type = "error", duration = 5)
    } else {
      result(r)
      upload_status(list(state = "success", message = paste0("分析完成：", r$exposure_label, " -> ", r$outcome_label, "；N=", r$respondent_n)))
      showNotification("分析完成，正在跳转结果界面", type = "message", duration = 3)
      updateTabsetPanel(session, "main_tab", selected = "STEP 03 结果")
      session$sendCustomMessage("syncSideNav", "STEP 03 结果")
    }
  }, ignoreInit = TRUE)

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
      div(class = "tip-box info", if (is.null(r)) "请检查左侧变量口径。" else paste0("当前分析：", r$exposure_label, " -> ", r$outcome_label, "；baseline 到 latest。"))
    )
  })

  output$file_inventory_ui <- renderUI({
    div(style = "overflow-x: auto;", simple_table_ui(charls_field_summary(raw_data())))
  })

  # Right column: shown after file upload
  output$variable_config_ui <- renderUI({
    if (is.null(input$charls_file)) {
      return(empty_state("等待上传数据", "请先在左侧上传 CHARLS / Harmonized CHARLS 文件（DTA / CSV / SAV / RDS / XLSX），上传后将自动识别字段并显示分析配置。"))
    }
    tagList(
      div(class = "beginner-role-grid",
        selectInput("exposure", "研究因素（暴露）", choices = exposure_choices, selected = "multimorbidity"),
        selectInput("outcome", "研究结局", choices = outcome_choices, selected = "depressive_symptoms"),
        numericInput("min_age", "最低年龄", value = 45, min = 18, max = 100, step = 1),
        div(style = "display: grid; grid-template-columns: 1fr 1fr; gap: 10px;",
          numericInput("start_year", "开始年份", value = 2011, step = 1),
          numericInput("end_year", "结束年份", value = 2020, step = 1)
        )
      ),
      div(class = "preprocess-subhead", "字段体检"),
      uiOutput("file_inventory_ui"),
      div(class = "beginner-start-wrap",
        actionButton("run_analysis", "开始分析", class = "btn calc-btn")
      )
    )
  })

  output$data_preview <- compact_table(head(raw_data(), 12))

  output$analysis_workspace_ui <- renderUI({
    r <- result()
    if (is.null(r)) return(empty_state("暂无结果", "请先在「数据预处理」页面上传 CHARLS 文件，设置分析口径后点击「开始分析」。"))

    # Only show plots that can actually be generated from this dataset.
    viz_reg <- charls_viz_registry()
    avail <- viz_reg$key[vapply(viz_reg$key, function(k) charls_plot_available(r, k), logical(1))]
    if (length(avail) == 0) avail <- viz_reg$key[[1]]
    viz_reg_avail <- viz_reg[viz_reg$key %in% avail, , drop = FALSE]
    active_key <- viz_reg_avail$key[[1]]

    div(
      class = "analysis-workspace zhong-analysis-workspace",
      tabsetPanel(
        id = "analysis_tab",
        type = "pills",

        # ---- Sub-tab: 数据质控 (tables + conclusions only, no plots, no scroll) ----
        tabPanel("数据质控",
          div(class = "qc-page",
            div(class = "page-actions",
              downloadButton("dl_clean_data", "清洗数据 CSV", class = "download-btn"),
              downloadButton("dl_clean_report", "清洗报告 TXT", class = "download-btn")
            ),
            div(class = "qc-top",
              uiOutput("quality_metrics"),
              div(class = "qc-conclusion", div(class = "qc-conclusion-head", "质控结论"), div(class = "qc-conclusion-body", uiOutput("qc_conclusion_ui")))
            ),
            div(class = "qc-board",
              div(class = "qc-col",
                div(class = "qc-table-block", h4("基线表"), tableOutput("table1")),
                div(class = "qc-table-block", h4("协变量平衡 (SMD)"), tableOutput("balance_table"))
              ),
              div(class = "qc-col",
                div(class = "qc-table-block", h4("样本筛选流程"), tableOutput("flow_table_analysis")),
                div(class = "qc-table-block", h4("字段完整率诊断"), tableOutput("diagnostic_table"))
              )
            )
          )
        ),

        # ---- Sub-tab: 可视化 (single active plot; only generatable figures shown) ----
        tabPanel("可视化",
          div(class = "viz-page",
            if (nrow(viz_reg_avail) == 0) {
              empty_state("无可生成图形", "当前数据不足以生成任何可视化，请检查暴露/结局变量或更换数据。")
            } else {
              tagList(
                viz_tab_buttons(viz_reg_avail, active_key),
                div(class = "chart-workbench",
                  div(class = "chart-preview-main",
                    div(class = "chart-card-toolbar", chart_download_menu()),
                    div(class = "chart-active-plot",
                      plotOutput("active_viz_plot", height = "100%", width = "100%")
                    )
                  ),
                  viz_settings_panel()
                )
              )
            }
          )
        ),

        # ---- Sub-tab: 结果讨论 (single merged 结果解读 section, no hidden panes) ----
        tabPanel("结果讨论",
          div(class = "disc-page",
            div(class = "page-actions",
              downloadButton("dl_table1", "基线表 CSV", class = "download-btn"),
              downloadButton("dl_model", "模型表 CSV", class = "download-btn"),
              downloadButton("dl_forest", "森林表 CSV", class = "download-btn"),
              downloadButton("dl_report", "分析报告 TXT", class = "download-btn"),
              downloadButton("dl_template", "论文模板 TXT", class = "download-btn")
            ),
            div(class = "disc-board",
              div(class = "disc-col",
                div(class = "disc-card",
                  h3("结果解读"),
                  uiOutput("interpretation_ui")
                ),
                div(class = "disc-card",
                  h3("模型结果（逐步校正 OR）"),
                  tableOutput("disc_model_view")
                ),
                div(class = "disc-card",
                  h3("亚组森林"),
                  tableOutput("disc_forest_view")
                )
              ),
              div(class = "disc-col",
                uiOutput("title_template_ui"),
                uiOutput("abstract_template_ui"),
                uiOutput("methods_template_ui"),
                uiOutput("results_template_ui"),
                uiOutput("discussion_template_ui")
              )
            )
          )
        )
      )
    )
  })

  # ---- QC outputs ----
  output$quality_metrics <- renderUI({
    r <- result()
    if (is.null(r)) return(empty_state("等待数据", "上传后显示质控。"))
    div(class = "metric-grid",
      metric_card("原始记录", format(r$raw_n, big.mark = ","), "导入后"),
      metric_card("分析记录", format(r$records_n, big.mark = ","), "关键变量完整"),
      metric_card("受访者", format(r$respondent_n, big.mark = ","), "唯一 ID"),
      metric_card("波次/年份", paste0(r$start_year, "-", r$end_year), paste0(r$exposure_label, " → ", r$outcome_label))
    )
  })
  output$qc_conclusion_ui <- renderUI({
    r <- result()
    if (is.null(r)) return(NULL)
    tagList(
      p(r$conclusions),
      p(class = "qc-note", paste0("纳入 ", format(r$respondent_n, big.mark = ","), " 名受访者、", format(r$records_n, big.mark = ","), " 条波次记录；字段完整率见诊断表，缺失较高者应在敏感性分析中讨论。"))
    )
  })
  output$flow_table_analysis <- compact_table(result()$flow)
  output$diagnostic_table <- compact_table(result()$diagnostic)
  output$balance_table <- compact_table({
    b <- result()$covariate_balance
    if (is.null(b) || nrow(b) == 0) data.frame(提示 = "暴露分组不足，无法计算 SMD。", stringsAsFactors = FALSE)
    else { b$SMD <- sprintf("%.3f", b$SMD); as.data.frame(b) }
  })
  output$table1 <- compact_table(result()$table1)

  # ---- Discussion table views ----
  output$disc_model_view <- compact_table({
    m <- result()$model
    if (nrow(m) == 0) {
      data.frame(提示 = "样本或事件数不足，模型未估计。", stringsAsFactors = FALSE)
    } else {
      out <- m[, c("Model", "Description", "label", "p"), drop = FALSE]
      out$Model <- c("未调整", "年龄+性别", "完全调整")[seq_len(nrow(out))]
      names(out) <- c("模型", "调整内容", "OR（95%CI）", "P值")
      out[["P值"]] <- fmt_p(as.numeric(out[["P值"]]))
      out
    }
  })
  output$disc_forest_view <- compact_table({
    f <- result()$forest
    if (is.null(f) || nrow(f) == 0) {
      data.frame(提示 = "亚组样本或事件数不足，森林表暂不生成。", stringsAsFactors = FALSE)
    } else {
      f <- f[seq_len(min(6, nrow(f))), , drop = FALSE]
      out <- f[, c("Subgroup", "N", "Events", "label", "p"), drop = FALSE]
      out$Subgroup <- charls_group_label(out$Subgroup)
      names(out) <- c("亚组", "人数", "事件数", "OR（95%CI）", "P值")
      out[["P值"]] <- fmt_p(as.numeric(out[["P值"]]))
      out
    }
  })

  # ---- Visualization: single active plot (dynamic, settings-aware) ----
  active_viz_key <- reactive({
    k <- input$viz_plot_choice
    r <- result()
    if (is.null(r)) return(NULL)
    reg <- charls_viz_registry()
    avail <- reg$key[vapply(reg$key, function(kk) charls_plot_available(r, kk), logical(1))]
    if (length(avail) == 0) avail <- reg$key[[1]]
    if (is.null(k) || !k %in% avail) avail[[1]] else k
  })
  viz_settings <- reactive({
    list(theme = input$viz_theme %||% "期刊蓝绿",
         title = input$viz_title %||% "",
         color_a = input$viz_color_a %||% "#2F7775",
         color_b = input$viz_color_b %||% "#D95F33")
  })
  # Push settings into option so plot functions pick them up
  observe({
    s <- viz_settings()
    options(charls.plot.settings = s)
  }, priority = 100)

  output$active_viz_plot <- renderPlot({
    req(result())
    key <- active_viz_key()
    reg <- charls_plot_registry()[[key]]
    if (is.null(reg)) return(empty_plot("未找到图形"))
    options(charls.plot.settings = viz_settings())
    reg$fn(result(), preview = TRUE)
  }, width = function() as.integer(input$viz_width %||% 900),
     height = function() as.integer(input$viz_height %||% 620),
     res = 120, execOnResize = TRUE)

  # ---- Per-format plot downloads: re-render the ACTIVE plot with the current
  # on-screen settings & aspect ratio at high dpi (matches what is shown). ----
  active_plot_file <- function(fmt) {
    r <- result(); req(r)
    key <- active_viz_key()
    reg <- charls_plot_registry()[[key]]
    if (is.null(reg)) stop("未找到图形")
    options(charls.plot.settings = viz_settings())
    p <- tryCatch(reg$fn(r, preview = TRUE), error = function(e) empty_plot("渲染失败"))
    w <- as.integer(input$viz_width %||% 900)
    h <- as.integer(input$viz_height %||% 620)
    tmp <- tempfile(fileext = paste0(".", fmt))
    save_charls_plot(p, tmp, width = w / 72, height = h / 72, dpi = 300)
    tmp
  }
  output$dl_viz_png  <- downloadHandler(filename = function() paste0("charls_", active_viz_key(), ".png"),  content = function(file) file.copy(active_plot_file("png"),  file))
  output$dl_viz_svg  <- downloadHandler(filename = function() paste0("charls_", active_viz_key(), ".svg"),  content = function(file) file.copy(active_plot_file("svg"),  file))
  output$dl_viz_tiff <- downloadHandler(filename = function() paste0("charls_", active_viz_key(), ".tiff"), content = function(file) file.copy(active_plot_file("tiff"), file))
  output$dl_viz_pdf  <- downloadHandler(filename = function() paste0("charls_", active_viz_key(), ".pdf"),  content = function(file) file.copy(active_plot_file("pdf"),  file))

  # ---- Discussion text outputs ----
  output$interpretation_ui <- renderUI({
    r <- result()
    div(class = "template-box result-discussion-clean",
      lapply(r$insights, function(line) p(line)),
      div(class = "mini-conclusion", strong("主要结论："), span(r$conclusions))
    )
  })
  output$title_template_ui <- renderUI({
    paper <- result()$paper
    template_card("标题模板", "论文题目", paper$title)
  })
  output$abstract_template_ui <- renderUI({
    paper <- result()$paper
    template_card("摘要模板", "目的-方法-结果-结论", paste(paper$abstract, collapse = "\n\n"))
  })
  output$methods_template_ui <- renderUI(template_card("方法写作模板", "研究对象与模型", paste(result()$paper$methods, collapse = "\n\n")))
  output$results_template_ui <- renderUI(template_card("结果写作模板", "基线表+模型+亚组", paste(result()$paper$results, collapse = "\n\n")))
  output$discussion_template_ui <- renderUI(template_card("讨论写作模板", "解释与局限", paste(result()$paper$discussion, collapse = "\n\n")))
  output$checklist_table <- compact_table(charls_submission_checklist())

  # ---- Consolidated downloads (deduplicated; one handler per artifact) ----
  output$dl_table1 <- downloadHandler(filename = function() "charls_table1.csv", content = function(file) write_csv_excel(result()$table1, file))
  output$dl_model <- downloadHandler(filename = function() "charls_model_ladder.csv", content = function(file) write_csv_excel(result()$model, file))
  output$dl_forest <- downloadHandler(filename = function() "charls_subgroup_forest_table.csv", content = function(file) write_csv_excel(result()$forest, file))
  output$dl_report <- downloadHandler(filename = function() "charls_analysis_report.txt", content = function(file) writeLines(analysis_report_lines(result()), file, useBytes = TRUE))
  output$dl_clean_data <- downloadHandler(filename = function() "charls_clean_analysis_ready.csv", content = function(file) write_csv_excel(result()$clean, file))
  output$dl_clean_report <- downloadHandler(filename = function() "charls_cleaning_report.txt", content = function(file) writeLines(cleaning_report_lines(result()), file, useBytes = TRUE))
  output$dl_template <- downloadHandler(filename = function() "charls_manuscript_template.txt", content = function(file) writeLines(manuscript_text_lines(result()), file, useBytes = TRUE))
  output$dl_checklist <- downloadHandler(filename = function() "charls_submission_checklist.csv", content = function(file) write_csv_excel(charls_submission_checklist(), file))
}

shinyApp(ui, server)
