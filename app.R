# EKONOMETRI ATOLYESI v9.3
# Tek dosya R Shiny uygulamasi: app.R
# Onceki versiyonlardaki DT / plotly / bslib bagimliliklari kaldirildi.
# Her analiz bagimsiz hata kontroluyle calisir. Ornek veri butonu yoktur.
# Teslimden önce aşağıdaki geliştirici ve e-posta bilgilerini doldurun.
developer_name <- "[Adınız Soyadınız]"
developer_email <- ""

options(shiny.maxRequestSize = 50 * 1024^2)

packages <- c("shiny", "readxl", "ggplot2", "tseries", "lmtest", "sandwich", "forecast", "openxlsx")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(shiny))

`%or%` <- function(x, fallback) if (is.null(x) || length(x) == 0L) fallback else x
attempt <- function(expr) tryCatch(suppressWarnings(expr), error = function(e) NULL)
pretty_n <- function(x, digits = 3L) {
  x <- suppressWarnings(as.numeric(x[1]))
  if (!length(x) || !is.finite(x)) return("—")
  formatC(x, digits = digits, format = "f", big.mark = ".", decimal.mark = ",")
}
pretty_p <- function(x) {
  if (!length(x) || !is.finite(x[1])) return("—")
  if (x[1] < .0001) return("< 0,0001")
  pretty_n(x[1], 4L)
}
p_note <- function(p, null_text, alternative_text) {
  if (!length(p) || !is.finite(p[1])) return("Test hesaplanamadı; sonuç çıkarılamaz.")
  if (p[1] < 0.05) paste0("p = ", pretty_p(p), "; H₀ reddedilir. ", alternative_text)
  else paste0("p = ", pretty_p(p), "; H₀ reddedilemedi. ", null_text,
              " Bu sonuç H₀'ın kesin doğru olduğunu kanıtlamaz.")
}
validate_number <- function(x) {
  if (is.numeric(x)) return(x)
  s <- trimws(as.character(x))
  s <- gsub("[[:space:]\u00a0]", "", s)
  s <- gsub("[%₺€$]", "", s)
  convert <- function(z) {
    if (is.na(z) || !nzchar(z) || !grepl("^[+-]?[0-9]+([.,][0-9]+)*$", z)) return(NA_real_)
    comma <- gregexpr(",", z, fixed = TRUE)[[1]]
    dot <- gregexpr(".", z, fixed = TRUE)[[1]]
    if (comma[1] > 0 && dot[1] > 0) {
      if (max(comma) > max(dot)) {
        z <- gsub(".", "", z, fixed = TRUE)
        z <- sub(",", ".", z, fixed = TRUE)
      } else z <- gsub(",", "", z, fixed = TRUE)
    } else if (comma[1] > 0) {
      if (length(comma) > 1) z <- gsub(",", "", z, fixed = TRUE)
      else z <- sub(",", ".", z, fixed = TRUE)
    } else if (length(dot) > 1 && dot[1] > 0) z <- gsub(".", "", z, fixed = TRUE)
    suppressWarnings(as.numeric(z))
  }
  vapply(s, convert, numeric(1))
}
clean_columns <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  names(d) <- make.unique(ifelse(nzchar(trimws(names(d))), trimws(names(d)), "Sütun"), sep = "_")
  for (i in seq_along(d)) {
    v <- d[[i]]
    if (is.numeric(v) || inherits(v, c("Date", "POSIXct", "POSIXt"))) next
    if (is.logical(v)) { d[[i]] <- as.numeric(v); next }
    transformed <- validate_number(v)
    valid <- !is.na(v) & nzchar(trimws(as.character(v)))
    if (sum(valid) > 0 && mean(is.finite(transformed[valid])) >= .85) d[[i]] <- transformed
  }
  d
}
read_csv_robust <- function(path) {
  head_line <- readLines(path, n = 1L, warn = FALSE)
  if (!length(head_line)) stop("CSV boş görünüyor.")
  count <- function(s) lengths(regmatches(head_line, gregexpr(s, head_line, fixed = TRUE)))
  delim <- if (count(";") > count(",")) ";" else if (count("\t") > count(",")) "\t" else ","
  for (encoding in c("UTF-8-BOM", "CP1254", "latin1")) {
    d <- attempt(utils::read.table(path, header = TRUE, sep = delim,
                                   fileEncoding = encoding, stringsAsFactors = FALSE, check.names = FALSE,
                                   fill = TRUE, quote = '"', comment.char = "", na.strings = c("", "NA", "N/A")))
    if (!is.null(d) && ncol(d) >= 2L) return(d)
  }
  stop("CSV okunamadı. Dosyanın ayırıcı ve karakter kodlamasını kontrol edin.")
}

# Tek tip, kendi kendine hata gosteren tablolar. DT kullanilmaz.
message_table <- function(message) data.frame(Bilgi = message, check.names = FALSE)
table_guard <- function(expr) tryCatch(expr, error = function(e)
  message_table(paste("Analiz gerçekleştirilemedi:", conditionMessage(e))))
number_table <- function(d, max_rows = 100L) {
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(message_table("Bu analiz için sonuç bulunamadı."))
  d <- head(d, max_rows)
  for (i in seq_along(d)) {
    if (is.numeric(d[[i]])) {
      if (names(d)[i] %in% c("p", "p-değeri", "p değeri", "F p-değeri"))
        d[[i]] <- vapply(d[[i]], pretty_p, character(1))
      else if (names(d)[i] %in% c("n", "Eksik", "Adım", "Gözlem"))
        d[[i]] <- ifelse(is.finite(d[[i]]), format(d[[i]], trim = TRUE), "—")
      else d[[i]] <- vapply(d[[i]], pretty_n, character(1))
    }
  }
  d
}
render_safe_table <- function(expression) {
  # Analiz ifadesini simdi yakala; hesaplamayi Shiny'nin reaktif
  # baglaminda yap. Onemli: cagiran server ortamini HEMEN sabitle.
  # Gec degerlendirilen parent.frame() ols_results(), stationarity()
  # vb. server-ici reaktif fonksiyonlarin bulunamamasina yol aciyordu.
  expr <- substitute(expression)
  caller_env <- parent.frame()
  shiny::renderTable({
    result <- tryCatch(
      eval(expr, envir = caller_env),
      error = function(e) message_table(
        paste("Analiz gerçekleştirilemedi:", conditionMessage(e))
      )
    )
    number_table(result)
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", rownames = FALSE)
}
notify_box <- function(title, desc, kind = "info") {
  div(class = paste("notice", kind), tags$strong(title), p(desc))
}
metric <- function(label, value, caption = "") {
  div(class = "metric", div(class = "metric-label", label),
      div(class = "metric-value", as.character(value)), shiny::tags$small(caption))
}
section_table <- function(id, title) {
  div(class = "data-card", h3(title), div(class = "table-panel", tableOutput(id)))
}

ui <- shiny::fluidPage(
  tags$head(tags$meta(charset = "UTF-8"), tags$meta(name = "viewport", content = "width=device-width,initial-scale=1"),
            tags$style(shiny::HTML("
:root {--bg:#F3F7F8;--paper:#FFFFFF;--dark:#173348;--ink:#213C4B;--muted:#667E8B;--accent:#008D91;--line:#DCE9EC;}
body {background:var(--bg)!important;color:var(--ink);font-family:'Segoe UI',Arial,sans-serif;font-size:14px;}
.container-fluid {max-width:1780px;padding:18px 28px;}
.app-head {background:#173348;color:white;padding:17px 23px;border-radius:15px;display:flex;align-items:center;justify-content:space-between;gap:14px;margin-bottom:18px;}
.app-head h2 {margin:0;font-size:21px;font-weight:800;letter-spacing:-.4px;color:white;}
.app-head p {font-size:12px;color:#B9D8E1;margin:4px 0 0;}
.btn-report {background:#00A4A7!important;color:white!important;border:0;border-radius:9px;font-weight:700;padding:10px 18px;white-space:nowrap;}
/* Veri yukleme alani ekranin ustunde, tam genislikte gorunur. */
.upload-panel {background:#FFFFFF;border:1px solid #DCE9EC;border-radius:14px;
 padding:14px 20px 8px;box-shadow:0 5px 23px #12384709;margin-bottom:16px;}
.upload-panel h3 {margin:0 0 9px;color:#173348;font-weight:800;font-size:15px;}
.upload-panel .shiny-input-container {width:100%;max-width:none;}
.upload-panel .form-control {min-width:0;}
.upload-panel .progress {margin-bottom:8px;}
.upload-panel .notice {margin:17px 0 4px;}
.upload-panel .btn-default {background:#E4F5F5;color:#126C74;border:1px solid #B9DBDE;font-weight:700;}
.sidebar-panel {background:#FFFFFF;border:1px solid var(--line);border-radius:14px;padding:20px 17px;box-shadow:0 5px 23px #12384709;margin-bottom:15px;}
.sidebar-panel h4 {font-size:13px;font-weight:800;color:var(--dark);margin:3px 0 18px;letter-spacing:.07em;text-transform:uppercase;}
.sidebar-panel label {color:#405E6C;font-size:12px;font-weight:700;margin-bottom:5px;}
.sidebar-panel .form-control,.sidebar-panel .selectize-input {border-radius:8px;border-color:#CFDFE4;}
.sidebar-panel hr {border-color:#E2EDF0;}
.sidebar-help {font-size:11px;color:var(--muted);line-height:1.7;}
.main-view {background:var(--paper);border:1px solid var(--line);border-radius:14px;min-height:620px;padding:17px 22px;box-shadow:0 5px 23px #12384709;}
.main-view>.nav-tabs {margin:-1px 0 20px;padding-bottom:9px;display:flex;flex-wrap:wrap;gap:5px;border-bottom:1px solid #E1EBED;}
.nav-tabs>li>a {border:0!important;border-radius:8px!important;color:#53707C!important;font-weight:700;padding:10px 13px;font-size:13px;}
.nav-tabs>li.active>a,.nav-tabs>li.active>a:hover {background:#E3F6F5!important;color:#007A82!important;border:0!important;}
.nav-tabs>li>a:hover {background:#F0F6F7!important;}
.main-view .tab-content {padding:6px 1px 22px;}
.tab-heading {margin:8px 0 16px;font-size:20px;color:var(--dark);font-weight:800;}
.data-card {background:white;border:1px solid #E2EBEE;border-radius:12px;padding:15px 18px;margin:12px 0 17px;}
.data-card h3 {font-size:14px;color:#1E4655;margin:2px 0 13px;font-weight:800;}
.table-panel {width:100%;overflow-x:auto;}
.table {width:100%!important;font-size:12.5px;margin-bottom:0;border-collapse:separate;border-spacing:0;}
.table thead th {background:#EAF3F4;color:#284F5D;font-weight:800;border-bottom:1px solid #D9E7EA;padding:10px 12px!important;white-space:nowrap;}
.table tbody td {border-bottom:1px solid #EDF2F3;color:#405E6B;padding:9px 12px!important;vertical-align:middle;}
.table-striped>tbody>tr:nth-of-type(odd) {background:#FAFDFD;}
.table-hover>tbody>tr:hover {background:#EAF7F8;}
.notice {background:#E9F7F7;border-left:4px solid var(--accent);border-radius:9px;margin:13px 0;padding:13px 16px;color:#2E5D67;font-size:13px;line-height:1.65;}
.notice strong {font-size:13px;color:#126D71;display:block;margin-bottom:4px;}
.notice p {margin:0;}
.notice.warning {background:#FFF8EB;border-left-color:#D7A044;color:#765722;}
.notice.warning strong {color:#9C6818;}
.metrics-row {display:flex;flex-wrap:wrap;gap:12px;margin:10px 0 18px;}
.metric {flex:1 1 160px;border:1px solid #DFEAED;border-radius:11px;padding:15px 17px;background:#FAFDFD;min-width:150px;}
.metric-label {color:#697F8A;font-weight:700;font-size:11px;text-transform:uppercase;}
.metric-value {color:#16495A;font-size:25px;font-weight:800;margin:6px 0;letter-spacing:-.5px;}
.metric small {font-size:11px;color:#8A9EA7;}
.plot-shell {margin:12px 0 16px;border:1px solid #E5ECEF;border-radius:12px;padding:12px 14px;background:white;}

.app-head{position:relative;background:radial-gradient(ellipse at 87% 10%,#1a6574 0,transparent 54%),linear-gradient(118deg,#132e46,#104c59);padding:24px 28px;box-shadow:0 10px 28px #17334827}
.brand{display:flex;align-items:center;gap:16px}
.brand-mark{width:54px;height:54px;flex:0 0 54px;display:flex;align-items:end;justify-content:center;gap:4px;padding:12px;border-radius:13px;background:#ffffff16;border:1px solid #ffffff42}
.brand-mark span{display:block;width:5px;background:#86eadf;border-radius:2px 2px 0 0}
.brand-mark span:nth-child(1){height:34%}
.brand-mark span:nth-child(2){height:59%}
.brand-mark span:nth-child(3){height:48%}
.brand-mark span:nth-child(4){height:90%}
.app-head .brand h2{font-size:clamp(23px,3.4vw,36px);line-height:1.1;letter-spacing:-.8px}
.app-head .brand p{font-size:13px;margin-top:7px}
.report-controls{display:flex;align-items:end;gap:8px;flex-wrap:wrap}
.report-controls .form-group{margin:0}
.report-controls label{color:#d9eef0}
.welcome-hero,.contact-hero{padding:clamp(22px,4vw,48px);border-radius:18px;color:white;background:linear-gradient(125deg,#173348,#135f68)}
.welcome-hero{display:grid;grid-template-columns:1.2fr 1fr;align-items:center;gap:24px}
.welcome-hero h3,.contact-hero h3{font-size:clamp(24px,3.2vw,38px);font-weight:800;margin:0 0 12px;color:white;letter-spacing:-.5px}
.welcome-hero p,.contact-hero p{color:#d9eef0;font-size:14px;line-height:1.65;margin:0}
.preview-chart{padding:16px;border:1px solid #ffffff40;border-radius:14px;background:#ffffff14}
.preview-bars{height:126px;display:flex;align-items:flex-end;gap:6%;padding:0 4%;background:repeating-linear-gradient(to top,#ffffff24 0 1px,transparent 1px 31px)}
.preview-bars span{width:100%;border-radius:5px 5px 0 0;background:linear-gradient(#83eee0,#29a8ab)}
.preview-label{display:block;margin-top:9px;color:#d9eef0;font-size:12px}
.start-grid,.contact-grid{display:grid;gap:14px;margin-top:16px}
.start-grid{grid-template-columns:repeat(3,minmax(0,1fr))}
.contact-grid{grid-template-columns:repeat(2,minmax(0,1fr))}
.start-card,.contact-card{padding:20px 22px;border:1px solid #dce9ec;background:#f5fafb;border-radius:14px}
.start-card h4,.contact-card h4{margin:0 0 8px;color:#104b57;font-weight:800}
.start-card p,.contact-card p{margin:0;line-height:1.6;overflow-wrap:anywhere}
.contact-card a{color:#00666f;text-decoration:underline}
@media(max-width:900px){.welcome-hero,.start-grid,.contact-grid{grid-template-columns:1fr}}

.help-text {color:#7A8B96;font-size:12px;line-height:1.7;}
@media(max-width:800px){.container-fluid{padding:9px}.app-head{flex-direction:column;align-items:flex-start}.main-view{padding:10px}.nav-tabs>li>a{padding:8px;font-size:12px}}
"))
  ),
  div(class = "app-head",
      div(class = "brand",
          div(class = "brand-mark", `aria-hidden` = "true", tags$span(), tags$span(), tags$span(), tags$span()),
          div(h2("Ekonometri Atölyesi"),
              p("İstatistik, regresyon ve zaman serisi analizi"))),
      conditionalPanel("output.report_ready",
        div(class = "report-controls",
          selectInput("report_format", "Özet rapor biçimi",
                      c("HTML (.html)" = "html", "PDF (.pdf)" = "pdf", "Excel (.xlsx)" = "xlsx"),
                      selectize = FALSE, width = "145px"),
          downloadButton("report", "Özet raporu indir", class = "btn-report")))),
  div(class = "upload-panel",
      h3("1 · Veri dosyanı yükle"),
      shiny::fluidRow(
        shiny::column(5, fileInput("data_file", "Excel (.xlsx, .xls) veya CSV", accept = c(".xlsx", ".xls", ".csv"), width = "100%")),
        shiny::column(3, uiOutput("sheet_ui")),
        shiny::column(4, uiOutput("file_status"))
      )
  ),
  shiny::fluidRow(
    shiny::column(3, div(class = "sidebar-panel",
                         h4("2 · Analiz ayarları"),
                         selectInput("target", "İncelenen seri", choices = character()),
                         uiOutput("obs_range_ui"),
                         checkboxInput("log_value", "Logaritma (ln)", FALSE),
                         checkboxInput("difference", "Birinci fark (Δ)", FALSE),
                         tags$hr(),
                         h4("Model ayarları"),
                         selectInput("reg_y", "Regresyon bağımlı değişkeni (Y)", choices = character()),
                         selectInput("reg_x", "Bağımsız değişkenler (X)", choices = character(), multiple = TRUE),
                         numericInput("granger_lag", "Granger gecikmesi", 2, min = 1, max = 12, step = 1),
                         numericInput("forecast_h", "ARIMA tahmin adımı", 12, min = 1, max = 60, step = 1),
                         selectInput("seasonality", "Dönem sıklığı", choices = c("Mevsimsiz" = 1, "Aylık" = 12, "Çeyreklik" = 4), selected = 1),
                         tags$p(class = "sidebar-help", "İlk sütun dönem/zaman olarak, sonraki sayısal sütunlar analiz değişkenleri olarak kabul edilir. Durağanlık ve ARIMA için eşit aralıklı, eksiksiz seri gerekir."),
                         tags$p(class = "sidebar-help", "Dosya yüklendikten sonra seçenekler otomatik güncellenir. Analiz sonuçlarını ilgili sekmeden indirebilirsiniz."))),
    shiny::column(9, div(class = "main-view",
                         shiny::tabsetPanel(id = "module",
                                            tabPanel("Genel Bakış",
                                              conditionalPanel("!output.data_ready",
                                                div(class = "welcome-hero",
                                                  div(h3("Veri analizine başla"),
                                                      p("Excel veya CSV dosyanı yükle. İlk sütuna dönem bilgisini, diğer sütunlara analiz edilecek sayısal değişkenleri yerleştir.")),
                                                  div(class = "preview-chart",
                                                    div(class = "preview-bars", `aria-hidden` = "true",
                                                      lapply(c(26, 42, 34, 58, 49, 69, 61, 88), function(height)
                                                        tags$span(style = paste0("height:", height, "%")))),
                                                    tags$span(class = "preview-label", "Grafik önizlemesi · temsili"))),
                                                div(class = "start-grid",
                                                  div(class = "start-card", h4("Veriyi incele"), p("Eksik değerleri, dağılımı ve değişkenler arasındaki ilişkileri gör.")),
                                                  div(class = "start-card", h4("Model kur"), p("Regresyon varsayımlarını test et veya ARIMA ile öngörü oluştur.")),
                                                  div(class = "start-card", h4("Sonuçları indir"), p("Tabloları, grafikleri ve özet raporu dışa aktar.")))),
                                              conditionalPanel("output.data_ready",
                                                h3(class = "tab-heading", "Seri görünümü"),
                                                uiOutput("overview_metrics"),
                                                div(class = "plot-shell", plotOutput("series_chart", height = "370px")),
                                                uiOutput("overview_note"))),
                                            tabPanel("Veri Kontrolü", h3(class = "tab-heading", "Veri kalite kontrolü"), section_table("quality_table", "Sütun ve eksik değer denetimi"), section_table("preview_table", "İlk 12 gözlem"), uiOutput("quality_note")),
                                            tabPanel("Tanımlayıcı İstatistikler", downloadButton("stats_excel", "Excel indir"), downloadButton("stats_pdf", "PDF indir"), h3(class = "tab-heading", "Tanımlayıcı istatistikler"), section_table("stats_basic", "Merkezi eğilim ve aralık"), section_table("stats_dispersion", "Dağılım, çeyreklikler ve aykırı değerler"), uiOutput("stats_note")),
                                            tabPanel("Korelasyon Matrisi", downloadButton("corr_excel", "Excel indir"), downloadButton("corr_pdf", "PDF indir"), section_table("corr_matrix", "Pearson korelasyon matrisi"), h3(class = "tab-heading", "Pearson korelasyonu"), section_table("corr_table", "Korelasyon katsayıları ve p-değerleri"), div(class = "plot-shell", plotOutput("corr_chart", height = "360px")), uiOutput("corr_note")),
                                            tabPanel("Özelleştirilmiş Grafikler",
                                              selectInput("custom_type", "Grafik türü", c("Zaman grafiği", "Saçılım", "Histogram", "Kutu", "Yoğunluk", "ACF", "PACF")),
                                              conditionalPanel("input.custom_type === 'Saçılım'", uiOutput("scatter_x_ui")),
                                              conditionalPanel("input.custom_type === 'Histogram'", numericInput("bins", "Sınıf sayısı", 20, min = 2, max = 100)),
                                              textInput("custom_title", "Grafik başlığı"),
                                              selectInput("custom_color", "Renk", c("Turkuaz" = "#008D91", "Gök mavisi" = "#0077B6", "Mavi" = "#2856A6",
                                                                   "Lacivert" = "#173348", "Yeşil" = "#28834B", "Zeytin" = "#6C7823",
                                                                   "Mor" = "#773F9B", "Lavanta" = "#8B63C7", "Fuşya" = "#B72569",
                                                                   "Kırmızı" = "#C3323C", "Kiremit" = "#B75043", "Turuncu" = "#CC681B",
                                                                   "Altın" = "#A87D00", "Antrasit" = "#404853")),
                                              downloadButton("custom_png", "PNG indir"),
                                              plotOutput("custom_plot", height = "400px")),
                                            tabPanel("Regresyon Analizi", downloadButton("reg_pdf", "Tüm regresyonu PDF indir"), section_table("reg_summary", "Model özeti ve F testi"), h3(class = "tab-heading", "OLS ve dirençli çıkarım"), uiOutput("reg_metrics"), section_table("ols_table", "OLS katsayıları ve güven aralıkları"), section_table("hac_table", "Newey–West (HAC) standart hataları"), uiOutput("reg_note")),
                                            tabPanel("Model Tanıları", h3(class = "tab-heading", "Regresyon varsayımları"), section_table("diagnostics_table", "Normallik, otokorelasyon ve heteroskedastisite"), section_table("vif_table", "Çoklu doğrusal bağlantı (VIF)"), div(class = "plot-shell", plotOutput("residual_plot", height = "295px")), uiOutput("diagnostics_note")),
                                            tabPanel("Birim Kök Testleri", downloadButton("unit_excel", "Excel indir"), downloadButton("unit_pdf", "PDF indir"), h3(class = "tab-heading", "Birim kök ve durağanlık"), section_table("stationarity_table", "Düzey ve birinci fark testleri"), uiOutput("stationarity_note"), fluidRow(column(6, div(class = "plot-shell", plotOutput("acf_plot", height = "260px"))), column(6, div(class = "plot-shell", plotOutput("pacf_plot", height = "260px"))))),
                                            tabPanel("ARIMA ile Öngörü", downloadButton("arima_pdf", "Öngörü raporunu indir"), h3(class = "tab-heading", "Zaman serisi tahmini"), uiOutput("arima_metrics"), section_table("forecast_table", "Gelecek dönem tahminleri"), div(class = "plot-shell", plotOutput("forecast_plot", height = "355px")), section_table("validation_table", "Test verisiyle doğrulama"), section_table("ljung_table", "Ljung–Box artık testi"), uiOutput("arima_note")),
                                            tabPanel("Granger", h3(class = "tab-heading", "Granger öngörü nedenselliği"), section_table("granger_table", "İki yönlü F testleri"), uiOutput("granger_note")),
                                            tabPanel("İletişim / Geri Bildirim",
                                              div(class = "contact-hero",
                                                h3("İletişim / Geri Bildirim"),
                                                p("Uygulamanın kullanımına ilişkin görüş, öneri, sorun ve hata bildirimleriniz için aşağıdaki e-posta adresi üzerinden iletişime geçebilirsiniz.")),
                                              div(class = "contact-grid",
                                                div(class = "contact-card", h4("Uygulama Geliştiricisi"), p(developer_name)),
                                                div(class = "contact-card", h4("E-posta"),
                                                  p(if (nzchar(developer_email))
                                                    tags$a(href = paste0("mailto:", developer_email), developer_email)
                                                    else "[E-posta adresiniz]"))))
                         )
    ))
  )
)

server <- function(input, output, session) {
  # Dosyanin okunmasi artik ekrana / rapora ait reaktif hesaplamalara bagli degildir.
  # Tek noktadan, gercek hata mesajini saklayan bir yukleme akisi vardir.
  upload_state <- shiny::reactiveVal(list(data = NULL, error = NULL, name = NULL, numeric = character()))
  output$data_ready <- reactive(!is.null(upload_state()$data))
  output$report_ready <- reactive(length(upload_state()$numeric) > 0L && !is.null(upload_state()$data))
  outputOptions(output, "data_ready", suspendWhenHidden = FALSE)
  outputOptions(output, "report_ready", suspendWhenHidden = FALSE)
  has_file <- shiny::reactive(!is.null(input$data_file) && nzchar(input$data_file$datapath))
  
  load_file <- function(chosen_sheet = NULL) {
    f <- shiny::isolate(input$data_file)
    if (is.null(f) || !nrow(f)) return(invisible(NULL))
    result <- tryCatch({
      if (!file.exists(f$datapath)) stop("Yüklenen geçici dosya bulunamadı. Dosyayı yeniden seçin.")
      if (is.finite(f$size) && f$size < 1) stop("Dosya boş görünüyor.")
      ext <- tolower(tools::file_ext(f$name))
      if (!ext %in% c("xlsx", "xls", "csv")) stop("Sadece .xlsx, .xls ve .csv dosyası yükleyebilirsiniz.")
      if (ext == "csv") {
        d <- read_csv_robust(f$datapath)
      } else {
        sheets <- readxl::excel_sheets(f$datapath)
        if (!length(sheets)) stop("Excel çalışma kitabında sayfa bulunamadı.")
        selected <- if (length(chosen_sheet) == 1L && chosen_sheet %in% sheets) chosen_sheet else sheets[1]
        d <- readxl::read_excel(f$datapath, sheet = selected, .name_repair = "minimal")
      }
      d <- clean_columns(d)
      # Tek satirli dosyalar da tanimlayici istatistiklere acilir.
      # Testler kendi matematiksel veri gereksinimlerini bagimsiz kontrol eder.
      if (nrow(d) < 1L || ncol(d) < 2L)
        stop("Dosyada en az 1 veri satırı ve 2 sütun olmalı. İlk satır sütun başlıklarıdır.")
      numeric <- names(d)[-1L]
      numeric <- numeric[vapply(d[-1L], is.numeric, logical(1))]
      if (!length(numeric))
        stop("İlk sütun dışındaki sütunlarda sayısal veri algılanmadı. Hücrelerin sayı biçimini kontrol edin.")
      list(data = d, error = NULL, name = f$name, numeric = numeric)
    }, error = function(e) {
      list(data = NULL, error = conditionMessage(e), name = f$name, numeric = character())
    })
    upload_state(result)
    invisible(NULL)
  }
  
  # Yeni dosya geldiginde mevcut Excel sayfasini beklemeden ilk sayfayi okur.
  shiny::observeEvent(input$data_file, {
    f <- input$data_file
    if (is.null(f)) return(invisible(NULL))
    ext <- tolower(tools::file_ext(f$name))
    if (ext %in% c("xlsx", "xls")) {
      sheets <- tryCatch(readxl::excel_sheets(f$datapath), error = function(e) character())
      if (length(sheets)) shiny::updateSelectInput(session, "sheet", choices = sheets, selected = sheets[1])
    }
    load_file()
  }, ignoreNULL = TRUE)
  
  # Sayfa degisirse tekrar okur; onceki dosyanin eski sayfa adi kullanilmaz.
  shiny::observeEvent(input$sheet, {
    f <- shiny::isolate(input$data_file)
    if (is.null(f) || !tolower(tools::file_ext(f$name)) %in% c("xlsx", "xls"))
      return(invisible(NULL))
    load_file(input$sheet)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)
  
  output$sheet_ui <- shiny::renderUI({
    if (!has_file()) return(NULL)
    ext <- tolower(tools::file_ext(input$data_file$name))
    if (!ext %in% c("xlsx", "xls")) return(NULL)
    sheets <- tryCatch(readxl::excel_sheets(input$data_file$datapath), error = function(e) character())
    if (!length(sheets)) return(NULL)
    shiny::selectInput("sheet", "Excel sayfası", choices = sheets, selected = sheets[1], width = "100%")
  })
  
  # Aralik secici veri okunduktan SONRA kurulur; onceki 1-3 varsayimi kalmaz.
  output$obs_range_ui <- shiny::renderUI({
    st <- upload_state()
    if (is.null(st$data)) return(NULL)
    shiny::sliderInput("obs_range", "Gözlem aralığı", min = 1L,
                       max = nrow(st$data), value = c(1L, nrow(st$data)), step = 1L)
  })
  
  raw_data <- shiny::reactive({
    st <- upload_state()
    if (is.null(st$data)) stop(st$error %or% "Önce Excel veya CSV dosyası yükleyin.")
    st$data
  })
  variables <- shiny::reactive(upload_state()$numeric)
  
  shiny::observeEvent(upload_state(), {
    st <- upload_state()
    if (is.null(st$data)) {
      shiny::updateSelectInput(session, "target", choices = character())
      shiny::updateSelectInput(session, "reg_y", choices = character())
      shiny::updateSelectInput(session, "reg_x", choices = character())
      return(invisible(NULL))
    }
    v <- st$numeric
    d <- st$data
    shiny::updateSelectInput(session, "target", choices = v, selected = v[1])
    shiny::updateSelectInput(session, "reg_y", choices = v, selected = v[1])
    shiny::updateSelectInput(session, "reg_x", choices = v[-1L], selected = if (length(v) > 1L) v[2] else character())
  }, ignoreInit = FALSE)
  
  shiny::observeEvent(input$reg_y, {
    v <- shiny::isolate(variables())
    if (!length(v)) return(invisible(NULL))
    options <- setdiff(v, input$reg_y)
    selected <- intersect(shiny::isolate(input$reg_x) %or% character(), options)
    if (!length(selected) && length(options)) selected <- options[1]
    shiny::updateSelectInput(session, "reg_x", choices = options, selected = selected)
  })
  
  output$file_status <- shiny::renderUI({
    st <- upload_state()
    if (is.null(st$name)) return(notify_box("Dosya bekleniyor", "Yukarıdan dosyanı seç. Yüklendiğinde burada satır ve sütun sayısını göreceksin."))
    if (!is.null(st$error))
      return(notify_box("Dosya yüklenemedi", paste0(st$name, " — ", st$error), "warning"))
    notify_box("Dosya başarıyla okundu", paste0(st$name, " · ", nrow(st$data), " satır · ",
                                                ncol(st$data), " sütun · ", length(st$numeric), " sayısal değişken"))
  })
  subset_data <- reactive({
    d <- raw_data()
    rg <- input$obs_range
    if (is.null(rg) || length(rg) != 2L) rg <- c(1, nrow(d))
    lower <- max(1L, min(nrow(d), as.integer(rg[1])))
    upper <- max(lower, min(nrow(d), as.integer(rg[2])))
    d[seq.int(lower, upper), , drop = FALSE]
  })
  data_numeric <- reactive({
    d <- subset_data()
    vv <- variables()
    if (!length(vv)) stop("Sayısal analiz değişkeni yok. Excel sütunlarını kontrol edin.")
    d[, vv, drop = FALSE]
  })
  series_data <- reactive({
    d <- subset_data(); vv <- variables()
    nm <- input$target
    if (is.null(nm) || !nm %in% vv) nm <- if (length(vv)) vv[1] else NULL
    if (is.null(nm)) stop("Seçilebilecek sayısal seri bulunamadı.")
    z <- as.numeric(d[[nm]])
    if (isTRUE(input$log_value)) {
      if (any(is.finite(z) & z <= 0)) stop("Logaritma için bütün geçerli değerler sıfırdan büyük olmalıdır.")
      z <- log(z)
    }
    if (isTRUE(input$difference)) z <- c(NA_real_, diff(z))
    data.frame(Index = seq_along(z), Donem = as.character(d[[1]]), Deger = z,
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  complete_series <- reactive({
    z <- series_data()$Deger
    # Birinci farkin ilk gozlemi tanim geregi NA'dir.
    if (isTRUE(input$difference) && length(z)) z <- z[-1]
    # 12 gözlem gibi tum analizleri engelleyen keyfi bir esik yoktur.
    # Yalnizca degiskenlik hesaplamasi icin en az 2 nokta gerekir.
    if (length(z) < 2L) stop("Seri için iki geçerli gözlem bile bulunmuyor. Daha fazla satır veya daha geniş gözlem aralığı seçin.")
    if (any(!is.finite(z))) stop("Seçili seride boş veya geçersiz kayıtlar var. Durağanlık ve ARIMA için eksiksiz, eşit aralıklı seri gerekli.")
    if (!is.finite(stats::sd(z)) || stats::sd(z) < 1e-12) stop("Sabit seri için analiz gerçekleştirilemez.")
    z
  })
  quality_stats <- reactive({
    d <- subset_data()
    data.frame(Sütun = names(d), Tür = vapply(d, function(z) class(z)[1], character(1)),
               `Dolu kayıt` = vapply(d, function(z) sum(!is.na(z)), numeric(1)),
               `Eksik kayıt` = vapply(d, function(z) sum(is.na(z)), numeric(1)),
               `Eksik (%)` = round(vapply(d, function(z) 100 * mean(is.na(z)), numeric(1)), 2),
               check.names = FALSE)
  })
  one_stats <- function(z) {
    total <- length(z); z <- z[is.finite(z)]; n <- length(z)
    fields <- c("n", "Eksik", "Ortalama", "Medyan", "Mod", "Min", "Maks", "Std", "Varyans", "Çarpıklık", "Basıklık", "Q1", "Q3", "IQR", "Aykırı")
    if (!n) return(stats::setNames(rep(NA_real_, length(fields)), fields))
    q <- stats::quantile(z, c(.25, .75), names = FALSE)
    iqr <- diff(q); s <- if (n > 1) stats::sd(z) else NA_real_
    freq <- table(z)
    mode <- if (length(freq) && max(freq) > 1 && sum(freq == max(freq)) == 1) as.numeric(names(freq)[which.max(freq)]) else NA_real_
    mu <- mean(z)
    out <- c(n, total-n, mu, median(z), mode, min(z), max(z), s,
             if (n > 1) stats::var(z) else NA_real_,
             if (n > 2 && is.finite(s) && s > 0) mean((z-mu)^3)/s^3 else NA_real_,
             if (n > 3 && is.finite(s) && s > 0) mean((z-mu)^4)/s^4-3 else NA_real_,
             q[1], q[2], iqr, sum(z < q[1]-1.5*iqr | z > q[2]+1.5*iqr))
    stats::setNames(out, fields)
  }
  all_stats <- reactive({
    d <- data_numeric()
    m <- t(vapply(d, one_stats, numeric(15)))
    data.frame(Değişken = rownames(m), m, check.names = FALSE, row.names = NULL)
  })
  pairwise_corr <- reactive({
    d <- data_numeric()
    if (ncol(d) < 2L) stop("Korelasyon için en az 2 sayısal değişken gereklidir.")
    pairs <- combn(names(d), 2L)
    do.call(rbind, lapply(seq_len(ncol(pairs)), function(i) {
      a <- d[[pairs[1,i]]]; b <- d[[pairs[2,i]]]
      ok <- is.finite(a) & is.finite(b)
      test <- if (sum(ok) >= 3L && stats::sd(a[ok]) > 0 && stats::sd(b[ok]) > 0)
        attempt(stats::cor.test(a[ok], b[ok], method = "pearson")) else NULL
      data.frame(`Değişken 1` = pairs[1,i], `Değişken 2` = pairs[2,i],
                 n = sum(ok), `Pearson r` = if (sum(ok) >= 2L && stats::sd(a[ok]) > 0 && stats::sd(b[ok]) > 0)
                   stats::cor(a[ok], b[ok]) else NA_real_,
                 `p-değeri` = if (is.null(test)) NA_real_ else test$p.value,
                 check.names = FALSE)
    }))
  })
  model_data <- reactive({
    d <- subset_data(); vv <- variables()
    if (length(vv) < 2L) stop("Regresyon için en az 2 sayısal değişken gerekir.")
    y <- input$reg_y
    if (is.null(y) || !y %in% vv) y <- vv[1]
    xx <- intersect(input$reg_x %or% character(), setdiff(vv, y))
    if (!length(xx)) xx <- setdiff(vv, y)[1]
    d <- d[, c(y, xx), drop = FALSE]
    d <- d[Reduce(`&`, lapply(d, is.finite)), , drop = FALSE]
    # OLS icin kalan serbestlik derecesi pozitif olmali (n > X sayisi + 1).
    if (nrow(d) <= length(xx) + 1L)
      stop(paste0("Regresyonda serbestlik derecesi yetersiz: ", nrow(d),
                  " tam gözlem ve ", length(xx), " açıklayıcı değişken var. X sayısını azaltın."))
    if (any(vapply(d, function(v) !is.finite(stats::sd(v)) || stats::sd(v) <= 1e-12, logical(1))))
      stop("Bağımlı veya bağımsız değişkenlerden en az biri sabit. Farklı değişken seçin.")
    list(data = d, y = y, x = xx)
  })
  model_fit <- reactive({
    info <- model_data()
    # Her turden (bosluk, Turkce harf vb.) sutun adi guvenle ele alinir.
    backtick <- function(s) paste0("`", gsub("`", "", s, fixed = TRUE), "`")
    formula <- stats::as.formula(paste(backtick(info$y), "~", paste(backtick(info$x), collapse = " + ")))
    fit <- stats::lm(formula, data = info$data)
    if (fit$rank != length(stats::coef(fit))) stop("Bağımsız değişkenler arasında tam doğrusal bağlantı var; X seçimini azaltın.")
    fit
  })
  ols_results <- reactive({
    fit <- model_fit(); coeff <- summary(fit)$coefficients
    ci <- stats::confint(fit, level = .95)
    data.frame(Terim = rownames(coeff), Katsayı = coeff[,1], `Std. hata` = coeff[,2],
               t = coeff[,3], `p-değeri` = coeff[,4], `%95 alt` = ci[,1], `%95 üst` = ci[,2],
               check.names = FALSE, row.names = NULL)
  })
  hac_results <- reactive({
    fit <- model_fit(); n <- stats::nobs(fit)
    lag <- min(n - 1L, floor(4 * (n/100)^(2/9)))
    vc <- sandwich::NeweyWest(fit, lag = lag, prewhite = FALSE, adjust = TRUE)
    ct <- lmtest::coeftest(fit, vcov. = vc)
    d <- data.frame(Terim = rownames(ct), Katsayı = ct[,1], `HAC std. hata` = ct[,2],
                    t = ct[,3], `p-değeri` = ct[,4], check.names = FALSE, row.names = NULL)
    attr(d, "lag") <- lag
    d
  })
  diagnostics <- reactive({
    fit <- model_fit(); resid <- stats::residuals(fit)
    jb <- if (length(resid) >= 8 && stats::sd(resid) > 0) attempt(tseries::jarque.bera.test(resid)) else NULL
    bg <- attempt(lmtest::bgtest(fit, order = 1))
    bp <- attempt(lmtest::bptest(fit))
    dw <- attempt(lmtest::dwtest(fit, alternative = "two.sided"))
    sw <- if (length(resid) >= 3L && length(resid) <= 5000L) attempt(stats::shapiro.test(resid)) else NULL
    X <- stats::model.matrix(fit)[, -1L, drop = FALSE]
    white <- attempt({
      if (ncol(X) >= nrow(X) - 1L) stop("Yetersiz serbestlik derecesi.")
      products <- which(upper.tri(matrix(0, ncol(X), ncol(X)), diag = TRUE), arr.ind = TRUE)
      terms <- vapply(seq_len(nrow(products)), function(i)
        X[, products[i, 1L]] * X[, products[i, 2L]], numeric(nrow(X)))
      aux <- stats::lm.fit(cbind(1, X, terms), resid^2)
      sst <- sum((resid^2 - mean(resid^2))^2)
      if (aux$df.residual <= 0L || aux$rank <= 1L || sst <= 0) stop("Yetersiz serbestlik derecesi.")
      statistic <- nrow(X) * max(0, 1 - sum(aux$residuals^2) / sst)
      list(statistic = statistic, p.value = stats::pchisq(statistic, aux$rank - 1L, lower.tail = FALSE))
    })
    tests <- list(jb, bg, bp, dw, sw, white)
    data.frame(Test = c("Jarque–Bera", "Breusch–Godfrey (lag 1)", "Breusch–Pagan", "Durbin–Watson (çift yönlü)", "Shapiro–Wilk", "White"),
               `H₀` = c("Artıklar normal dağılımla uyumlu", "İlk gecikmede otokorelasyon yok", "Hata varyansı sabit", "Birinci dereceden otokorelasyon yok", "Artıklar normal dağılımla uyumlu", "Hata varyansı sabit"),
               İstatistik = vapply(tests, function(t) if (is.null(t)) NA_real_ else as.numeric(t$statistic)[1], numeric(1)),
               `p-değeri` = vapply(tests, function(t) if (is.null(t)) NA_real_ else t$p.value[1], numeric(1)), check.names = FALSE)
  })
  vifs <- reactive({
    X <- stats::model.matrix(model_fit())
    X <- X[, colnames(X) != "(Intercept)", drop = FALSE]
    if (ncol(X) < 2L) return(data.frame(Değişken = "Tek bağımsız değişken", VIF = NA_real_))
    out <- vapply(seq_len(ncol(X)), function(i) {
      others <- X[, -i, drop = FALSE]
      aux <- stats::lm.fit(cbind(1, others), X[, i])
      sst <- sum((X[, i] - mean(X[, i]))^2)
      r2 <- 1 - sum(aux$residuals^2)/sst
      if (r2 >= 1) Inf else 1/(1-r2)
    }, numeric(1))
    data.frame(Değişken = colnames(X), VIF = out)
  })
  stationarity <- reactive({
    y <- complete_series()
    compute <- function(v, label) {
      n <- length(v)
      tests_names <- c("ADF (trendli)", "KPSS (düzey)", "KPSS (trend)", "Phillips–Perron")
      # Tum testler icin 12 satir sart degil: her test kendi kosuluyla denenir.
      # ADF'nin trendli regresyonu icin en az 5 nokta ve yeterli serbestlik
      # derecesi gerekir. Kisa seride gecikme sayisi 0'a kadar azaltilebilir.
      spread_ok <- n >= 2L && all(is.finite(v)) && is.finite(stats::sd(v)) && stats::sd(v) > 0
      a <- kl <- kt <- pp <- NULL
      if (spread_ok) {
        if (n >= 5L) {
          k <- max(0L, min(as.integer(trunc((n - 1)^(1/3))), as.integer(floor((n - 4)/3))))
          a <- attempt(tseries::adf.test(v, k = k))
        }
        if (n >= 3L) kl <- attempt(tseries::kpss.test(v, null = "Level"))
        if (n >= 4L) kt <- attempt(tseries::kpss.test(v, null = "Trend"))
        if (n >= 5L) pp <- attempt(tseries::pp.test(v))
      }
      tests <- list(a, kl, kt, pp)
      notes <- vapply(seq_along(tests), function(i) {
        if (!is.null(tests[[i]]) && is.finite(tests[[i]]$p.value[1])) "Hesaplandı"
        else if (!spread_ok) "Seri kısa, sabit veya geçersiz"
        else if (i == 1L && n < 5L) "Trendli ADF için en az 5 gözlem gerekir"
        else if (i == 2L && n < 3L) "KPSS düzey için en az 3 gözlem gerekir"
        else if (i == 3L && n < 4L) "KPSS trend için en az 4 gözlem gerekir"
        else "Test matematiksel olarak hesaplanamadı"
      }, character(1))
      data.frame(Seri = label, Gözlem = n, Test = tests_names,
                 İstatistik = vapply(tests, function(t) if (is.null(t)) NA_real_ else as.numeric(t$statistic)[1], numeric(1)),
                 `p-değeri` = vapply(tests, function(t) if (is.null(t)) NA_real_ else as.numeric(t$p.value)[1], numeric(1)),
                 Durum = notes,
                 Yorum = vapply(seq_along(tests), function(i) {
                   p <- if (is.null(tests[[i]])) NA_real_ else tests[[i]]$p.value
                   if (i %in% c(1L, 4L)) p_note(p, "Birim kök reddedilemedi.", "Birim kök reddedildi.")
                   else p_note(p, "Durağanlık reddedilemedi.", "Durağanlık reddedildi.")
                 }, character(1)), check.names = FALSE)
    }
    rbind(compute(y, "Seçili seri"), compute(diff(y), "Birinci fark"))
  })
  arima_fit <- reactive({
    z <- complete_series(); f <- as.integer(input$seasonality %or% 1)
    if (f < 1 || f > 12) stop("Mevsimsellik ayarı geçersiz.")
    if (length(z) < 3L) stop("ARIMA modeli için en az 3 değişkenlik içeren gözlem gerekir.")
    # Kisa serilerde model kendi gecikme parametrelerini secsin; 2 tam
    # mevsimsel cevrim yoksa mevsimsel ARIMA kurmak yerine model uyarisi ver.
    if (f > 1L && length(z) < 2L * f) {
      stop(paste0("Mevsimsel model için ", f, " dönemlik frekansta en az ",
                  2L*f, " gözlem gerekir. Kısa seri için 'Mevsimsiz' seçebilirsiniz."))
    }
    forecast::auto.arima(stats::ts(z, frequency = f), seasonal = f > 1,
                         approximation = FALSE, stepwise = TRUE)
  })
  forecast_data <- reactive({
    h <- max(1L, min(60L, as.integer(input$forecast_h %or% 12)))
    fc <- forecast::forecast(arima_fit(), h = h, level = c(80, 95))
    data.frame(Adım = seq_len(h), Tahmin = as.numeric(fc$mean),
               `%80 alt` = as.numeric(fc$lower[,1]), `%80 üst` = as.numeric(fc$upper[,1]),
               `%95 alt` = as.numeric(fc$lower[,2]), `%95 üst` = as.numeric(fc$upper[,2]), check.names = FALSE)
  })
  validate_forecast <- reactive({
    y <- complete_series(); n <- length(y)
    # Ayrica 30 gözlem esigi yoktur. En az 3 egitim + 2 test noktasi
    # olusabildigi sürece dogrulama denenir; kisa seride hata buyuyebilir.
    if (n < 5L) return(message_table("Dış örneklem doğrulaması için en az 3 eğitim ve 2 test gözlemi gerekir."))
    h <- min(12L, max(2L, floor(n*.2)), n - 3L)
    train <- head(y, -h); test <- tail(y, h)
    f <- as.integer(input$seasonality %or% 1)
    m <- forecast::auto.arima(stats::ts(train, frequency = f), seasonal = f > 1,
                              approximation = FALSE, stepwise = TRUE)
    pred <- as.numeric(forecast::forecast(m, h = h)$mean)
    naive <- rep(tail(train,1), h)
    calc <- function(z) c(MAE = mean(abs(test-z)), RMSE = sqrt(mean((test-z)^2)),
                          MAPE = if (any(abs(test) < 1e-8)) NA_real_ else 100*mean(abs((test-z)/test)))
    data.frame(Model = c("ARIMA (test)", "Naif referans (test)"),
               MAE = c(calc(pred)[1], calc(naive)[1]), RMSE = c(calc(pred)[2], calc(naive)[2]),
               `MAPE (%)` = c(calc(pred)[3], calc(naive)[3]), check.names = FALSE)
  })
  ljung_box <- reactive({
    fit <- arima_fit(); r <- as.numeric(stats::residuals(fit)); r <- r[is.finite(r)]
    # Tek bir minimum-12 siniri yerine pozitif test serbestlik derecesi kullanilir.
    if (length(r) < 3L) return(message_table("Ljung–Box için en az 3 artık gözlemi gerekir."))
    order <- forecast::arimaorder(fit)
    fitdf <- sum(order[intersect(names(order), c("p", "q", "P", "Q"))])
    if (!is.finite(fitdf)) fitdf <- 0L
    lag <- min(length(r) - 1L, max(2L, fitdf + 1L, floor(length(r)/5)))
    if (lag <= fitdf) return(message_table("Seçilen ARIMA düzeninde Ljung–Box için yeterli serbestlik derecesi kalmadı."))
    test <- stats::Box.test(r, lag = lag, type = "Ljung-Box", fitdf = fitdf)
    data.frame(Test = paste0("Ljung–Box, lag ", lag), İstatistik = as.numeric(test$statistic),
               `p-değeri` = test$p.value, check.names = FALSE)
  })
  granger_results <- reactive({
    # Granger, OLS modelinin kurulmasina BAGIMLI DEGILDIR.
    # Yalnizca secilen iki degiskenin eksiksiz gozlemleri kullanilir.
    vv <- variables()
    if (length(vv) < 2L) stop("Granger için en az iki sayısal değişken gerekli.")
    y <- input$reg_y
    if (is.null(y) || !y %in% vv) y <- vv[1]
    xx <- intersect(input$reg_x %or% character(), setdiff(vv, y))
    if (!length(xx)) xx <- setdiff(vv, y)[1]
    x <- xx[1]
    dd <- subset_data()[, c(x, y), drop = FALSE]
    names(dd) <- c("X", "Y")
    dd <- dd[stats::complete.cases(dd),,drop = FALSE]
    if (!nrow(dd) || stats::sd(dd$X) <= 1e-12 || stats::sd(dd$Y) <= 1e-12)
      stop("Granger için iki değişken de değişkenlik göstermelidir.")
    k <- max(1L, min(12L, as.integer(input$granger_lag %or% 2)))
    # Iki serili Granger'in kisitsiz denkleminde kalan serbestlik derecesi:
    # n - 3k - 1 > 0. Bu matematiksel sart disinda keyfi esik yok.
    if (nrow(dd) <= 3L*k+1L)
      stop(paste0("Granger için bu gecikme (", k,") ve ", nrow(dd),
                  " gözlemle serbestlik derecesi yetersiz. Gecikmeyi azaltın."))
    a <- attempt(lmtest::grangertest(Y ~ X, order = k, data = dd))
    b <- attempt(lmtest::grangertest(X ~ Y, order = k, data = dd))
    data.frame(Yön = c(paste(x, "→", y), paste(y, "→", x)),
               F = c(if (is.null(a)) NA_real_ else a$F[2], if (is.null(b)) NA_real_ else b$F[2]),
               `p-değeri` = c(if (is.null(a)) NA_real_ else a$`Pr(>F)`[2],
                              if (is.null(b)) NA_real_ else b$`Pr(>F)`[2]), check.names = FALSE)
  })
  
  # --------- MODUL TABLOLARI ---------
  output$quality_table <- render_safe_table(quality_stats())
  output$preview_table <- render_safe_table(head(subset_data(), 12))
  output$stats_basic <- render_safe_table({
    d <- all_stats(); d[,c("Değişken","n","Eksik","Ortalama","Medyan","Mod","Min","Maks"),drop=FALSE]
  })
  output$stats_dispersion <- render_safe_table({
    d <- all_stats(); d[,c("Değişken","Std","Varyans","Çarpıklık","Basıklık","Q1","Q3","IQR","Aykırı"),drop=FALSE]
  })
  output$corr_table <- render_safe_table(pairwise_corr())
  output$ols_table <- render_safe_table(coefficient_comments(ols_results()))
  output$hac_table <- render_safe_table(coefficient_comments(hac_results()))
  output$diagnostics_table <- render_safe_table(diagnostics())
  output$vif_table <- render_safe_table(vifs())
  output$stationarity_table <- render_safe_table(stationarity())
  output$forecast_table <- render_safe_table(forecast_data())
  output$validation_table <- render_safe_table(validate_forecast())
  output$ljung_table <- render_safe_table(ljung_box())
  output$granger_table <- render_safe_table(granger_results())
  
  theme_chart <- function() ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", colour = "#173348", size = 14),
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_line(color = "#E7EFF1", linewidth = .35),
    axis.text = ggplot2::element_text(colour = "#637C86"),
    axis.title = ggplot2::element_text(colour = "#335360"),
    legend.position = "top")
  output$series_chart <- renderPlot({
    d <- tryCatch(series_data(), error = function(e) e)
    if (inherits(d, "error")) {
      graphics::plot.new()
      graphics::text(.5, .5, conditionMessage(d), col = "#667E8B", cex = .9)
      return(invisible(NULL))
    }
    if (sum(is.finite(d$Deger)) < 2L) {
      graphics::plot.new(); graphics::text(.5, .5, "Grafik için en az iki geçerli gözlem gerekir.")
      return(invisible(NULL))
    }
    ggplot2::ggplot(d, ggplot2::aes(Index, Deger)) +
      ggplot2::geom_line(color = "#008D91", linewidth = 1) +
      ggplot2::labs(x = "Gözlem sırası", y = input$target %or% "Değer") + theme_chart()
  })
  output$corr_chart <- renderPlot({
    d <- corr_matrices()[[1L]]
    M <- as.matrix(d[, -1L, drop = FALSE])
    rownames(M) <- d[[1L]]
    df <- expand.grid(A = rownames(M), B = colnames(M), stringsAsFactors = FALSE)
    df$r <- as.vector(M)
    ggplot2::ggplot(df, ggplot2::aes(A,B,fill=r)) +
      ggplot2::geom_tile(color = "white", linewidth = 1) +
      ggplot2::geom_text(ggplot2::aes(label = ifelse(is.na(r),"—",sprintf("%.2f",r))), size=3.5) +
      ggplot2::scale_fill_gradient2(low="#DE766C",mid="#FFFFFF",high="#008D91",midpoint=0,limits=c(-1,1)) +
      ggplot2::coord_equal() + ggplot2::labs(x=NULL,y=NULL,fill="Pearson r") + theme_chart() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle=35,hjust=1))
  })
  residual_chart <- reactive({
    fit <- model_fit()
    d <- data.frame(Fitted = as.numeric(stats::fitted(fit)), Residual = as.numeric(stats::residuals(fit)))
    ggplot2::ggplot(d, ggplot2::aes(Fitted, Residual)) +
      ggplot2::geom_point(color="#008D91",alpha=.7) +
      ggplot2::geom_hline(yintercept=0,linetype="dashed",color="#DE766C") +
      ggplot2::labs(x="Tahmin edilen değer", y="Artık") + theme_chart()
  })
  output$residual_plot <- renderPlot(residual_chart())
  lag_chart <- function(kind, color = "#008D91") {
    z <- complete_series()
    if (length(z) < 4L) {
      stop(paste(kind, "grafiği için en az 4 gözlem gerekir."))
    }
    maxlag <- min(30L, length(z)-2L)
    a <- if (kind == "ACF") stats::acf(z, plot=FALSE, lag.max=maxlag)
    else stats::pacf(z, plot=FALSE, lag.max=maxlag)
    values <- as.numeric(a$acf); lags <- as.numeric(a$lag)
    if (kind == "ACF") { values <- values[-1L]; lags <- lags[-1L] }
    d <- data.frame(Lag=lags, Cor=values)
    ggplot2::ggplot(d,ggplot2::aes(Lag,Cor))+
      ggplot2::geom_segment(ggplot2::aes(xend=Lag,yend=0),color=color,linewidth=.7)+
      ggplot2::geom_hline(yintercept=c(-1.96,1.96)/sqrt(length(z)),linetype="dashed",color="#DE766C")+
      ggplot2::labs(x="Gecikme",y=kind) + theme_chart()
  }
  output$acf_plot <- renderPlot(lag_chart("ACF"))
  output$pacf_plot <- renderPlot(lag_chart("PACF"))
  forecast_chart <- reactive({
    observed <- complete_series()
    past <- data.frame(x = seq_along(observed), y = observed)
    future <- forecast_data()
    future$x <- length(observed) + future$Adım
    line <- rbind(tail(past, 1L), data.frame(x = future$x, y = future$Tahmin))
    ggplot2::ggplot() +
      ggplot2::geom_vline(xintercept = length(observed) + .5, linetype = "dashed", color = "#788893") +
      ggplot2::geom_ribbon(data = future, ggplot2::aes(x, ymin = `%95 alt`, ymax = `%95 üst`, fill = "%95 aralık"), alpha = .22) +
      ggplot2::geom_ribbon(data = future, ggplot2::aes(x, ymin = `%80 alt`, ymax = `%80 üst`, fill = "%80 aralık"), alpha = .35) +
      ggplot2::geom_linerange(data = future[nrow(future) == 1L, , drop = FALSE],
                               ggplot2::aes(x, ymin = `%95 alt`, ymax = `%95 üst`), color = "#74A9CF", linewidth = 1) +
      ggplot2::geom_line(data = past, ggplot2::aes(x, y, color = "Gözlem"), linewidth = .8) +
      ggplot2::geom_line(data = line, ggplot2::aes(x, y, color = "ARIMA tahmini"), linewidth = 1) +
      ggplot2::geom_point(data = future, ggplot2::aes(x, Tahmin, color = "ARIMA tahmini"), size = 1.8) +
      ggplot2::scale_color_manual(values = c("Gözlem" = "#173348", "ARIMA tahmini" = "#B94E2A")) +
      ggplot2::scale_fill_manual(values = c("%95 aralık" = "#74A9CF", "%80 aralık" = "#2D76AD")) +
      ggplot2::labs(title = "Gözlemler ve gelecek dönem tahminleri",
                    subtitle = "Kesikli çizginin sağında seçilen öngörü dönemi başlar.",
                    x = "Dönem sırası", y = "Seri değeri", color = NULL, fill = NULL) +
      theme_chart()
  })

  output$forecast_plot <- renderPlot(forecast_chart())

  # --------- ACIKLAYICI YORUMLAR ---------
  output$overview_metrics <- renderUI({
    if (is.null(upload_state()$data)) return(notify_box("Başlangıç", "Sayfanın üstündeki yükleme alanından Excel veya CSV dosyanı seç."))
    d <- tryCatch(series_data(),error=function(e)e)
    if (inherits(d,"error")) return(notify_box("Seri hazırlanamadı",conditionMessage(d),"warning"))
    y <- d$Deger[is.finite(d$Deger)]
    if (!length(y)) return(notify_box("Veri eksik", "Seçili seride sayısal kayıt yok.","warning"))
    div(class="metrics-row", metric("Gözlem",length(y)),metric("Ortalama",pretty_n(mean(y))),
        metric("Std. sapma",if(length(y)>1) pretty_n(stats::sd(y)) else "—"),
        metric("Son değer",pretty_n(tail(y,1))))
  })
  output$overview_note <- renderUI({
    d <- tryCatch(series_data(),error=function(e)e)
    if (inherits(d,"error")) return(NULL)
    v <- d$Deger[is.finite(d$Deger)]
    if (length(v)<2) return(NULL)
    notify_box("Grafik yorumu",paste0("İlk ve son geçerli gözlem arasındaki net değişim ",
                                      pretty_n(tail(v,1)-head(v,1))," birimdir. Bu tek başına istatistiksel trend veya nedensellik kanıtı değildir."))
  })
  output$quality_note <- renderUI({
    d <- tryCatch(subset_data(),error=function(e)e)
    if (inherits(d,"error")) return(notify_box("Veri kontrolü",conditionMessage(d),"warning"))
    miss <- sum(is.na(d)); dup <- sum(duplicated(d[[1]]))
    notify_box("Veri kalitesi",paste0(nrow(d)," satır, ",ncol(d)," sütun, ",miss,
                                      " eksik hücre ve ilk sütunda ",dup," tekrarlanan dönem var. Eksik/tutarsız dönemler zaman serisi analizlerini etkileyebilir."),
               if(miss || dup) "warning" else "info")
  })
  output$stats_note <- renderUI({
    d <- tryCatch(all_stats(),error=function(e)e)
    if(inherits(d,"error")) return(NULL)
    notify_box("İstatistikler nasıl yorumlanır?",
               "Ortalama ve medyan merkezî eğilimi; standart sapma değişkenliği gösterir. Çarpıklık dağılımın simetrisini, basıklık ise normal dağılıma göre fazla basıklığı ölçer. Aykırı gözlemler 1,5×IQR kuralıyla tanımlanır; tek başına veri hatası sayılmaz.")
  })
  output$corr_note <- renderUI({
    d <- tryCatch(pairwise_corr(),error=function(e)e)
    if(inherits(d,"error") || !any(is.finite(d$`Pearson r`))) return(NULL)
    idx <- which.max(abs(replace(d$`Pearson r`,!is.finite(d$`Pearson r`),0)))
    notify_box("Korelasyon yorumu",paste0("En yüksek mutlak doğrusal ilişki ",d$`Değişken 1`[idx],
                                          " ve ",d$`Değişken 2`[idx]," arasında: r = ",pretty_n(d$`Pearson r`[idx]),
                                          ", p = ",pretty_p(d$`p-değeri`[idx]),". Korelasyon nedenselliği kanıtlamaz; ortak trendler sahte ilişki üretebilir."))
  })
  output$reg_metrics <- renderUI({
    fit <- tryCatch(model_fit(),error=function(e)e)
    if(inherits(fit,"error")) return(notify_box("Regresyon kurulamadı",conditionMessage(fit),"warning"))
    sm <- summary(fit)
    div(class="metrics-row",metric("R²",pretty_n(sm$r.squared)),metric("Düzeltilmiş R²",pretty_n(sm$adj.r.squared)),
        metric("Gözlem",stats::nobs(fit)),metric("AIC",pretty_n(stats::AIC(fit))))
  })
  output$reg_note <- renderUI({
    d <- tryCatch(ols_results(),error=function(e)e)
    if(inherits(d,"error")) return(NULL)
    d <- d[d$Terim!="(Intercept)",,drop=FALSE]
    if(!nrow(d)) return(NULL)
    lines <- vapply(seq_len(nrow(d)),function(i) paste0(d$Terim[i]," katsayısı ",pretty_n(d$Katsayı[i]),
                                                        " (p = ",pretty_p(d$`p-değeri`[i]),"): ",if(is.finite(d$`p-değeri`[i]) && d$`p-değeri`[i]<.05)
                                                          "istatistiksel olarak anlamlı koşullu ilişki gözlendi." else "anlamlı ilişki için yeterli kanıt yok."),character(1))
    notify_box("Katsayı yorumu",paste(paste(lines,collapse=" "),
                                      "HAC standart hataları otokorelasyon ve değişen varyans altında alternatif çıkarım sağlar. Katsayı anlamlılığı nedensellik demek değildir."))
  })
  output$diagnostics_note <- renderUI({
    d <- tryCatch(diagnostics(),error=function(e)e)
    if(inherits(d,"error")) return(NULL)
    descriptions <- paste0(d$Test, " testi için H₀ reddine ilişkin")
    lines <- vapply(seq_len(nrow(d)), function(i) paste0(descriptions[i]," ",
                                                         if(is.finite(d$`p-değeri`[i]) && d$`p-değeri`[i]<.05) "istatistiksel bulgu var." else if(is.finite(d$`p-değeri`[i])) "yeterli kanıt yok." else "test hesaplanamadı."),character(1))
    notify_box("Tanı sonuçlarının özeti",paste(paste(lines,collapse=" "),
                                               "p ≥ 0,05, varsayımın kesin sağlandığını kanıtlamaz. VIF>5 dikkat, VIF>10 daha güçlü çoklu bağlantı uyarısıdır."))
  })
  output$stationarity_note <- renderUI({
    d <- tryCatch(stationarity(),error=function(e)e)
    if(inherits(d,"error")) return(notify_box("Durağanlık hesaplanamadı",conditionMessage(d),"warning"))
    notify_box("ADF ve KPSS beraber yorumlanmalı",paste0(
      "ADF (seçili seri): ",p_note(d$`p-değeri`[1],"Birim kök olasılığı sürmektedir.","Birim köke karşı kanıt var."),
      " KPSS (düzey): ",p_note(d$`p-değeri`[2],"Düzey durağanlığı reddedilemedi.","Düzey durağanlığına karşı kanıt var."),
      " KPSS (trend): ",p_note(d$`p-değeri`[3],"Trend durağanlığı reddedilemedi.","Trend durağanlığına karşı kanıt var."),
      " Tablo seçili dönüşümü ve onun birinci farkını gösterir. ADF ve PP için H₀ birim kök, KPSS için durağanlıktır.",
      " Testlerin 'Durum' sütunu, kısa serilerde neden sonuç üretilmediğini belirtir."))
  })
  output$arima_metrics <- renderUI({
    fit <- tryCatch(arima_fit(),error=function(e)e)
    if(inherits(fit,"error")) return(notify_box("ARIMA hesaplanamadı",conditionMessage(fit),"warning"))
    o <- forecast::arimaorder(fit)
    label <- paste0("(", paste(o[c("p", "d", "q")], collapse = ","), ")")
    if (all(c("P", "D", "Q", "Frequency") %in% names(o))) {
      label <- paste0(label, " × (", paste(o[c("P", "D", "Q")], collapse = ","), ")[", o["Frequency"], "]")
    }
    res <- stats::residuals(fit)
    div(class="metrics-row", metric("ARIMA (p,d,q)",label),metric("AICc",pretty_n(fit$aicc)),
        metric("Model içi RMSE",pretty_n(sqrt(mean(res^2,na.rm=TRUE)))),metric("Model gözlemi",length(complete_series())))
  })
  output$arima_note <- renderUI({
    d <- tryCatch(forecast_data(),error=function(e)e)
    if(inherits(d,"error")) return(NULL)
    z <- tail(d,1)
    l <- tryCatch(ljung_box(),error=function(e)NULL)
    msg <- paste0("Son tahmin adımı: ",pretty_n(z$Tahmin),"; %95 tahmin aralığı [",pretty_n(z$`%95 alt`),", ",pretty_n(z$`%95 üst`),"]. ",
                  "Aralık model varsayımlarına bağlıdır. ")
    if(!is.null(l) && "p-değeri" %in% names(l)) msg <- paste0(msg,
                                                              "Ljung–Box: ",p_note(l$`p-değeri`,"Artık otokorelasyonu için yeterli kanıt yok.","Artık otokorelasyonu için kanıt var.")," ")
    notify_box("ARIMA yorumu",paste0(msg,"Test verisi RMSE/MAE değerlerini naif referansla karşılaştırmak daha sağlıklı bir değerlendirmedir. MAPE sıfır değerlerde güvenilir değildir."))
  })
  output$granger_note <- renderUI({
    d <- tryCatch(granger_results(),error=function(e)e)
    if(inherits(d,"error")) return(notify_box("Granger hesaplanamadı",conditionMessage(d),"warning"))
    lines <- vapply(seq_len(nrow(d)),function(i) paste0(d$Yön[i],": ",
                                                        p_note(d$`p-değeri`[i],"Ek öngörü katkısı için kanıt yetersiz.","Gecikmeli değerler ek öngörü bilgisi taşıyor.")),character(1))
    notify_box("Granger yorumu",paste0(paste(lines,collapse=" "),
                                       " Granger testi yapısal neden-sonuç kanıtı değildir. Önce durağanlık, gecikme ve eşbütünleşme varsayımlarını değerlendirin."))
  })
  
  corr_matrices <- reactive({
    d <- data_numeric()
    pairs <- pairwise_corr()
    keys <- names(d)
    values <- matrix(NA_real_, length(keys), length(keys), dimnames = list(keys, keys))
    p_values <- values
    diag(values) <- vapply(d, function(x) {
      z <- x[is.finite(x)]
      if (length(z) >= 2L && stats::sd(z) > 0) 1 else NA_real_
    }, numeric(1))
    ij <- cbind(match(pairs[[1]], keys), match(pairs[[2]], keys))
    ij <- rbind(ij, ij[, 2:1, drop = FALSE])
    values[ij] <- rep(pairs[["Pearson r"]], 2L)
    p_values[ij] <- rep(pairs[["p-değeri"]], 2L)
    as_table <- function(m) data.frame(Değişken = keys, m, check.names = FALSE, row.names = NULL)
    list("Pearson r" = as_table(values), "P değerleri" = as_table(p_values),
         "Değişken çiftleri" = pairs)
  })
  output$corr_matrix <- render_safe_table(corr_matrices()[[1L]])

  model_summary <- reactive({
    fit <- model_fit()
    sm <- summary(fit)
    f <- sm$fstatistic
    data.frame(Bağımlı = model_data()$y, Gözlem = stats::nobs(fit),
               `R²` = sm$r.squared, `Düzeltilmiş R²` = sm$adj.r.squared,
               F = unname(f[1L]), `F p-değeri` = unname(stats::pf(f[1L], f[2L], f[3L], lower.tail = FALSE)),
               AIC = stats::AIC(fit), check.names = FALSE)
  })
  output$reg_summary <- render_safe_table(model_summary())

  coefficient_comments <- function(d) {
    d$Yorum <- vapply(seq_len(nrow(d)), function(i) {
      estimate <- d$Katsayı[i]
      effect <- if (d$Terim[i] == "(Intercept)") {
        paste("X değerleri sıfırken tahmini Y", pretty_n(estimate))
      } else {
        paste("Diğer değişkenler sabitken X bir birim arttığında tahmini Y değişimi", pretty_n(estimate))
      }
      paste0(effect, ". ", p_note(d[["p-değeri"]][i],
                                    "Katsayının sıfır olduğu hipotezi reddedilemedi.",
                                    "Katsayının sıfır olduğu hipotezi reddedildi."))
    }, character(1))
    d
  }

  regression_sections <- function() {
    sm <- model_summary()
    sm$Yorum <- p_note(sm[["F p-değeri"]],
      "Eğim katsayılarının birlikte sıfır olduğu hipotezi reddedilemedi.",
      "En az bir eğim katsayısının sıfırdan farklı olduğuna ilişkin kanıt var.")
    diag <- diagnostics()
    diag$Yorum <- vapply(diag[["p-değeri"]], p_note, character(1),
                         null_text = "H₀ reddedilemedi.", alternative_text = "H₀ reddedildi.")
    vif <- vifs()
    vif$Yorum <- vapply(vif$VIF, function(x) {
      if (is.na(x)) return("Tek açıklayıcı değişkende hesaplanmaz.")
      if (x >= 10) return("Yüksek çoklu doğrusal bağlantı uyarısı.")
      if (x >= 5) return("Çoklu doğrusal bağlantı açısından incelenmeli.")
      "VIF 5 eşiğinin altında."
    }, character(1))
    list("Model özeti ve F testi" = sm,
         "OLS katsayı sınamaları (%5)" = coefficient_comments(ols_results()),
         "Newey–West katsayı testleri" = table_guard(coefficient_comments(hac_results())),
         "Varsayımların sınanması (%5)" = diag,
         "Çoklu doğrusal bağlantı" = vif)
  }

  output$scatter_x_ui <- renderUI({
    v <- variables()
    selectInput("scatter_x", "X değişkeni", choices = v, selected = tail(v, 1))
  })
  custom_chart <- reactive({
    kind <- input$custom_type %or% "Zaman grafiği"
    color <- input$custom_color %or% "#008D91"
    if (kind %in% c("ACF", "PACF")) {
      chart <- lag_chart(kind, color)
    } else {
      d <- series_data()
      label <- input$target %or% "Değer"
      validate(need(any(is.finite(d$Deger)), "Geçerli gözlem bulunamadı."))
      chart <- switch(kind,
        "Zaman grafiği" = ggplot2::ggplot(d, ggplot2::aes(Index, Deger)) +
          ggplot2::geom_line(color = color) + ggplot2::geom_point(color = color) +
          ggplot2::labs(x = "Gözlem sırası", y = label),
        "Saçılım" = {
          x <- input$scatter_x
          validate(need(length(x) == 1L && x %in% variables(), "X değişkeni seçin."))
          d$X <- subset_data()[[x]]
          validate(need(any(is.finite(d$X) & is.finite(d$Deger)), "Ortak geçerli gözlem yok."))
          ggplot2::ggplot(d, ggplot2::aes(X, Deger)) + ggplot2::geom_point(color = color) +
            ggplot2::labs(x = x, y = label)
        },
        "Histogram" = ggplot2::ggplot(d, ggplot2::aes(Deger)) +
          ggplot2::geom_histogram(bins = max(2L, min(100L, input$bins %or% 20L)), fill = color) +
          ggplot2::labs(x = label, y = "Frekans"),
        "Kutu" = ggplot2::ggplot(d, ggplot2::aes(y = Deger)) +
          ggplot2::geom_boxplot(fill = color, alpha = .35) + ggplot2::labs(x = NULL, y = label),
        "Yoğunluk" = {
          validate(need(sum(is.finite(d$Deger)) >= 2L, "Yoğunluk için en az iki gözlem gerekir."))
          ggplot2::ggplot(d, ggplot2::aes(Deger)) +
            ggplot2::geom_density(color = color, fill = color, alpha = .2) +
            ggplot2::labs(x = label, y = "Yoğunluk")
        })
    }
    chart + ggplot2::labs(title = if (nzchar(input$custom_title %or% "")) input$custom_title else kind) +
      theme_chart()
  })
  output$custom_plot <- renderPlot({
    chart <- tryCatch(custom_chart(), error = function(e) {
      validate(need(FALSE, conditionMessage(e)))
    })
    print(chart)
  })
  output$custom_png <- downloadHandler(
    filename = function() paste0("Grafik_", Sys.Date(), ".png"),
    content = function(file) ggplot2::ggsave(file, custom_chart(), device = "png",
                                              width = 9, height = 5, dpi = 180, bg = "white"))

  # Her bölüm satır bazında sayfalanır. Değişken adları ve yorumlar kaydırılır.
  write_pdf <- function(file, title, sections, chart = NULL, notes = NULL, intro = NULL) {
    grDevices::cairo_pdf(file, width = 11.69, height = 8.27, family = "sans")
    on.exit(grDevices::dev.off(), add = TRUE)
    page_number <- 0L
    page <- function() {
      grid::grid.newpage()
      page_number <<- page_number + 1L
      grid::grid.rect(.05, .96, .9, .085, just = c("left", "top"),
                      gp = grid::gpar(fill = "#173348", col = NA))
      grid::grid.text(title, .065, .917, just = "left",
                      gp = grid::gpar(fontsize = 16, fontface = "bold", col = "white"))
      grid::grid.text(paste("Sayfa", page_number), .95, .035, just = "right",
                      gp = grid::gpar(fontsize = 8, col = "#526C77"))
      .85
    }
    heading <- function(text, y) {
      grid::grid.text(text, .05, y, just = c("left", "top"),
                      gp = grid::gpar(fontsize = 11, fontface = "bold", col = "#007E85"))
      y - .036
    }
    wrap_cell <- function(value, width) {
      if (is.na(value) || !nzchar(value)) return("—")
      words <- strsplit(trimws(value), "[[:space:]]+")[[1L]]
      parts <- lapply(words[nzchar(words)], function(word) {
        starts <- seq.int(1L, nchar(word), by = width)
        substring(word, starts, starts + width - 1L)
      })
      lines <- strwrap(paste(unlist(parts), collapse = " "), width = width + 1L)
      if (length(lines)) lines else "—"
    }
    paragraph <- function(text, y) {
      for (line in wrap_cell(text, 105L)) {
        if (y < .075) y <- page()
        grid::grid.text(line, .05, y, just = c("left", "top"),
                        gp = grid::gpar(fontsize = 9.5, col = "#526C77"))
        y <- y - .022
      }
      y - .014
    }
    y <- page()
    for (section in names(sections)) {
      d <- sections[[section]]
      if (is.null(d)) {
        if (y < .17) y <- page()
        y <- paragraph(notes[[section]], heading(section, y))
        next
      }
      if (!nrow(d)) d <- message_table("Sonuç bulunamadı.")
      cols <- seq_len(ncol(d))
      groups <- if (length(cols) <= 8L) list(cols) else
        lapply(split(cols[-1L], ceiling(seq_along(cols[-1L]) / 7)), function(x) c(1L, x))
      for (g in seq_along(groups)) {
        cols <- groups[[g]]
        label <- if (length(groups) == 1L) section else paste0(section, " · ", g, "/", length(groups))
        df <- d[, cols, drop = FALSE]
        weights <- vapply(seq_along(df), function(j) {
          if (is.numeric(df[[j]])) return(12)
          max(13, min(40, max(nchar(c(names(df)[j], df[[j]])), na.rm = TRUE)))
        }, numeric(1))
        widths <- .90 * weights / sum(weights)
        starts <- .05 + c(0, head(cumsum(widths), -1L))
        chars <- pmax(5L, floor(120 * widths) - 2L)
        headers <- Map(wrap_cell, names(df), chars)
        draw <- function(lines, y, fill, header = FALSE) {
          height <- .014 + .020 * max(lengths(lines))
          grid::grid.rect(.05, y, .9, height, just = c("left", "top"),
                          gp = grid::gpar(fill = fill, col = NA))
          for (j in seq_along(lines)) {
            for (k in seq_along(lines[[j]])) {
              grid::grid.text(lines[[j]][k], starts[j] + .006, y - .007 - .02 * (k - 1L),
                              just = c("left", "top"),
                              gp = grid::gpar(fontsize = 8.5, col = if (header) "white" else "#173348",
                                              fontface = if (header) "bold" else "plain"))
            }
          }
          y - height
        }
        row_lines <- function(i) {
          cells <- lapply(df, function(column) {
            x <- column[i]
            if (is.na(x)) return("—")
            if (is.numeric(x)) format(x, digits = 6, trim = TRUE) else as.character(x)
          })
          Map(wrap_cell, cells, chars)
        }
        min_space <- .036 + .028 + .020 * (max(lengths(headers)) + max(lengths(row_lines(1L))))
        section_intro <- if (g == 1L) intro[[section]] else NULL
        if (length(section_intro)) min_space <- min_space + .014 + .022 * length(wrap_cell(section_intro, 105L))
        if (y - min_space < .065 && y < .85) y <- page()
        y <- heading(label, y)
        if (length(section_intro)) y <- paragraph(section_intro, y)
        y <- draw(headers, y, "#12656D", TRUE)
        for (i in seq_len(nrow(df))) {
          lines <- row_lines(i)
          fill <- if (i %% 2L == 1L) "#EDF6F7" else "white"
          while (max(lengths(lines)) > 0L) {
            fit <- floor((y - .065 - .014) / .020)
            if (fit < 1L) {
              y <- heading(paste(label, "(devam)"), page())
              y <- draw(headers, y, "#12656D", TRUE)
              next
            }
            y <- draw(lapply(lines, head, n = fit), y, fill)
            lines <- lapply(lines, function(x) x[seq_along(x) > fit])
          }
        }
        y <- y - .024
      }
      if (length(notes[[section]])) y <- paragraph(notes[[section]], y)
    }
    if (!is.null(chart)) {
      if (y < .48) y <- page()
      y <- heading("Grafik", y)
      print(chart, newpage = FALSE,
            vp = grid::viewport(x = .05, y = .065, width = .9, height = y - .065,
                                just = c("left", "bottom")))
    }
  }

  write_excel <- function(file, sections) {
    workbook <- openxlsx::createWorkbook()
    header <- openxlsx::createStyle(fgFill = "#12656D", fontColour = "#FFFFFF",
                                   textDecoration = "bold", wrapText = TRUE)
    wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
    stripe <- openxlsx::createStyle(fgFill = "#EDF6F7", valign = "top")
    openxlsx::addWorksheet(workbook, "İçindekiler", gridLines = FALSE)
    openxlsx::writeData(workbook, "İçindekiler", data.frame(Bölüm = names(sections)), headerStyle = header)
    openxlsx::setColWidths(workbook, "İçindekiler", cols = 1L, widths = 48)
    sheets <- make.unique(substr(names(sections), 1L, 27L))
    for (i in seq_along(sections)) {
      sheet <- sheets[i]
      d <- sections[[i]]
      openxlsx::addWorksheet(workbook, sheet, gridLines = FALSE)
      openxlsx::writeData(workbook, sheet, d, headerStyle = header, withFilter = nrow(d) > 0L)
      openxlsx::freezePane(workbook, sheet, firstRow = TRUE)
      openxlsx::setRowHeights(workbook, sheet, rows = 1, heights = 32)
      widths <- vapply(seq_along(d), function(j) {
        max(16, min(58, max(nchar(c(names(d)[j], d[[j]])), na.rm = TRUE) + 3))
      }, numeric(1))
      openxlsx::setColWidths(workbook, sheet, cols = seq_along(d), widths = widths)
      if (!nrow(d)) next
      rows <- seq_len(nrow(d)) + 1L
      openxlsx::addStyle(workbook, sheet, stripe, rows = rows[rows %% 2L == 0L],
                         cols = seq_along(d), gridExpand = TRUE, stack = TRUE)
      text_cols <- which(!vapply(d, is.numeric, logical(1)))
      if (length(text_cols)) {
        openxlsx::addStyle(workbook, sheet, wrap, rows = rows, cols = text_cols,
                           gridExpand = TRUE, stack = TRUE)
        line_counts <- Map(function(x, width) {
          n <- nchar(x)
          ifelse(is.na(n), 1, pmax(1, ceiling(n / (width - 5))))
        }, d[text_cols], widths[text_cols])
        openxlsx::setRowHeights(workbook, sheet, rows = rows,
                                heights = pmin(400, 6 + 16 * do.call(pmax, line_counts)))
      }
    }
    openxlsx::saveWorkbook(workbook, file, overwrite = TRUE)
  }
  excel_export <- function(name, sections) downloadHandler(
    filename = function() paste0(name, "_", Sys.Date(), ".xlsx"),
    content = function(file) write_excel(file, sections()))
  pdf_export <- function(name, title, sections, chart = NULL) downloadHandler(
    filename = function() paste0(name, "_", Sys.Date(), ".pdf"),
    content = function(file) write_pdf(file, title, sections(), if (is.null(chart)) NULL else chart()))

  descriptive_sections <- function() list("İstatistikler" = all_stats())
  unit_sections <- function() list("ADF, KPSS ve PP sonuçları" = stationarity())
  output$stats_excel <- excel_export("Tanimlayici_Istatistikler", descriptive_sections)
  output$stats_pdf <- pdf_export("Tanimlayici_Istatistikler", "Tanımlayıcı İstatistikler", descriptive_sections)
  output$corr_excel <- excel_export("Korelasyon_Matrisi", corr_matrices)
  output$corr_pdf <- pdf_export("Korelasyon_Matrisi", "Korelasyon Matrisi", corr_matrices)
  output$unit_excel <- excel_export("Birim_Kok_Testleri", unit_sections)
  output$unit_pdf <- pdf_export("Birim_Kok_Testleri", "Birim Kök Testleri", unit_sections)
  output$reg_pdf <- pdf_export("Regresyon_Raporu", "Regresyon Analizi", regression_sections, residual_chart)
  output$arima_pdf <- pdf_export("ARIMA_Ongoru", "ARIMA ile Öngörü", function() {
    fit <- arima_fit()
    order <- forecast::arimaorder(fit)
    model <- data.frame(Model = paste(names(order), order, sep = "=", collapse = ", "), AICc = fit$aicc)
    list("Model" = model, "Öngörü ve tahmin aralıkları" = forecast_data(),
         "Dış örneklem doğrulaması" = table_guard(validate_forecast()),
         "Ljung–Box artık testi" = table_guard(ljung_box()))
  }, forecast_chart)

  # Genel HTML özet raporu

  esc <- function(s) {
    s <- as.character(s); s[is.na(s)] <- "—"
    s <- gsub("&","&amp;",s,fixed=TRUE)
    s <- gsub("<","&lt;",s,fixed=TRUE)
    s <- gsub(">","&gt;",s,fixed=TRUE)
    gsub('"',"&quot;",s,fixed=TRUE)
  }
  html_table <- function(d) {
    if (!is.data.frame(d) || !nrow(d)) return("<p class='warn'>Sonuç bulunamadı.</p>")
    d <- number_table(d, 250L)
    header <- paste0("<th>",esc(names(d)),"</th>",collapse="")
    rows <- paste(vapply(seq_len(nrow(d)),function(i) {
      vals <- vapply(d[i,,drop=FALSE],function(x) as.character(x[1]),character(1))
      paste0("<tr>",paste0("<td>",esc(vals),"</td>",collapse=""),"</tr>")
    },character(1)),collapse="")
    paste0("<div class='overflow'><table><thead><tr>",header,"</tr></thead><tbody>",rows,"</tbody></table></div>")
  }
  report_section <- function(title, d, comment) list(title = title, table = table_guard(d), note = comment)
  render_report_section <- function(section) paste0(
    "<section><h2>", esc(section$title), "</h2>", html_table(section$table),
    "<p>", esc(section$note), "</p></section>")
  output$report <- downloadHandler(
    filename = function() paste0("Ekonometri_Ozet_Raporu_", Sys.Date(), ".", input$report_format %or% "html"),
    content = function(file) {
      d <- tryCatch(raw_data(),error=function(e)e)
      if(inherits(d,"error")) stop(conditionMessage(d))
      if(!length(variables())) stop("Rapor için sayısal değişken bulunamadı.")
      summary_text <- paste0("Dosya: ",input$data_file$name," · Gözlem: ",nrow(subset_data()),
                             " · Sayısal değişken: ",length(variables())," · Seçili seri: ",input$target %or% variables()[1],".")
      stats <- attempt(all_stats())
      corr <- attempt(pairwise_corr())
      fit <- attempt(model_fit())
      s <- attempt(stationarity())
      diag <- attempt(diagnostics())
      text_reg <- if(is.null(fit)) "Model kurulamadı veya veri yetersiz." else paste0(
        "OLS R² = ",pretty_n(summary(fit)$r.squared),"; n = ",stats::nobs(fit),
        ". Diğer değişkenler sabitken katsayılar koşullu ilişkiyi gösterir; nedensellik kanıtı değildir.")
      text_diag <- if(is.null(diag)) "Tanı testleri hesaplanamadı." else paste(vapply(seq_len(nrow(diag)),function(i)
        paste0(diag$Test[i],": ",p_note(diag$`p-değeri`[i],"H₀ reddedilemedi.","H₀ reddedildi.")),character(1)),collapse=" ")
      text_stat <- if(is.null(s)) "Yeterli eksiksiz seri olmadığı için ADF/KPSS hesaplanamadı." else
        paste0("ADF düzey: ",p_note(s$`p-değeri`[1],"Birim kök reddedilemedi.","Birim kök reddedildi."),
               " KPSS düzey: ",p_note(s$`p-değeri`[2],"Durağanlık reddedilemedi.","Durağanlık reddedildi."))
      f <- attempt(forecast_data())
      text_arima <- if(is.null(f)) "ARIMA uygun gözlem olmadığı için hesaplanamadı." else
        paste0("Son tahmin: ",pretty_n(tail(f$Tahmin,1)),"; %95 aralık: [",
               pretty_n(tail(f$`%95 alt`,1)),", ",pretty_n(tail(f$`%95 üst`,1)),"].")
      gr <- attempt(granger_results())
      text_gr <- if(is.null(gr)) "Granger testi bu değişkenler ve veriyle hesaplanamadı." else
        paste(vapply(seq_len(nrow(gr)),function(i) paste0(gr$Yön[i]," için p = ",pretty_p(gr$`p-değeri`[i]),
                                                          ". ",if(is.finite(gr$`p-değeri`[i]) && gr$`p-değeri`[i]<.05)
                                                            "Öngörü katkısı lehine bulgu vardır." else "Öngörü katkısı için yeterli kanıt yoktur."),character(1)),collapse=" ")
      sections <- list(report_section("2. Tanımlayıcı istatistikler", if(is.null(stats)) message_table("İstatistik hesaplanamadı.") else stats,
                                    "Ortalama-medyan farkı, standart sapma, çarpıklık ve aykırı değerler birlikte yorumlanmalıdır. Mod yalnızca tek bir baskın tekrar değeri varsa gösterilir."),
                     report_section("3. Pearson korelasyonu", if(is.null(corr)) message_table("En az iki sayısal sütun gerekli.") else corr,
                                    "İlişkiyi ve yönünü Pearson r açıklar; korelasyon tek başına nedensellik göstermez. Trend ve çoklu test etkisi dikkate alınmalıdır."),
                     report_section("4. OLS katsayıları",ols_results(),text_reg),
                     report_section("5. HAC (Newey–West) katsayıları",hac_results(),
                                    "HAC katsayı tahminini değil, standart hataları ve p-değerlerini günceller."),
                     report_section("6. Regresyon tanıları",diagnostics(),text_diag),
                     report_section("7. Çoklu doğrusal bağlantı (VIF)",vifs(),
                                    "Yüksek VIF bağımsız değişkenler arasında güçlü doğrusal ilişki bulunduğunu gösterebilir; 5 ve 10 eşikleri kılavuz niteliğindedir."),
                     report_section("8. ADF ve KPSS durağanlığı",stationarity(),text_stat),
                     report_section("9. ARIMA tahminleri",forecast_data(),text_arima),
                     report_section("10. ARIMA dış örneklem testi",validate_forecast(),
                                    "Tahmin hataları test dönemi üzerinden hesaplanır. MAPE sıfır gerçek değerlerde uygun değildir."),
                     report_section("11. Ljung–Box artık analizi",ljung_box(),
                                    "H₀ artık seride seçilen gecikmelere kadar otokorelasyon bulunmadığıdır."),
                     report_section("12. Granger öngörü nedenselliği",granger_results(),text_gr))
      limits <- paste0("p ≥ 0,05 sıfır hipotezini kanıtlamaz. Gözlemler eşit zaman aralıklı olmalıdır. ",
                     "Eksik dönemler, yapısal kırılmalar, çoklu testler, durağan olmayan seriler ve model kurulumu sonuçları etkiler. ",
                     "Granger ve regresyon, yapısal nedenselliği tek başına kanıtlamaz. ",
                     "Kısa serilerde testlerin gücü düşebilir; ",
                     "serbestlik derecesi yetersiz olan testler hesaplanmaz. ",
                     "Bu rapor kurallara dayalı otomatik değerlendirmedir.")
      format <- input$report_format %or% "html"
      if (format %in% c("pdf", "xlsx")) {
        tables <- list("1. Veri özeti" = table_guard(quality_stats()))
        for (section in sections) tables[[section$title]] <- section$table
        notes <- data.frame(Bölüm = c("1. Veri özeti", vapply(sections, function(section) section$title, character(1))),
                            Açıklama = c(summary_text, vapply(sections, function(section) section$note, character(1))))
        if (format == "pdf") {
          tables["13. Akademik sınırlılıklar"] <- list(NULL)
          section_notes <- as.list(stats::setNames(notes$Açıklama[-1L], notes$Bölüm[-1L]))
          section_notes[["13. Akademik sınırlılıklar"]] <- limits
          write_pdf(file, "Ekonometrik Analiz Özet Raporu", tables, notes = section_notes,
                    intro = list("1. Veri özeti" = summary_text))
        } else {
          tables[["13. Akademik sınırlılıklar"]] <- message_table(limits)
          tables[["Bölüm açıklamaları"]] <- notes
          write_excel(file, tables)
        }
        return(invisible(NULL))
      }
      html <- paste0("<!DOCTYPE html><html lang='tr'><head><meta charset='utf-8'><title>Ekonometri Özet Raporu</title>",
                     "<style>body{font:14px/1.7 'Segoe UI',Arial,sans-serif;background:#f3f7f8;color:#23424f;margin:0}",
                     "main{max-width:1080px;background:white;margin:30px auto;padding:35px 48px;border-radius:15px}",
                     "header{background:#173348;color:white;padding:28px 32px;border-radius:12px}header h1{margin:0 0 6px;font-size:25px}",
                     "header p{color:#c1dbe0}section{padding-top:14px;margin-top:24px;border-top:1px solid #dce9ec}",
                     "h2{font-size:19px;color:#007e85}.overflow{overflow-x:auto}table{border-collapse:collapse;width:100%;font-size:12px}",
                     "th{background:#e8f4f5;text-align:left}th,td{padding:9px 11px;border-bottom:1px solid #e1eced;white-space:nowrap}",
                     "tr:nth-child(even){background:#fafdfd}p{color:#526c77}.warn{color:#a55b22}",
                     "@media print{body{background:white}main{margin:0;box-shadow:none;border-radius:0;padding:0}thead{display:table-header-group}tr{break-inside:avoid}}</style></head><body><main>",
                     "<header><h1>EKONOMETRİK ANALİZ ÖZET RAPORU</h1><p>",Sys.Date()," · Ekonometri Atölyesi v9.3</p></header>",
                     "<section><h2>1. Veri özeti</h2><p>",esc(summary_text),"</p>",html_table(table_guard(quality_stats())),"</section>",
                     paste(vapply(sections, render_report_section, character(1)), collapse = ""),
                     "<section><h2>13. Akademik sınırlılıklar</h2><p>", esc(limits), "</p></section>",
                     "</main></body></html>")
      writeLines(enc2utf8(html), file, useBytes = TRUE)
    }
  )
}

shiny::shinyApp(ui = ui, server = server)
