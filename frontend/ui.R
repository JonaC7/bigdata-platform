library(shiny)
library(shinydashboard)
library(shinyFiles)
library(DT)

ui <- dashboardPage(
  skin = "black",

  dashboardHeader(
    title = (
      "BigData Platform"
    ),
    titleWidth = 260
  ),

  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("Dashboard", tabName = "dashboard", icon = icon("chart-bar")),
      menuItem("Batch Processing", tabName = "batch", icon = icon("upload")),
      menuItem("Streaming Processing", tabName = "streaming", icon = icon("broadcast-tower")),
      menuItem("Resultados", tabName = "results", icon = icon("table")),
      menuItem("Descargas", tabName = "downloads", icon = icon("download"))
    ),
    tags$hr(),
    tags$div(
      style = "padding: 10px 15px; color: #aaa; font-size: 11px;",
      tags$p(icon("circle", style = "color:#2ecc71"), " Sistema activo"),
      tags$p(icon("server"), " Kubernetes: Minikube"),
      tags$p(icon("docker"), " Docker: Running"),
      uiOutput("system_status")
    )
  ),

  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", href = "custom.css"),
      tags$style(HTML("
        body { background-color: #0d0d0d !important; }
        .content-wrapper { background-color: #0d0d0d !important; }
        .main-header .logo { background-color: #111 !important; font-family: 'Courier New', monospace; letter-spacing: 2px; }
        .main-header .navbar { background-color: #111 !important; }
        .main-sidebar { background-color: #111 !important; }
        .sidebar-menu > li.active > a { background-color: #00ff88 !important; color: #000 !important; }
        .sidebar-menu > li > a { color: #ccc !important; }
        .sidebar-menu > li > a:hover { color: #00ff88 !important; background-color: #1a1a1a !important; }
        .box { background-color: #1a1a1a !important; border: 1px solid #2a2a2a !important; border-radius: 4px; }
        .box-header { background-color: #111 !important; color: #00ff88 !important; border-bottom: 1px solid #2a2a2a !important; }
        .box-title { color: #00ff88 !important; font-family: 'Courier New', monospace; letter-spacing: 1px; }
        .info-box { background-color: #1a1a1a !important; border: 1px solid #2a2a2a; border-radius: 4px; }
        .info-box-number { color: #00ff88 !important; }
        .info-box-text { color: #aaa !important; }
        .small-box { border-radius: 4px !important; }
        h1,h2,h3,h4,h5 { font-family: 'Courier New', monospace; }
        .btn-success { background-color: #00ff88 !important; border-color: #00cc66 !important; color: #000 !important; font-weight: bold; }
        .btn-danger { background-color: #ff3366 !important; border-color: #cc0044 !important; }
        .btn-info { background-color: #00aaff !important; border-color: #0088cc !important; }
        .shiny-input-container label { color: #ccc !important; font-family: 'Courier New', monospace; }
        .form-control { background-color: #0d0d0d !important; border: 1px solid #333 !important; color: #fff !important; }
        .form-control:focus { border-color: #00ff88 !important; box-shadow: 0 0 5px rgba(0,255,136,0.3) !important; }
        .nav-tabs-custom { background: #1a1a1a !important; border-color: #2a2a2a !important; }
        .nav-tabs-custom > .nav-tabs > li.active > a { background-color: #1a1a1a !important; color: #00ff88 !important; border-top-color: #00ff88 !important; }
        .nav-tabs-custom > .nav-tabs > li > a { color: #aaa !important; }
        pre { background-color: #0d0d0d !important; color: #00ff88 !important; border: 1px solid #2a2a2a !important; font-family: 'Courier New', monospace; }
        .progress-bar { background-color: #00ff88 !important; }
        table.dataTable { color: #cccccc !important; background-color: #0d0d0d !important; }
        table.dataTable thead th { background-color: #111111 !important; color: #00ff88 !important; border-bottom: 2px solid #00ff88 !important; }
        table.dataTable tbody tr { background-color: #0d0d0d !important; }
        table.dataTable tbody tr.odd { background-color: #111111 !important; }
        table.dataTable tbody tr.even { background-color: #0d0d0d !important; }
        table.dataTable tbody tr:hover { background-color: #1a1a1a !important; color: #00ff88 !important; }
        table.dataTable tbody td { border-color: #2a2a2a !important; color: #cccccc !important; }
        .dataTables_wrapper { background-color: #0d0d0d !important; }
        .dataTables_wrapper select, .dataTables_wrapper input { background-color: #1a1a1a !important; color: #cccccc !important; border: 1px solid #333 !important; }
        .dataTables_wrapper .dataTables_length,
        .dataTables_wrapper .dataTables_filter,
        .dataTables_wrapper .dataTables_info,
        .dataTables_wrapper .dataTables_paginate { color: #aaa !important; }
        .dataTables_wrapper .dataTables_paginate .paginate_button { color: #aaa !important; }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current { background: #00ff88 !important; color: #000 !important; border-color: #00ff88 !important; }
        .stream-active { animation: pulse 1.5s infinite; }
        @keyframes pulse { 0%{opacity:1} 50%{opacity:0.5} 100%{opacity:1} }
        .status-dot { display:inline-block; width:10px; height:10px; border-radius:50%; margin-right:6px; }
        .status-green { background-color: #00ff88; box-shadow: 0 0 6px #00ff88; }
        .status-red { background-color: #ff3366; }
        .status-yellow { background-color: #ffaa00; animation: pulse 1.5s infinite; }
      "))
    ),

    tabItems(

      # ── Dashboard ──────────────────────────────────────────────────────────
      tabItem(
        tabName = "dashboard",
        fluidRow(
          valueBoxOutput("vbox_total_logs", width = 3),
          valueBoxOutput("vbox_unique_ips", width = 3),
          valueBoxOutput("vbox_errors", width = 3),
          valueBoxOutput("vbox_success", width = 3)
        ),
        fluidRow(
          box(title = "Actividad por Hora", width = 6, status = "success", solidHeader = TRUE,
              plotOutput("plot_hourly", height = "280px")),
          box(title = "Distribución de Códigos HTTP", width = 6, status = "success", solidHeader = TRUE,
              plotOutput("plot_http_codes", height = "280px"))
        ),
        fluidRow(
          box(title = "Top 10 IPs", width = 6, status = "warning", solidHeader = TRUE,
              plotOutput("plot_top_ips", height = "280px")),
          box(title = "Métodos HTTP", width = 6, status = "warning", solidHeader = TRUE,
              plotOutput("plot_methods", height = "280px"))
        ),
        fluidRow(
          box(title = "Top Recursos Solicitados", width = 12, status = "info", solidHeader = TRUE,
              plotOutput("plot_top_resources", height = "250px"))
        )
      ),

      # ── Batch Processing ────────────────────────────────────────────────────
      tabItem(
        tabName = "batch",
        fluidRow(
          box(
            title = "Carga de Archivo de Logs (Batch)", width = 12,
            status = "success", solidHeader = TRUE,
            tags$p(style = "color:#aaa; font-size:13px;",
                   "Soporta formatos: access.log, error.log, apache.log, nginx.log"),
            fileInput("file_upload", "Seleccionar archivo de log:",
                      accept = c(".log", ".txt", "text/plain"),
                      buttonLabel = "Examinar...",
                      placeholder = "Ningún archivo seleccionado"),
            tags$hr(style = "border-color:#2a2a2a"),
            actionButton("btn_process_batch", "Procesar Archivo",
                         icon = icon("cogs"), class = "btn-success btn-lg"),
            tags$span(style = "margin-left:15px;"),
            actionButton("btn_clear_batch", "Limpiar",
                         icon = icon("trash"), class = "btn-danger")
          )
        ),
        fluidRow(
          box(
            title = "Log de Procesamiento", width = 12, status = "primary", solidHeader = TRUE,
            verbatimTextOutput("batch_log"),
            uiOutput("batch_progress_ui")
          )
        )
      ),

      # ── Streaming ────────────────────────────────────────────────────────────
      tabItem(
        tabName = "streaming",
        fluidRow(
          box(
            title = "Monitoreo en Tiempo Real (Streaming)", width = 12,
            status = "danger", solidHeader = TRUE,
            tags$p(style = "color:#aaa; font-size:13px;",
                   "Ingrese la ruta completa al archivo de log que se está generando continuamente."),
            textInput("stream_path", "Ruta del archivo de log:",
                      placeholder = "/var/log/nginx/access.log"),
            tags$div(
              style = "margin-top:10px;",
              actionButton("btn_start_stream", "Iniciar Monitoreo",
                           icon = icon("play"), class = "btn-success btn-lg"),
              tags$span(style = "margin-left:10px;"),
              actionButton("btn_stop_stream", "Detener Monitoreo",
                           icon = icon("stop"), class = "btn-danger btn-lg")
            ),
            tags$br(),
            uiOutput("stream_status_ui")
          )
        ),
        fluidRow(
          box(
            title = "Actividad en Tiempo Real", width = 8, status = "warning", solidHeader = TRUE,
            plotOutput("plot_stream_activity", height = "300px")
          ),
          box(
            title = "Últimas Entradas Detectadas", width = 4, status = "warning", solidHeader = TRUE,
            verbatimTextOutput("stream_last_lines")
          )
        ),
        fluidRow(
          box(
            title = "Contador de Eventos (Streaming)", width = 12, status = "primary", solidHeader = TRUE,
            DT::dataTableOutput("stream_table")
          )
        )
      ),

      # ── Resultados ──────────────────────────────────────────────────────────
      tabItem(
        tabName = "results",
        fluidRow(
          tabBox(
            width = 12, title = "Datos Procesados",
            tabPanel("Tabla de Logs",
                     DT::dataTableOutput("results_table")),
            tabPanel("Top IPs",
                     DT::dataTableOutput("table_top_ips")),
            tabPanel("Top Recursos",
                     DT::dataTableOutput("table_top_resources")),
            tabPanel("Navegadores",
                     DT::dataTableOutput("table_browsers"))
          )
        )
      ),

      # ── Descargas ────────────────────────────────────────────────────────────
      tabItem(
        tabName = "downloads",
        fluidRow(
          box(
            title = "Exportar Resultados", width = 6,
            status = "success", solidHeader = TRUE,
            tags$p(style = "color:#aaa;", "Descarga los logs procesados en formato CSV o JSON."),
            tags$br(),
            downloadButton("dl_csv", "Descargar CSV",
                           class = "btn-success btn-lg",
                           icon = icon("file-csv")),
            tags$br(), tags$br(),
            downloadButton("dl_json", "Descargar JSON",
                           class = "btn-info btn-lg",
                           icon = icon("file-code"))
          ),
          box(
            title = "Información del Archivo", width = 6,
            status = "primary", solidHeader = TRUE,
            uiOutput("download_info")
          )
        )
      )
    )
  )
)
