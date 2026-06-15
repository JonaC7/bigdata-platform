library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(dplyr)

# Paths shared via Kubernetes PVC
DATA_DIR   <- Sys.getenv("DATA_DIR",   "/data")
OUTPUT_DIR <- Sys.getenv("OUTPUT_DIR", "/output")

source("/processor/parser.R")
source("/processor/batch.R")
source("/processor/streaming.R")
source("/processor/analytics.R")

# ─── Helper theme ────────────────────────────────────────────────────────────
dark_theme <- function() {
  theme_minimal(base_family = "mono") +
    theme(
      plot.background   = element_rect(fill = "#1a1a1a", color = NA),
      panel.background  = element_rect(fill = "#1a1a1a", color = NA),
      panel.grid.major  = element_line(color = "#2a2a2a"),
      panel.grid.minor  = element_blank(),
      axis.text         = element_text(color = "#aaaaaa", size = 9),
      axis.title        = element_text(color = "#cccccc", size = 10),
      plot.title        = element_text(color = "#00ff88", size = 13, face = "bold"),
      legend.background = element_rect(fill = "#1a1a1a"),
      legend.text       = element_text(color = "#cccccc"),
      legend.title      = element_text(color = "#00ff88")
    )
}

# ─── Server ──────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # Reactive values
  rv <- reactiveValues(
    logs_df        = NULL,
    stats          = NULL,
    batch_messages = character(0),
    stream_active  = FALSE,
    stream_buffer  = character(0),
    stream_df      = NULL,
    stream_count   = 0L
  )

  # ── System status ──────────────────────────────────────────────────────────
  output$system_status <- renderUI({
    n <- if (!is.null(rv$logs_df)) nrow(rv$logs_df) else 0
    tags$p(icon("database"), sprintf(" Registros: %s", format(n, big.mark = ",")))
  })

  # ── Value boxes ────────────────────────────────────────────────────────────
  output$vbox_total_logs <- renderValueBox({
    n <- if (!is.null(rv$logs_df)) nrow(rv$logs_df) else 0
    valueBox(format(n, big.mark = ","), "Total de Logs", icon = icon("list"), color = "green")
  })
  output$vbox_unique_ips <- renderValueBox({
    n <- if (!is.null(rv$logs_df) && "ip" %in% names(rv$logs_df))
      n_distinct(rv$logs_df$ip) else 0
    valueBox(n, "IPs Únicas", icon = icon("network-wired"), color = "blue")
  })
  output$vbox_errors <- renderValueBox({
    n <- if (!is.null(rv$logs_df) && "status" %in% names(rv$logs_df))
      sum(rv$logs_df$status >= 400, na.rm = TRUE) else 0
    valueBox(n, "Errores (4xx/5xx)", icon = icon("exclamation-triangle"), color = "red")
  })
  output$vbox_success <- renderValueBox({
    n <- if (!is.null(rv$logs_df) && "status" %in% names(rv$logs_df))
      sum(rv$logs_df$status == 200, na.rm = TRUE) else 0
    valueBox(n, "Éxitos (200)", icon = icon("check-circle"), color = "yellow")
  })

  # ── Dashboard Plots ────────────────────────────────────────────────────────
  output$plot_hourly <- renderPlot({
    req(rv$logs_df)
    plot_hourly_activity(rv$logs_df) + dark_theme()
  }, bg = "#1a1a1a")

  output$plot_http_codes <- renderPlot({
    req(rv$logs_df)
    plot_http_codes_pie(rv$logs_df) + dark_theme()
  }, bg = "#1a1a1a")

  output$plot_top_ips <- renderPlot({
    req(rv$logs_df)
    plot_top_ips(rv$logs_df) + dark_theme()
  }, bg = "#1a1a1a")

  output$plot_methods <- renderPlot({
    req(rv$logs_df)
    plot_http_methods(rv$logs_df) + dark_theme()
  }, bg = "#1a1a1a")

  output$plot_top_resources <- renderPlot({
    req(rv$logs_df)
    plot_top_resources(rv$logs_df) + dark_theme()
  }, bg = "#1a1a1a")

  # ── Batch Processing ────────────────────────────────────────────────────────
  observeEvent(input$btn_process_batch, {
    req(input$file_upload)
    rv$batch_messages <- character(0)

    withProgress(message = "Procesando logs...", value = 0, {
      log_msg <- function(msg) {
        rv$batch_messages <- c(rv$batch_messages,
                               paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", msg))
      }

      log_msg("Iniciando procesamiento batch...")
      setProgress(0.1, detail = "Leyendo archivo...")
      Sys.sleep(0.3)

      tryCatch({
        raw_path  <- input$file_upload$datapath
        orig_name <- input$file_upload$name
        log_msg(paste("Archivo recibido:", orig_name))

        dest_path <- file.path(DATA_DIR, orig_name)
        file.copy(raw_path, dest_path, overwrite = TRUE)
        log_msg(paste("Archivo copiado a volumen persistente:", dest_path))

        setProgress(0.3, detail = "Parseando logs...")
        df <- parse_log_file(dest_path)
        log_msg(paste("Registros parseados:", nrow(df)))

        setProgress(0.6, detail = "Procesando con Tidyverse...")
        df <- process_batch(df)
        log_msg("Transformaciones Tidyverse aplicadas.")

        setProgress(0.8, detail = "Generando salidas...")
        save_outputs(df, OUTPUT_DIR)
        log_msg(paste("CSV guardado:", file.path(OUTPUT_DIR, "logs_procesados.csv")))
        log_msg(paste("JSON guardado:", file.path(OUTPUT_DIR, "logs_procesados.json")))

        rv$logs_df <- df
        rv$stats   <- compute_stats(df)
        log_msg("¡Procesamiento completado exitosamente!")
        setProgress(1.0, detail = "Listo")

      }, error = function(e) {
        log_msg(paste("ERROR:", conditionMessage(e)))
      })
    })
  })

  observeEvent(input$btn_clear_batch, {
    rv$batch_messages <- character(0)
    rv$logs_df        <- NULL
    rv$stats          <- NULL
  })

  output$batch_log <- renderText({
    paste(rv$batch_messages, collapse = "\n")
  })

  # ── Streaming Processing ────────────────────────────────────────────────────
  stream_timer <- reactiveTimer(3000)   # poll every 3 s

  observeEvent(input$btn_start_stream, {
    req(input$stream_path)
    path <- trimws(input$stream_path)
    if (!file.exists(path)) {
      showNotification(paste("Archivo no encontrado:", path), type = "error")
      return()
    }
    rv$stream_active <- TRUE
    rv$stream_buffer <- readLines(path, warn = FALSE)
    showNotification("Monitoreo iniciado.", type = "message")
  })

  observeEvent(input$btn_stop_stream, {
    rv$stream_active <- FALSE
    showNotification("Monitoreo detenido.", type = "warning")
  })

  # Poll for new lines
  observe({
    stream_timer()
    req(rv$stream_active)
    path <- trimws(input$stream_path)
    if (!file.exists(path)) return()

    current_lines <- readLines(path, warn = FALSE)
    old_len       <- length(rv$stream_buffer)
    new_lines     <- current_lines[seq_along(current_lines) > old_len]

    if (length(new_lines) > 0) {
      rv$stream_buffer <- current_lines
      rv$stream_count  <- rv$stream_count + length(new_lines)

      new_df <- tryCatch(parse_lines(new_lines), error = function(e) NULL)
      if (!is.null(new_df)) {
        rv$stream_df <- if (is.null(rv$stream_df)) new_df else bind_rows(rv$stream_df, new_df)
        rv$logs_df   <- rv$stream_df
      }
    }
  })

  output$stream_status_ui <- renderUI({
    if (rv$stream_active) {
      tags$div(
        tags$span(class = "status-dot status-yellow stream-active"),
        tags$strong(style = "color:#ffaa00;", "MONITOREANDO"),
        tags$span(style = "color:#aaa; margin-left:15px;",
                  paste("Nuevos registros detectados:", rv$stream_count))
      )
    } else {
      tags$div(
        tags$span(class = "status-dot status-red"),
        tags$strong(style = "color:#ff3366;", "DETENIDO")
      )
    }
  })

  output$stream_last_lines <- renderText({
    buf <- rv$stream_buffer
    if (length(buf) == 0) return("Sin datos...")
    tail_lines <- tail(buf, 15)
    paste(tail_lines, collapse = "\n")
  })

  output$plot_stream_activity <- renderPlot({
    req(rv$stream_df)
    plot_hourly_activity(rv$stream_df) + dark_theme() +
      ggtitle("Actividad Streaming en Tiempo Real")
  }, bg = "#1a1a1a")

  output$stream_table <- DT::renderDataTable({
    req(rv$stream_df)
    rv$stream_df %>%
      count(status, method) %>%
      arrange(desc(n)) %>%
      datatable(options = list(pageLength = 10, dom = "tp"),
                style = "bootstrap", class = "table-dark")
  })

  # ── Results Tables ─────────────────────────────────────────────────────────
  output$results_table <- DT::renderDataTable({
    req(rv$logs_df)
    rv$logs_df %>%
      select(any_of(c("ip","datetime","method","resource","status","size","user_agent"))) %>%
      datatable(options = list(pageLength = 15, scrollX = TRUE),
                style = "bootstrap", class = "table-dark table-striped")
  })

  output$table_top_ips <- DT::renderDataTable({
    req(rv$logs_df, "ip" %in% names(rv$logs_df))
    rv$logs_df %>% count(ip, sort = TRUE) %>% head(10) %>%
      rename("Dirección IP" = ip, "Accesos" = n) %>%
      datatable(options = list(pageLength = 10, dom = "t"),
                style = "bootstrap", class = "table-dark")
  })

  output$table_top_resources <- DT::renderDataTable({
    req(rv$logs_df, "resource" %in% names(rv$logs_df))
    rv$logs_df %>% count(resource, sort = TRUE) %>% head(10) %>%
      rename("Recurso" = resource, "Solicitudes" = n) %>%
      datatable(options = list(pageLength = 10, dom = "t", scrollX = TRUE),
                style = "bootstrap", class = "table-dark")
  })

  output$table_browsers <- DT::renderDataTable({
    req(rv$logs_df, "browser" %in% names(rv$logs_df))
    rv$logs_df %>% count(browser, sort = TRUE) %>%
      rename("Navegador" = browser, "Detecciones" = n) %>%
      datatable(options = list(pageLength = 10, dom = "t"),
                style = "bootstrap", class = "table-dark")
  })

  # ── Downloads ───────────────────────────────────────────────────────────────
  output$dl_csv <- downloadHandler(
    filename = "logs_procesados.csv",
    content  = function(file) {
      src <- file.path(OUTPUT_DIR, "logs_procesados.csv")
      if (file.exists(src)) file.copy(src, file)
      else if (!is.null(rv$logs_df))
        readr::write_csv(rv$logs_df, file)
      else stop("No hay datos procesados aún.")
    }
  )

  output$dl_json <- downloadHandler(
    filename = "logs_procesados.json",
    content  = function(file) {
      src <- file.path(OUTPUT_DIR, "logs_procesados.json")
      if (file.exists(src)) file.copy(src, file)
      else if (!is.null(rv$logs_df))
        jsonlite::write_json(rv$logs_df, file, pretty = TRUE)
      else stop("No hay datos procesados aún.")
    }
  )

  output$download_info <- renderUI({
    if (is.null(rv$logs_df)) {
      tags$p(style = "color:#aaa;", "Sin datos disponibles. Procese un archivo primero.")
    } else {
      tags$div(
        tags$p(style = "color:#00ff88;",
               icon("check"), sprintf(" %s registros listos para exportar", format(nrow(rv$logs_df), big.mark=","))),
        tags$p(style = "color:#aaa;",
               icon("clock"), " Procesado: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
      )
    }
  })
}
