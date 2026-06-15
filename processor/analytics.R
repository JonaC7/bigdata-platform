library(tidyverse)

# ── Stats computation ────────────────────────────────────────────────────────

compute_stats <- function(df) {
  list(
    total_requests  = nrow(df),
    unique_ips      = n_distinct(df$ip),
    top_ips         = count(df, ip, sort = TRUE) %>% head(10),
    top_resources   = count(df, resource, sort = TRUE) %>% head(10),
    methods         = count(df, method, sort = TRUE),
    http_codes      = count(df, status, sort = TRUE),
    browsers        = count(df, browser, sort = TRUE),
    hourly_activity = if ("hour" %in% names(df)) count(df, hour, sort = FALSE) else tibble(hour=integer(), n=integer()),
    daily_activity  = if ("date" %in% names(df)) count(df, date, sort = FALSE) else tibble(date=as.Date(character()), n=integer())
  )
}

# ── ggplot2 Plots ────────────────────────────────────────────────────────────

ACCENT  <- "#00ff88"
ACCENT2 <- "#00aaff"
WARN    <- "#ffaa00"
DANGER  <- "#ff3366"

# Top 10 IPs bar chart
plot_top_ips <- function(df) {
  req_col(df, "ip")
  top <- count(df, ip, sort = TRUE) %>% head(10) %>%
    mutate(ip = fct_reorder(ip, n))

  ggplot(top, aes(x = ip, y = n)) +
    geom_col(fill = ACCENT, alpha = 0.85, width = 0.7) +
    geom_text(aes(label = n), hjust = -0.15, color = "#ffffff", size = 3.2) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Top 10 IPs por Accesos", x = NULL, y = "Número de Accesos")
}

# Top resources bar chart
plot_top_resources <- function(df) {
  req_col(df, "resource")
  top <- count(df, resource, sort = TRUE) %>% head(10) %>%
    mutate(resource = str_trunc(resource, 50),
           resource = fct_reorder(resource, n))

  ggplot(top, aes(x = resource, y = n)) +
    geom_col(fill = ACCENT2, alpha = 0.85, width = 0.7) +
    geom_text(aes(label = n), hjust = -0.15, color = "#ffffff", size = 3.2) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Top 10 Recursos Solicitados", x = NULL, y = "Solicitudes")
}

# HTTP methods bar chart
plot_http_methods <- function(df) {
  req_col(df, "method")
  d <- count(df, method, sort = TRUE)

  ggplot(d, aes(x = reorder(method, n), y = n, fill = method)) +
    geom_col(width = 0.6, alpha = 0.9) +
    geom_text(aes(label = n), vjust = -0.5, color = "#ffffff", size = 3.5) +
    scale_fill_manual(values = c(GET    = ACCENT,
                                  POST   = ACCENT2,
                                  PUT    = WARN,
                                  DELETE = DANGER,
                                  HEAD   = "#cc88ff",
                                  OTHER  = "#888888"),
                       na.value = "#888888") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Métodos HTTP", x = NULL, y = "Cantidad") +
    theme(legend.position = "none")
}

# HTTP codes pie chart
plot_http_codes_pie <- function(df) {
  req_col(df, "status")
  d <- df %>%
    mutate(category = case_when(
      status >= 500 ~ "5xx Error",
      status >= 400 ~ "4xx Error",
      status >= 300 ~ "3xx Redirect",
      status >= 200 ~ "2xx OK",
      TRUE          ~ "Otro"
    )) %>%
    count(category)

  PALETTE <- c("2xx OK"      = ACCENT,
               "3xx Redirect"= WARN,
               "4xx Error"   = DANGER,
               "5xx Error"   = "#ff6600",
               "Otro"        = "#888888")

  ggplot(d, aes(x = "", y = n, fill = category)) +
    geom_col(width = 1, color = "#0d0d0d", size = 0.5) +
    coord_polar("y") +
    scale_fill_manual(values = PALETTE, na.value = "#555555") +
    labs(title = "Códigos HTTP", fill = "Categoría") +
    theme_void(base_family = "mono") +
    theme(
      plot.background  = element_rect(fill = "#1a1a1a", color = NA),
      legend.text      = element_text(color = "#cccccc"),
      legend.title     = element_text(color = "#00ff88"),
      plot.title       = element_text(color = "#00ff88", size = 13, face = "bold",
                                      hjust = 0.5, family = "mono")
    )
}

# Hourly activity line chart
plot_hourly_activity <- function(df) {
  if (!"hour" %in% names(df)) {
    return(ggplot() + labs(title = "Sin datos de hora"))
  }
  d <- count(df, hour) %>%
    complete(hour = 0:23, fill = list(n = 0))

  ggplot(d, aes(x = hour, y = n)) +
    geom_area(fill = ACCENT, alpha = 0.18) +
    geom_line(color = ACCENT, linewidth = 1.1) +
    geom_point(color = ACCENT, size = 2.5) +
    scale_x_continuous(breaks = seq(0, 23, 4), labels = sprintf("%02d:00", seq(0, 23, 4))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(title = "Actividad por Hora", x = "Hora", y = "Solicitudes")
}

# Browsers bar chart
plot_browsers <- function(df) {
  req_col(df, "browser")
  d <- count(df, browser, sort = TRUE)

  ggplot(d, aes(x = reorder(browser, n), y = n, fill = browser)) +
    geom_col(width = 0.6, alpha = 0.9) +
    geom_text(aes(label = n), hjust = -0.15, color = "#ffffff", size = 3.2) +
    coord_flip() +
    scale_fill_manual(values = c(Chrome     = ACCENT2,
                                  Firefox    = WARN,
                                  Safari     = ACCENT,
                                  Edge       = "#cc88ff",
                                  "Bot/Script"= DANGER,
                                  Otros      = "#888888"),
                       na.value = "#888888") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Navegadores Detectados", x = NULL, y = "Detecciones") +
    theme(legend.position = "none")
}

# ── Helper ───────────────────────────────────────────────────────────────────
req_col <- function(df, col) {
  if (!col %in% names(df)) stop(paste("Columna requerida faltante:", col))
}
