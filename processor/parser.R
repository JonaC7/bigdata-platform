library(tidyverse)
library(lubridate)

# Combined Log Format pattern (Apache / Nginx)
# 192.168.1.1 - - [01/Jan/2024:10:00:00 +0000] "GET /index.html HTTP/1.1" 200 1234 "ref" "UA"
LOG_PATTERN <- paste0(
  '^(\\S+)',                                 # 1  IP
  '\\s+\\S+\\s+\\S+',                        # ident, authuser (ignored)
  '\\s+\\[([^\\]]+)\\]',                     # 2  datetime
  '\\s+"(\\S+)?\\s*([^"]*?)\\s*(?:HTTP/\\S+)?"',  # 3 method, 4 resource
  '\\s+(\\d{3})',                             # 5  status
  '\\s+(\\d+|-)',                             # 6  size
  '(?:\\s+"([^"]*)")?',                       # 7  referer (optional)
  '(?:\\s+"([^"]*)")?'                        # 8  user agent (optional)
)

# Parse a vector of raw log lines into a tibble
parse_lines <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) == 0) return(NULL)

  m <- str_match(lines, LOG_PATTERN)

  tibble(
    ip         = m[, 2],
    raw_dt     = m[, 3],
    method     = toupper(coalesce(m[, 4], "UNKNOWN")),
    resource   = coalesce(m[, 5], "-"),
    status     = as.integer(coalesce(m[, 6], "0")),
    size       = as.integer(na_if(coalesce(m[, 7], "0"), "-")),
    referer    = coalesce(m[, 8], "-"),
    user_agent = coalesce(m[, 9], "Unknown")
  ) %>%
    mutate(
      datetime = parse_date_time(raw_dt, orders = "d/b/Y:H:M:S z", quiet = TRUE),
      hour     = hour(datetime),
      date     = as_date(datetime),
      browser  = detect_browser(user_agent)
    ) %>%
    select(-raw_dt) %>%
    filter(!is.na(ip))
}

# Parse a log file from disk
parse_log_file <- function(path) {
  message("Leyendo archivo: ", path)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  message("Líneas leídas: ", length(lines))
  df <- parse_lines(lines)
  message("Registros parseados: ", if (is.null(df)) 0 else nrow(df))
  df
}

# Simple browser detection from User-Agent string
detect_browser <- function(ua) {
  case_when(
    str_detect(ua, regex("Edg|Edge",  ignore_case = TRUE)) ~ "Edge",
    str_detect(ua, regex("Chrome",    ignore_case = TRUE)) ~ "Chrome",
    str_detect(ua, regex("Firefox",   ignore_case = TRUE)) ~ "Firefox",
    str_detect(ua, regex("Safari",    ignore_case = TRUE)) ~ "Safari",
    str_detect(ua, regex("curl|wget|python|java|go-http", ignore_case = TRUE)) ~ "Bot/Script",
    TRUE ~ "Otros"
  )
}
