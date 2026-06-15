library(tidyverse)
library(jsonlite)

# Apply Tidyverse transformations after initial parse
process_batch <- function(df) {
  df %>%
    # Remove completely empty rows
    filter(!is.na(ip), ip != "-") %>%

    # Normalise resource paths (strip query strings for grouping)
    mutate(
      resource_clean = str_replace(resource, "\\?.*$", ""),
      resource_clean = if_else(nchar(resource_clean) > 80,
                               paste0(substr(resource_clean, 1, 77), "..."),
                               resource_clean)
    ) %>%

    # Tag status category
    mutate(
      status_group = case_when(
        status >= 500 ~ "5xx Server Error",
        status >= 400 ~ "4xx Client Error",
        status >= 300 ~ "3xx Redirect",
        status >= 200 ~ "2xx Success",
        TRUE          ~ "Other"
      )
    ) %>%

    # Ensure numeric columns are clean
    mutate(
      size   = replace_na(size, 0L),
      status = replace_na(status, 0L)
    ) %>%

    # Sort chronologically
    arrange(datetime)
}

# Persist results to PVC-backed output directory
save_outputs <- function(df, output_dir) {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

  csv_path  <- file.path(output_dir, "logs_procesados.csv")
  json_path <- file.path(output_dir, "logs_procesados.json")

  # CSV
  readr::write_csv(df, csv_path)
  message("CSV escrito: ", csv_path, " (", file.info(csv_path)$size, " bytes)")

  # JSON
  jsonlite::write_json(df, json_path, pretty = TRUE, auto_unbox = TRUE)
  message("JSON escrito: ", json_path, " (", file.info(json_path)$size, " bytes)")

  invisible(list(csv = csv_path, json = json_path))
}
