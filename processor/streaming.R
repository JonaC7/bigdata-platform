library(tidyverse)

# Tail-based streaming monitor.
# Returns new lines appended since `last_size` bytes.
read_new_lines <- function(path, last_size = 0L) {
  if (!file.exists(path)) return(list(lines = character(0), new_size = last_size))

  con      <- file(path, open = "rb")
  on.exit(close(con))
  seek(con, last_size)
  raw_data <- readBin(con, "raw", n = 4e6)   # read up to 4 MB of new data
  new_size <- last_size + length(raw_data)

  if (length(raw_data) == 0) return(list(lines = character(0), new_size = last_size))

  text  <- rawToChar(raw_data)
  lines <- strsplit(text, "\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]

  list(lines = lines, new_size = new_size)
}

# Process a stream chunk and append to cumulative data frame
update_stream_df <- function(existing_df, new_lines) {
  if (length(new_lines) == 0) return(existing_df)

  new_df <- tryCatch(parse_lines(new_lines), error = function(e) {
    message("Stream parse error: ", conditionMessage(e))
    NULL
  })

  if (is.null(new_df) || nrow(new_df) == 0) return(existing_df)

  if (is.null(existing_df)) new_df
  else dplyr::bind_rows(existing_df, new_df)
}
