library(jsonlite)
library(dplyr)
library(purrr)
library(stringr)
library(tidyr)
library(tibble)

parse_json <- function(json_txt) {
  traces <- jsonlite::fromJSON(json_txt, simplifyVector = FALSE)

  library(dplyr)
  library(stringr)
  library(purrr)
  library(tidyr)
  library(tibble)

  `%||%` <- function(x, y) if (is.null(x)) y else x

  df <- purrr::imap_dfr(traces, function(tr, trace_i) {
    n <- length(tr$x)

    tibble(
      trace_index = trace_i,
      trace_name = tr$name %||% NA_character_,
      type = tr$type %||% NA_character_,
      x = suppressWarnings(as.integer(unlist(tr$x))),
      y = suppressWarnings(as.numeric(unlist(tr$y))),
      hover_text = {
        tx <- tr$text
        if (is.null(tx)) {
          rep(NA_character_, n)
        } else if (length(tx) == 1) {
          rep(as.character(tx), n)
        } else {
          as.character(unlist(tx))
        }
      }
    )
  }) |>
    mutate(
      # turn </br> into \n and trim outer whitespace, but DO NOT squish away newlines
      hover_text = str_replace_all(hover_text, "</?br\\s*/?>", "\n"),
      hover_text = str_replace_all(hover_text, "\r\n?", "\n"),
      hover_text = str_replace_all(hover_text, "\n{2,}", "\n"),
      hover_text = str_trim(hover_text)
    ) |>
    # split into lines, then pick by position
    mutate(lines = str_split(hover_text, "\n")) |>
    mutate(
      organism = map_chr(lines, ~ .x[1] %||% NA_character_),
      month_yr = map_chr(lines, ~ .x[2] %||% NA_character_),
      state = map_chr(lines, ~ .x[3] %||% NA_character_),
      mechanism = map_chr(lines, ~ .x[4] %||% NA_character_),
      n = map_int(
        lines,
        ~ as.integer(str_extract(.x[length(.x)] %||% "", "\\d+"))
      )
    ) |>
    select(-lines)

  df
}

jsons <- list.files(pattern = "*.json")

all_states <- lapply(jsons, function(json_file) {
  json_txt <- readLines(json_file)
  df <- parse_json(json_txt)
}) |>
  bind_rows()


all_states |>
  select(x, y, month_yr, state, mechanism, n) |>
  readr::write_csv("cpe-annual-data.csv")
