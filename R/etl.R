process_cdc_data <- function(raw_data, date_col, value_col) {
  
  raw_data |>
    mutate(
      date = as.Date(.data[[date_col]]),
      cases = as.numeric(.data[[value_col]])
    ) |>
    filter(!is.na(date)) |>
    arrange(date)
}
