process_cdc_data <- function(raw_data, date_col, value_col) {
  
  raw_data |>
    mutate(
      date = as.Date(.data[[date_col]]),
      cases = as.numeric(.data[[value_col]])
    ) |>
    filter(!is.na(date)) |>
    arrange(date)
}

process_nndss <- function(raw_data) {
  
  data <- as.data.frame(raw_data)
  
  if (nrow(data) == 0) {
    stop("No matching NNDSS records found.")
  }
  
  # Socrata may omit entirely empty fields
  for (column in c("m1", "m1_flag", "m3")) {
    if (!column %in% names(data)) {
      data[[column]] <- NA_character_
    }
  }
  
  data |>
    dplyr::transmute(
      disease = label,
      location = states,
      year = as.integer(year),
      week = as.integer(week),
      
      cases = as.numeric(m1),
      flag = m1_flag,
      cumulative_cases = as.numeric(m3),
      
      cases = dplyr::case_when(
        !is.na(cases) ~ cases,
        flag == "-" ~ 0,
        TRUE ~ NA_real_
      ),
      
      date = MMWRweek::MMWRweek2Date(
        MMWRyear = year,
        MMWRweek = week,
        MMWRday = 7
      )
    ) |>
    dplyr::arrange(date)
}
