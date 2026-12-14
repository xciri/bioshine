fetch_cdc_data <- function(dataset_id, limit = 50000) {
  
  url <- paste0(
    CDC_BASE_URL, "/",
    dataset_id, ".json"
  )
  
  req <- request(url) |>
    req_url_query(`$limit` = limit) |>
    req_timeout(30) |>
    req_retry(max_tries = 3)
  
  if (nzchar(CDC_API_TOKEN)) {
    req <- req |>
      req_headers(`X-App-Token` = CDC_API_TOKEN)
  }
  
  req |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)
}