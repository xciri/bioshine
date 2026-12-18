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

#Query
query_nndss <- function(query) {
  req <- httr2::request(NNDSS_URL) |>
    httr2::req_url_query(`$query` = query) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3)
  
  if (nzchar(CDC_API_TOKEN)) {
    req <- req |> httr2::req_headers(`X-App-Token` = CDC_API_TOKEN)
  }
  
  response <- httr2::req_perform(req)
  httr2::resp_body_json(response, simplifyVector = TRUE)
}

#Fetch
fetch_nndss <- function(
    disease = "Pertussis",
    area = "US RESIDENTS",
    year = 2025
) {
  
  # Escape quotes in text filters
  disease <- gsub("'", "''", disease, fixed = TRUE)
  area <- gsub("'", "''", area, fixed = TRUE)
  year <- as.integer(year)
  
  stopifnot(length(year) == 1, !is.na(year))
  
  query <- sprintf(
    "SELECT states, year, week, label,
            m1, m1_flag, m3
     WHERE label = '%s'
       AND states = '%s'
       AND year = '%d'
     ORDER BY week ASC
     LIMIT 1000",
    disease, area, year
  )
  
  query_nndss(query)
}

#Metadata querying
fetch_nndss_diseases <- function(area = "US RESIDENTS") {
  area <- gsub("'", "''", area, fixed = TRUE)
  query <- sprintf(
    "SELECT DISTINCT label
     WHERE states = '%s' AND label IS NOT NULL
     ORDER BY label ASC
     LIMIT 1000",
    area
  )
  res <- query_nndss(query)
  sort(unique(res$label))
}
fetch_nndss_years <- function(disease, area = "US RESIDENTS") {
  disease <- gsub("'", "''", disease, fixed = TRUE)
  area <- gsub("'", "''", area, fixed = TRUE)
  query <- sprintf(
    "SELECT DISTINCT year
     WHERE label = '%s' AND states = '%s' AND year IS NOT NULL
     ORDER BY year DESC
     LIMIT 100",
    disease, area
  )
  res <- query_nndss(query)
  sort(unique(as.integer(res$year)), decreasing = TRUE)
}

