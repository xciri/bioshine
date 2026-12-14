CDC_API_TOKEN <- Sys.getenv("CDC_API_TOKEN")

CDC_BASE_URL <- "https://data.cdc.gov/resource"

REFRESH_INTERVAL <- 15 * 60 * 1000

DATASETS <- yaml::read_yaml("config/datasets.yml")