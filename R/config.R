CDC_API_TOKEN <- Sys.getenv("CDC_API_TOKEN")


REFRESH_INTERVAL <- 15 * 60 * 1000

DATASETS <- yaml::read_yaml("config/datasets.yml")
CDC_BASE_URL <- DATASETS$nndss$base_url
NNDSS_URL <- paste0(CDC_BASE_URL, "/", DATASETS*nndss*dataset_id, ".json")