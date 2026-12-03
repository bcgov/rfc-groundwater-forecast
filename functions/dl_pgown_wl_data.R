download_pgown <- function(url, max_attempts = 5, wait = 10) {

  for (i in seq_len(max_attempts)) {

    result <- tryCatch(
      read.csv(url),
      error = function(e) e
    )

    if (!inherits(result, "error")) {
      return(result)
    }

    message(
      sprintf(
        "Download failed (%s) attempt %s/%s",
        basename(url), i, max_attempts
      )
    )

    Sys.sleep(wait)
  }

  stop(sprintf(
    "Failed after %s attempts: %s",
    max_attempts,
    url
  ))
}

dl_pgown_wl_data <- function(pgown_well_info, data_location) {

  message("Starting PGOWN data download...")

  url <- "https://www.env.gov.bc.ca/wsd/data_searches/obswell/map/data/"

  well_list <- as.list(unique(pgown_well_info$Well))

  #### Download groundwater level data ####
  pgown_data <- lapply(well_list, function(wellname) {
    welltype <- "data"  # or "recent" (one year); "average" (daily, date format is different)
    # read.csv(paste0(url, wellname, "-", welltype, ".csv"))
    download_pgown(
      paste0(url, wellname, "-", welltype, ".csv"),
      max_attempts = 5,
      wait = 15
    )
  }) %>%
    bind_rows() %>%
    mutate(Date = as.Date(Time)) %>%
    dplyr::rename(Well = myLocation) %>%
    full_join(pgown_well_info, by = join_by(Well)) %>%
    mutate(Date = as.Date(Time)) %>%
    group_by(Well, Date, Snow_influenced) %>%
    summarise(groundwater = mean(Value, na.rm = TRUE),
              groundwater_min = max(Value, na.rm = TRUE),
              .groups = "keep") %>%
    ungroup()

  save(pgown_data, file = paste0(data_location, "pgown_data.RData"))

  message("...PGOWN data download done!")

  return(pgown_data)

}
