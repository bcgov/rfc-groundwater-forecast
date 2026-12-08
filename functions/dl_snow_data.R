download_snow <- function(station_id,
                          max_attempts = 5,
                          wait = 15) {

  for (i in seq_len(max_attempts)) {

    result <- tryCatch(
      get_aswe_databc(
        station_id = station_id,
        get_year = "All",
        parameter = "swe",
        timestep = "daily"
      ),
      error = function(e) e
    )

    if (!inherits(result, "error")) {
      return(result)
    }

    message(
      sprintf(
        "Snow download failed (%s) attempt %s/%s",
        station_id,
        i,
        max_attempts
      )
    )

    Sys.sleep(wait)
  }

  stop(
    sprintf(
      "Failed after %s attempts: %s",
      max_attempts,
      station_id
    )
  )
}


dl_snow_data <- function(pgown_well_info, data_location) {

  message("Starting snow data download...")

  station_list <- as.list(unique(pgown_well_info$snow_stn)) %>%
    map(discard, is.na) %>%
    compact()

  snow_data_raw <- lapply(station_list, function(stn) {
    download_snow(
      station_id = stn,
      max_attempts = 5,
      wait = 15
    )
    # get_aswe_databc(station_id = stn, get_year = "All", parameter = "swe",
    #                 timestep = "daily")
  }) %>%
    bind_rows() %>%
    mutate(date = date(date_utc)) %>%
    pad(by = "date", group = c("id")) %>%
    ungroup() %>%
    dplyr::rename(snow_stn = id,
                  Date = date,
                  SWE = value) %>%
    full_join(pgown_well_info, by = "snow_stn") %>%
    dplyr::select(Well, Date, SWE)

  save(snow_data_raw, file = paste0(data_location, "snow_data_raw.RData"))

  message("...snow data download done!")

  return(snow_data_raw)

}

