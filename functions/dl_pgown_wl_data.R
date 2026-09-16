dl_pgown_wl_data <- function(pgown_well_info, data_location) {

  message("Starting PGOWN data download...")

  url <- "https://www.env.gov.bc.ca/wsd/data_searches/obswell/map/data/"

  well_list <- as.list(unique(pgown_well_info$Well))

  #### Download groundwater level data ####
  pgown_data <- lapply(well_list, function(wellname) {
    welltype <- "data"  # or "recent" (one year); "average" (daily, date format is different)
    read.csv(paste0(url, wellname, "-", welltype, ".csv"))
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
