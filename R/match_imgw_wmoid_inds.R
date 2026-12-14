#' Match WMO station IDs for IMGW SYNOP
#' @param station vector of station names and/or IDs (IMGW-PIB 9-digit codes or
#'   WMO IDs) provided to meteo_imgw_ family of functions
#' @keywords internal
#' @noRd
match_imgw_wmoid_inds = function(station) {
    if (is.null(station)) {
        return(NULL)
    }
    station = trimws(as.character(station))
    is_id = grepl("^[0-9]+$", station)
    meta = climate::imgw_meteo_stations
    ids = NULL

    station_names = station[!is_id]
    if (length(station_names) > 0) {
        pattern_combined = paste(station_names, collapse = "|")
        ids_idx = grep(
            pattern = pattern_combined,
            x = meta$station,
            ignore.case = TRUE
        )
        ids = meta[ids_idx, "id2"]
    }

    if (any(is_id)) {
        codes = as.numeric(unlist(imgw_station_codes(station[is_id], type = "meteo")))
        ids = c(ids, meta$id2[!is.na(meta$id) & meta$id %in% codes])
    }
    ids = ids[!is.na(ids)]
    return(ids[nchar(ids) == 3])
}
