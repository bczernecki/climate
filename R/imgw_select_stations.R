#' Translate user-provided IMGW station IDs into IMGW station codes
#'
#' Station IDs can be given as numbers or as strings made only of digits.
#' Every ID is kept as it is (e.g. 9-digit IMGW-PIB codes such as `352160330`).
#' For meteorological stations, 5-digit WMO IDs from the Polish block (`12xxx`,
#' e.g. `12330`) are also translated into IMGW-PIB codes using the built-in
#' `imgw_meteo_stations` dataset.
#'
#' @param ids character vector of numeric-like station IDs
#' @param type either `"meteo"` or `"hydro"`
#' @return list (one element per ID) of character vectors with candidate codes
#' @keywords internal
#' @noRd

imgw_station_codes = function(ids, type = c("meteo", "hydro")) {
  type = match.arg(type)
  meta = climate::imgw_meteo_stations
  meta = meta[!is.na(meta$id) & !is.na(meta$id2), ]
  lapply(ids, function(x) {
    codes = x
    if (type == "meteo" && grepl("^12[0-9]{3}$", x)) {
      wmo_suffix = as.integer(substr(x, 3, 5))
      codes = c(codes, format(meta$id[meta$id2 == wmo_suffix & nchar(meta$id2) <= 3], scientific = FALSE, trim = TRUE))
    }
    unique(codes)
  })
}


#' Find rows matching selected IMGW stations
#'
#' @param data data.frame or data.table with IMGW data
#' @param station vector of station names and/or IDs (numeric or character)
#' @param id_col candidate names of the column with station codes; the first one present is used
#' @param name_col candidate names of the column with station names; the first one present is used
#' @param type either `"meteo"` or `"hydro"`
#' @return list with `rows` (integer row indices) and `found` (logical vector named by `station`)
#' @keywords internal
#' @noRd

imgw_match_stations = function(data, station, id_col, name_col, type = c("meteo", "hydro")) {
  type = match.arg(type)
  station = trimws(as.character(station))
  station = unique(station[!is.na(station) & nzchar(station)])
  is_id = grepl("^[0-9]+$", station)

  id_col = intersect(id_col, colnames(data))[1]
  name_col = intersect(name_col, colnames(data))[1]
  data_ids = if (!is.na(id_col)) data[[id_col]] else character(0)
  if (!is.numeric(data_ids)) {
    data_ids = trimws(as.character(data_ids))
  }
  data_names = if (!is.na(name_col)) trimws(data[[name_col]]) else character(0)

  codes = imgw_station_codes(station[is_id], type = type)
  id_hits = lapply(codes, function(x) {
    if (is.numeric(data_ids)) {
      x = as.numeric(x)
    }
    which(data_ids %in% x)
  })
  name_hits = lapply(station[!is_id], function(x) grep(pattern = x, x = data_names, ignore.case = TRUE))

  hits = vector("list", length(station))
  hits[is_id] = id_hits
  hits[!is_id] = name_hits
  found = vapply(hits, length, integer(1)) > 0
  names(found) = station

  list(rows = sort(unique(unlist(hits))), found = found)
}


#' Inform about IMGW stations that were not found
#'
#' Prints a message for every station that was not found in the downloaded data
#' and stops if none of them was found.
#'
#' @param found named logical vector as returned by `imgw_match_stations()`
#' @keywords internal
#' @noRd

imgw_report_missing_stations = function(found) {
  if (length(found) == 0 || all(found)) {
    return(invisible(NULL))
  }
  missing = paste(names(found)[!found], collapse = ", ")
  if (!any(found)) {
    msg = paste0("None of the selected station(s) is available in the database for the selected period: ", missing)
    message(msg)
    stop(msg, call. = FALSE)
  }
  message("Selected station(s) not available in the database for the selected period: ", missing)
  invisible(NULL)
}


#' Subset IMGW data to selected stations
#'
#' Stations can be selected by name (as used by IMGW-PIB, e.g. `"POZNAŃ"`; partial
#' matches are accepted) or by ID: 9-digit IMGW-PIB code (e.g. `352160330`) or,
#' for meteorological stations, 5-digit WMO ID (e.g. `12330`).
#'
#' @inheritParams imgw_match_stations
#' @return `data` limited to the rows of selected stations
#' @keywords internal
#' @noRd

imgw_filter_stations = function(data, station, id_col, name_col, type = c("meteo", "hydro")) {
  if (is.null(station)) {
    return(data)
  }
  m = imgw_match_stations(data, station, id_col = id_col, name_col = name_col, type = type)
  imgw_report_missing_stations(m$found)
  if (data.table::is.data.table(data)) {
    data[m$rows]
  } else {
    data[m$rows, , drop = FALSE]
  }
}
