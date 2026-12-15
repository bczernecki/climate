#' Hydrological data from IMGW
#'
#' Downloading daily, and monthly hydrological data from the measurement stations
#' available in the danepubliczne.imgw.pl collection
#'
#' @param interval temporal resolution of the data ("daily" or "monthly")
#' @param year vector of years (e.g., 1966:2000)
#' @param value type of data (can be: state - "H" (default), flow - "Q", or
#' temperature - "T")
#' @param station name(s) or ID(s) of hydrological station(s).
#' Names should be given in CAPITAL LETTERS (partial matches are accepted);
#' IDs are 9-digit IMGW-PIB codes (e.g. `150140010`) given as numbers or strings.
#' Names and IDs can be mixed. A message is shown for stations that are not found.
#' @param ... other parameters that may be passed e.g. to the 'shortening'
#' function that shortens column names
#' @export
#' @return A data.frame with columns describing the hydrological parameters
#' (e.g. flow, water level) where each row represent a measurement,
#' depending on the interval, at a given hour, month or year.
#' IMGW parameter columns carry a `label` attribute with the original metadata label.
#' If `coords = TRUE` additional two columns with geographic coordinates are added.
#' @examples
#' \donttest{
#'   x = hydro_imgw("monthly", year = 1999)
#'   head(x)
#' }
hydro_imgw = function(interval,
                      year,
                      value = "H",
                      station = NULL,
                      ...) {

  if (interval == "daily") {
    # dobowe
    calosc = hydro_imgw_daily(
      year = year,
      station = station,
      ...
    )
  } else if (interval == "monthly") {
    # miesieczne
    calosc = hydro_imgw_monthly(
      year = year,
      station = station,
      ...
    )
  } else{
    stop("Wrong `interval` value. It should be either 'daily' or 'monthly'", call. = FALSE)
  }
  return(calosc)
}
