#' Daily hydrological data
#'
#' Downloading daily hydrological data from the danepubliczne.imgw.pl collection
#'
#' @param year vector of years (e.g., 1966:2000)
#' @param station name(s) or ID(s) of hydrological station(s).
#' Names should be given in CAPITAL LETTERS (partial matches are accepted);
#' IDs are 9-digit IMGW-PIB codes (e.g. `150140010`) given as numbers or strings.
#' Names and IDs can be mixed. A message is shown for stations that are not found.
#' @param allow_failure logical - whether to proceed or stop on failure. By default set to TRUE (i.e. don't stop on error). For debugging purposes change to FALSE
#' @param ... other parameters that may be passed to the 'shortening' function that shortens column names
#' @importFrom utils download.file unzip read.csv
#' @importFrom data.table fread data.table
#' @export
#' @returns data.frame with historical hydrological data for the daily time interval
#' @examples \donttest{
#'   daily = hydro_imgw_daily(year = 2000)
#' }
#'

hydro_imgw_daily = function(year,
                            station = NULL,
                            allow_failure = TRUE,
                            ...) {
  
  # nocov start
  if (allow_failure) {
    tryCatch(hydro_imgw_daily_bp(year,
                                 station,
                                 ...),
             error = function(e){
               message(paste("Problems with downloading data.",
                             "Run function with argument allow_failure = FALSE",
                             "to see more details"))})
  # nocov end
  } else {
    hydro_imgw_daily_bp(year,
                        station,
                        ...)
  }
}

#' @keywords internal
#' @noRd
hydro_imgw_daily_bp = function(year,
                               station,
                               ...) {
  translit = check_locale()
  base_url = "https://danepubliczne.imgw.pl/data/dane_pomiarowo_obserwacyjne/dane_hydrologiczne/"
  interval = "daily"
  interval_pl = "dobowe"
  
  # initiate empty objects:
  all_data = NULL
  codz_data = NULL
  zjaw_data = NULL
  stations_found = NULL
  
  temp = tempfile()
  test_url(link = paste0(base_url, interval_pl, "/"), output = temp)
  a = readLines(temp, warn = FALSE)
  
  catalogs = unlist(regmatches(a, gregexpr('<a href="([^"/?][^"]*)/">', a, perl = TRUE)))
  catalogs = gsub('<a href="|/">', "", catalogs)
  catalogs = catalogs[catalogs %in% as.character(year)]
  
  if (length(catalogs) == 0) {
    stop("Selected year(s) is/are not available in the database.", call. = FALSE)
  }
  meta = hydro_metadata_imgw(interval)
  
  for (i in seq_along(catalogs)) {
    catalog = catalogs[i]
    
    temp = tempfile()
    test_url(link = paste0(base_url, interval_pl, "/", catalog), output = temp)
    b = readLines(temp, warn = FALSE)
    
    all_links = regmatches(b, gregexpr('<a href="([^"]*)">([^<]*)</a>', b))
    fits = regmatches(all_links, gregexpr('<a href="[^"]*">', all_links))
    files_in_dir = as.character(na.omit(gsub('<a href="|">', "", fits)))
    
    ind = grep(files_in_dir, pattern = "zip")
    codz_files = grep(x = files_in_dir, pattern = "codz", value = TRUE)
    zjaw_files = grep(x = files_in_dir, pattern = "zjaw", value = TRUE)
    iterator = c(codz_files, zjaw_files)
    
    for (j in seq_along(iterator)) {
      
      # file pattern for codz:
      if (grepl(x = iterator[j], "codz")) {
        address = paste0(base_url, interval_pl, "/", catalog, "/", iterator[j])
        temp = tempfile()
        temp2 = tempfile()
        test_url(link = address, output = temp)
        unzip(zipfile = temp, exdir = temp2)
        file1 = paste(temp2, dir(temp2), sep = "/")[1]
        data1 = imgw_read(translit, file1)
        
        if (ncol(data1) == 9) {
          data1$flow = NA
          data1 = data1[, c(1:7, 10, 8:9)]
        }
        
        colnames(data1) = meta[[1]]$parameters
        codz_data = rbind(codz_data, data1)
      } # end of codz_
      
      
      # start of zjaw_ section:
      if (grepl(x = iterator[j], "zjaw")) {
        address = paste0(base_url, interval_pl, "/", catalog, "/", iterator[j])
        temp = tempfile()
        temp2 = tempfile()
        test_url(address, temp)
        unzip(zipfile = temp, exdir = temp2)
        file2 = paste(temp2, dir(temp2), sep = "/")[1]
        data2 = imgw_read(translit, file2)
        colnames(data2) = gsub(x = meta[[2]]$parameters, "^ZJ", "CO") # rename colnames starting with ^ZJ to be changed to ^CO:
        zjaw_data = rbind(zjaw_data, data2)
      }
      
    } #end of loop for (usually monthly) zip files in a given year
    
    all_data[[length(all_data) + 1]] = merge(data.table(codz_data), 
                                             data.table(zjaw_data),
                                             by = intersect(colnames(codz_data), colnames(zjaw_data)),
                                             all.x = TRUE)
    
    if (!is.null(station)) {
      year_data = all_data[[length(all_data)]]
      m = imgw_match_stations(year_data, station,
                              id_col = "PSKDSZS",
                              name_col = "PSNZWP",
                              type = "hydro")
      stations_found = if (is.null(stations_found)) m$found else stations_found | m$found
      all_data[[length(all_data)]] = year_data[m$rows]
    }
    
  } # end of loop for years (if more than 1 specified)
  imgw_report_missing_stations(stations_found)
  
  all_data = do.call(rbind, all_data)
  all_data[all_data == 9999] = NA            
  all_data[all_data == 99999.999] = NA            
  all_data[all_data == 99.9] = NA            
  all_data[all_data == 999] = NA
  
  all_data = merge(climate::imgw_hydro_stations, all_data,
                   by.x = "id",
                   by.y = "PSKDSZS",
                   all.y = TRUE)
  
  all_data = as.data.frame(all_data)
  all_data = all_data[do.call(order, all_data[grep(x = colnames(all_data), "PSNZWP|COROKH|COMSCH|CODZIEN")]), ]
  # fix dates and add as seperate column:
  yy_ind = grep(x = colnames(all_data), "COROKH")
  mm_ind = grep(x = colnames(all_data), "COMSCK")
  dd_ind = grep(x = colnames(all_data), "CODZIEN")
  data_df = all_data[, c(yy_ind, mm_ind, dd_ind)]
  data_df$yy = ifelse(data_df[, 2] >= 11, data_df[, 1] - 1, data_df[, 1])
  all_data$Data = as.Date(ISOdate(year = data_df$yy, month = data_df[, 2], day = data_df[, 3]))
  all_data = all_data[order(all_data$id, all_data$Data), ]
  #all_data = all_data[, c(1:3, ncol(all_data), 4:(ncol(all_data) - 1)), ]
  # zjaw parameters were renamed ZJ → CO earlier; mirror that in the label map
  meta_co = meta[[2]]
  meta_co$parameters = gsub("^ZJ", "CO", meta_co$parameters)
  meta = unique(data.table::rbindlist(list(rbindlist(meta), meta_co)))
  
  # add attributes
  for (cols in colnames(all_data)) {
    ind = which(cols == meta$parameters)
    if (length(ind) > 0) {
      attr(all_data[[cols]], "label") = meta$label[ind]
    }
  }
  all_data = imgw_rename_params_to_labels(all_data, meta)
  all_data = hydro_shortening_imgw(all_data, ...)
  
  return(all_data)
}