context("meteo_imgw")
y =  2018

test_that("meteo_imgw works!", {
  
  if (!curl::has_internet()) {
    message("No internet connection! \n")
    return(invisible(NULL))
  } else {
    x = meteo_imgw("hourly", "synop", year = y)
    x = meteo_imgw("hourly", "climate", year = y)
    expect_message(meteo_imgw("hourly", "precip", year = y))
    x = meteo_imgw("daily", "synop", year = y)
    x = meteo_imgw("daily", "climate", year = y)
    x = meteo_imgw("daily", "precip", year = y)
    x = meteo_imgw("monthly", "synop", year = y)
    x = meteo_imgw("monthly", "climate", year = y)
    x = meteo_imgw("monthly", "precip", year = y)
    x = meteo_imgw("monthly", "synop", year = y, status = TRUE)
    x = meteo_imgw("monthly", "synop", year = y, coords = TRUE)
    x = meteo_imgw("monthly", "synop", year = y)
    x = meteo_imgw("monthly", "synop", year = y, coords = TRUE)
    expect_message(suppressWarnings(meteo_imgw_daily(rank = "synop", year = 2001, station = "blabla")))
    leszno = meteo_imgw(interval = "monthly", rank = "synop", year = 2020:2021, station = "LESZNO")
    testthat::expect_equal(nrow(leszno), 24)
    # selection by IMGW-PIB code and WMO ID gives the same station:
    by_code = meteo_imgw(interval = "monthly", rank = "synop", year = 2021, station = 352160330)
    by_wmo = meteo_imgw(interval = "monthly", rank = "synop", year = 2021, station = 12330)
    testthat::expect_equal(nrow(by_code), 12)
    testthat::expect_equal(by_code, by_wmo)
  }
})
