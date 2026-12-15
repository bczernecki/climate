test_that("imgw_filter_stations selects by name, IMGW ID, WMO ID and mixed input", {
  df = data.frame(
    NSP = c(352160330, 352160330, 352200375, 250190390),
    POST = c("POZNAŃ", "POZNAŃ-ŁAWICA ", "WARSZAWA-OKĘCIE", "KRAKÓW-OBSERWATORIUM"),
    value = 1:4
  )

  # NULL keeps everything
  expect_identical(imgw_filter_stations(df, NULL, "NSP", "POST"), df)

  # names (partial match, as before)
  expect_equal(imgw_filter_stations(df, "POZNAŃ", "NSP", "POST")$value, 1:2)

  # 9-digit IMGW-PIB code as number and as string
  expect_equal(imgw_filter_stations(df, 352200375, "NSP", "POST")$value, 3)
  expect_equal(imgw_filter_stations(df, "352200375", "NSP", "POST")$value, 3)

  # WMO ID (12330 -> POZNAŃ-ŁAWICA)
  expect_equal(imgw_filter_stations(df, 12330, "NSP", "POST")$value, 1:2)

  # mixed vector (coerced to character by c())
  expect_equal(imgw_filter_stations(df, c("KRAKÓW", 352200375), "NSP", "POST")$value, 3:4)

  # ID column renamed to "id" (e.g. after merging coordinates)
  df_id = df
  names(df_id)[1] = "id"
  expect_equal(imgw_filter_stations(df_id, 352200375, c("NSP", "id"), "POST")$value, 3)
})

test_that("imgw_filter_stations reports missing stations", {
  df = data.frame(PSKDSZS = c(150140010, 150140020), PSNZWP = c("PORAJÓW", "RADOMIERZ"), v = 1:2)

  expect_message(
    res <- imgw_filter_stations(df, c(150140010, 999999999), "PSKDSZS", "PSNZWP", type = "hydro"),
    "999999999"
  )
  expect_equal(res$v, 1)

  expect_error(
    suppressMessages(imgw_filter_stations(df, 999999999, "PSKDSZS", "PSNZWP", type = "hydro")),
    "None of the selected station"
  )

  # WMO translation is not applied for hydro stations
  expect_error(suppressMessages(imgw_filter_stations(df, 12330, "PSKDSZS", "PSNZWP", type = "hydro")))
})

test_that("imgw_filter_stations keeps data.table class", {
  dt = data.table::data.table(NSP = c(352160330, 352200375), POST = c("POZNAŃ", "WARSZAWA"))
  res = imgw_filter_stations(dt, 352160330, "NSP", "POST")
  expect_true(data.table::is.data.table(res))
  expect_equal(nrow(res), 1)
})

test_that("match_imgw_wmoid_inds handles names and IDs", {
  expect_true(330 %in% match_imgw_wmoid_inds("POZNAŃ"))
  expect_equal(match_imgw_wmoid_inds(352160330), 330)
  expect_equal(match_imgw_wmoid_inds("12330"), 330)
  expect_setequal(match_imgw_wmoid_inds(c(12330, "WARSZAWA-OKĘCIE")), c(330, 375))
  expect_null(match_imgw_wmoid_inds(NULL))
})
