test_that("pangan_forecast menghasilkan output yang benar", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:29,
    Beras = 10000 + (0:29 * 100),
    Gula = 14000 + (0:29 * 50)
  )
  
  hasil <- pangan_forecast(
    data_uji,
    date_col = "Tanggal"
  )
  
  expect_s3_class(hasil, "pangan_forecast")
  expect_true(is.list(hasil))
  expect_gt(length(hasil), 0)
})
