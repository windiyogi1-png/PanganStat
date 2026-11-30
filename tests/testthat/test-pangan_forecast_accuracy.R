test_that("pangan_forecast_accuracy menghasilkan output yang benar", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:29,
    Beras = 10000 + (0:29 * 100),
    Gula = 14000 + (0:29 * 50)
  )
  
  hasil <- pangan_forecast_accuracy(
    data = data_uji,
    date_col = "Tanggal",
    commodities = c("Beras", "Gula"),
    test_size = 7,
    method = "holt",
    plot = FALSE
  )
  
  expect_gt(length(hasil), 0)
  expect_false(is.null(hasil))
})
