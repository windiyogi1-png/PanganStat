test_that("pangan_early_warning tidak memberi peringatan pada penurunan harga", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:9,
    Beras = c(100, 100, 100, 100, 100, 100, 100, 100, 100, 80)
  )
  
  hasil <- pangan_early_warning(
    data = data_uji,
    date_col = "Tanggal",
    commodities = "Beras",
    window = 7,
    min_history = 5
  )
  
  expect_equal(hasil$all_results$status[10], "Normal")
})