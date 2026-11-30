test_that("pangan_lead_lag menghasilkan output yang benar", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:29,
    Beras = 10000 + (0:29 * 100),
    Gula = 14000 + (0:29 * 50),
    Telur = 15000 - (0:29 * 20)
  )
  
  hasil <- pangan_lead_lag(
    data = data_uji,
    date_col = "Tanggal"
  )
  
  expect_false(is.null(hasil))
  expect_gt(length(hasil), 0)
})
