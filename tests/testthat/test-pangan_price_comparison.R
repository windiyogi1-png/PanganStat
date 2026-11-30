test_that("pangan_price_comparison menghasilkan ringkasan harga", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:4,
    Beras = c(10000, 10100, 10200, 10300, 10400),
    Gula = c(14000, 14100, 14200, 14300, 14400)
  )
  
  hasil <- pangan_price_comparison(
    data_uji,
    date_col = "Tanggal"
  )
  
  expect_true(is.data.frame(hasil))
  expect_equal(nrow(hasil), 2)
  expect_true(
    all(c("commodity", "mean_price") %in% names(hasil))
  )
})
