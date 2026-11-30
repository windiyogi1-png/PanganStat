
test_that("pangan_correlation menghasilkan output yang benar", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:9,
    Beras = c(100, 102, 104, 106, 108, 110, 112, 114, 116, 118),
    Gula = c(200, 204, 208, 212, 216, 220, 224, 228, 232, 236),
    Telur = c(150, 149, 148, 147, 146, 145, 144, 143, 142, 141)
  )
  
  hasil <- pangan_correlation(
    data_uji,
    date_col = "Tanggal"
  )
  
  expect_s3_class(hasil, "pangan_correlation")
  expect_named(
    hasil,
    c(
      "correlation_matrix",
      "p_value_matrix",
      "observation_matrix",
      "correlation_pairs",
      "commodity_summary",
      "method",
      "missing_data_method",
      "removed_commodities"
    )
  )
  
  expect_equal(dim(hasil$correlation_matrix), c(3, 3))
  expect_equal(nrow(hasil$correlation_pairs), 3)
  expect_equal(nrow(hasil$commodity_summary), 3)
  expect_equal(hasil$method, "pearson")
})
