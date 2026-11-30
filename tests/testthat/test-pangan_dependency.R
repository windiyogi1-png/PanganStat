test_that("pangan_dependency menghasilkan output yang benar", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:9,
    Beras = c(100, 102, 104, 106, 108, 110, 112, 114, 116, 118),
    Gula = c(200, 204, 208, 212, 216, 220, 224, 228, 232, 236),
    Telur = c(150, 149, 148, 147, 146, 145, 144, 143, 142, 141)
  )
  
  hasil <- pangan_dependency(
    data_uji,
    date_col = "Tanggal"
  )
  
  expect_s3_class(hasil, "pangan_dependency")
  expect_true(is.list(hasil))
  expect_true("correlation_matrix" %in% names(hasil))
  expect_true("dependency_pairs" %in% names(hasil))
  expect_equal(dim(hasil$correlation_matrix), c(3, 3))
})
