
test_that("label kekuatan hubungan konsisten", {
  expect_equal(
    .label_kekuatan_hubungan(c(0.20, 0.40, 0.673, 0.70, -0.80)),
    c("Lemah", "Sedang", "Sedang", "Kuat", "Kuat")
  )
})

test_that("nilai korelasi tidak valid tidak diberi label", {
  expect_equal(
    .label_kekuatan_hubungan(c(NA_real_, NaN, 1.2)),
    c(NA_character_, NA_character_, NA_character_)
  )
})
