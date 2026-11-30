test_that("pangan_price_shock menghitung perubahan persentase dengan benar", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:2,
    Beras = c(100, 110, 121)
  )
  
  hasil <- pangan_price_shock(
    data = data_uji,
    date_col = "Tanggal",
    commodities = "Beras",
    method = "percentage",
    change_threshold = 9.99
  )
  
  semua <- hasil$all_results
  
  # Harga pertama tidak memiliki perubahan sebelumnya.
  expect_true(is.na(semua$perubahan_persen[1]))
  
  # Perubahan harga kedua dan ketiga masing-masing 10%.
  expect_equal(
    semua$perubahan_persen[2:3],
    c(10, 10),
    tolerance = 1e-8
  )
  
  # Observasi terakhir harus ikut dihitung.
  expect_true(semua$shock[3])
  
  # Kedua perubahan memenuhi ambang 9,99%.
  expect_equal(sum(semua$shock, na.rm = TRUE), 2)
})

test_that("pangan_price_shock tidak menghitung perubahan jika harga sebelumnya nol", {
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:2,
    Beras = c(0, 100, 110)
  )
  
  hasil <- pangan_price_shock(
    data = data_uji,
    date_col = "Tanggal",
    commodities = "Beras",
    method = "percentage",
    change_threshold = 9.99
  )
  
  semua <- hasil$all_results
  
  expect_true(is.na(semua$perubahan_persen[2]))
  expect_equal(semua$perubahan_persen[3], 10, tolerance = 1e-8)
})
