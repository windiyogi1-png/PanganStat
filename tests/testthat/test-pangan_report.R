
test_that("pangan_report menghasilkan output yang benar", {
  
  # Membuat data uji
  data_uji <- data.frame(
    Tanggal = as.Date("2024-01-01") + 0:29,
    Beras = 10000 + (0:29 * 100),
    Gula = 14000 + (0:29 * 50),
    Telur = 15000 - (0:29 * 20)
  )
  
  # Menjalankan sembilan fungsi analisis
  hasil_perbandingan <- pangan_price_comparison(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_korelasi <- pangan_correlation(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_ketergantungan <- pangan_dependency(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_lead_lag <- pangan_lead_lag(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_jaringan <- pangan_network(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_shock <- pangan_price_shock(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_peringatan <- pangan_early_warning(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_peramalan <- pangan_forecast(
    data_uji, date_col = "Tanggal"
  )
  
  hasil_akurasi <- pangan_forecast_accuracy(
    data = data_uji,
    date_col = "Tanggal",
    commodities = c("Beras", "Gula", "Telur"),
    test_size = 7,
    method = "holt",
    plot = FALSE
  )
  
  # Menggabungkan hasil analisis ke dalam laporan
  hasil <- pangan_report(
    data = data_uji,
    date_col = "Tanggal",
    comparison_result = hasil_perbandingan,
    correlation_result = hasil_korelasi,
    dependency_result = hasil_ketergantungan,
    lead_lag_result = hasil_lead_lag,
    network_result = hasil_jaringan,
    shock_result = hasil_shock,
    warning_result = hasil_peringatan,
    forecast_result = hasil_peramalan,
    accuracy_result = hasil_akurasi
  )
  
  # Memeriksa hasil laporan
  expect_false(is.null(hasil))
  expect_true(is.list(hasil))
  expect_true(is.list(hasil$hasil_analisis))
  
  # Memastikan sembilan hasil analisis masuk ke laporan
  nama_analisis <- c(
    "perbandingan_harga",
    "korelasi",
    "ketergantungan",
    "lead_lag",
    "jaringan_komoditas",
    "price_shock",
    "peringatan_dini",
    "peramalan",
    "akurasi_peramalan"
  )
  
  expect_true(
    all(nama_analisis %in% names(hasil$hasil_analisis))
  )
  
  # Memastikan setiap hasil analisis tidak kosong
  for (nama in nama_analisis) {
    expect_false(is.null(hasil$hasil_analisis[[nama]]))
  }
})
