# Tes regresi: setiap tes memeriksa nilai yang dapat dihitung manual.

tgl <- function(n, mulai = "2024-01-01") as.Date(mulai) + seq_len(n) - 1

# ---------------- tanggal ----------------

test_that(".baca_tanggal menerima ISO dan menolak format ambigu", {
  expect_equal(PanganStat:::.baca_tanggal(c("2024-01-05", "2024-02-06")),
               as.Date(c("2024-01-05", "2024-02-06")))
  expect_error(PanganStat:::.baca_tanggal("01/02/2024"), "tidak dikenali")
  expect_equal(PanganStat:::.baca_tanggal("01/02/2024", format = "%d/%m/%Y"),
               as.Date("2024-02-01"))
})

test_that("fungsi analisis menolak tanggal teks non-ISO, tidak membacanya salah", {
  d <- data.frame(Tanggal = sprintf("%02d/01/2024", 1:6), A = c(10, 11, 12, 13, 14, 15))
  expect_error(pangan_price_comparison(d, date_col = "Tanggal"), "Format tanggal")
  expect_error(pangan_forecast(d, date_col = "Tanggal"), "Format tanggal")
})

test_that("pesan galat tanggal tidak menyuruh memakai argumen yang tidak ada", {
  pesan <- tryCatch(PanganStat:::.baca_tanggal("01/02/2024"), error = conditionMessage)
  expect_false(grepl("argumen format", pesan))
  expect_true(grepl("as.Date", pesan))
})

test_that("tipe POSIXct (seperti data PIHPS) terbaca benar", {
  d <- data.frame(Tanggal = as.POSIXct(tgl(10)), A = 100 + 0:9)
  hasil <- pangan_price_comparison(d, date_col = "Tanggal")
  expect_equal(unname(attr(hasil, "periode")), c("2024-01-01", "2024-01-10"))
})

# ---------------- angka ----------------

test_that(".ke_numerik mengenali format Indonesia dan penanda kosong", {
  f <- PanganStat:::.ke_numerik
  expect_equal(f(c("12.500", "1.250.000")), c(12500, 1250000))
  expect_equal(f("12,5"), 12.5)
  expect_equal(f(factor(c("12000", "13000"))), c(12000, 13000))
  expect_warning(h <- f(c("-", "", "100")), NA)
  expect_equal(h, c(NA, NA, 100))
  expect_warning(f(c("abc", "100")), "gagal dikonversi")
})

test_that("statistik dihitung benar dari angka teks berformat Indonesia", {
  d <- data.frame(Tanggal = tgl(4), A = c("12.000", "13.000", "14.000", "15.000"))
  h <- pangan_price_comparison(d, date_col = "Tanggal")
  expect_equal(h$mean_price, 13500)
  expect_equal(h$change_percent, 25)
})

test_that("pangan_report dan pangan_price_comparison konsisten untuk kolom factor", {
  d <- data.frame(Tanggal = tgl(5), A = factor(c("12000", "13000", "12500", "14000", "13500")))
  invisible(utils::capture.output(lap <- pangan_report(d, date_col = "Tanggal")))
  expect_equal(pangan_price_comparison(d, date_col = "Tanggal")$mean_price, 13000)
  expect_equal(lap$ringkasan_harga$rata_rata, 13000)
})

# ---------------- peramalan ----------------

test_that("Holt pada seri linear meneruskan tren secara tepat", {
  d <- data.frame(Tanggal = tgl(10), A = 100 + 5 * (0:9))
  expect_equal(pangan_forecast(d, date_col = "Tanggal", h = 3)$forecasts$ramalan_harga,
               c(150, 155, 160))
})

test_that("SES cocok dengan perhitungan manual", {
  x <- c(10, 12, 11, 13, 12); a <- 0.4; lv <- x[1]
  for (i in 2:5) lv <- a * x[i] + (1 - a) * lv
  d <- data.frame(Tanggal = tgl(5), A = x)
  expect_equal(pangan_forecast(d, date_col = "Tanggal", h = 2, method = "ses",
                               alpha = a)$forecasts$ramalan_harga, rep(lv, 2))
})

test_that("pangan_forecast dan pangan_forecast_accuracy memakai perhitungan yang sama", {
  set.seed(10)
  d <- data.frame(Tanggal = tgl(25), A = 1000 + cumsum(rnorm(25, 5, 10)))
  for (m in c("ses", "holt")) {
    ramalan <- pangan_forecast(d[1:18, ], date_col = "Tanggal", h = 7, method = m,
                               alpha = 0.5, beta = 0.2)$forecasts$ramalan_harga
    akurasi <- pangan_forecast_accuracy(d, date_col = "Tanggal", test_size = 7,
                                        method = m, alpha = 0.5, beta = 0.2)
    expect_equal(akurasi$predictions$prediksi, ramalan)
  }
})

test_that("beta = 0 diterima, dan ramalan dibatasi nol di kedua fungsi", {
  d <- data.frame(Tanggal = tgl(30), A = 10000 + (0:29) * 100)
  expect_error(pangan_forecast(d, date_col = "Tanggal", beta = 0), NA)
  expect_error(pangan_forecast_accuracy(d, date_col = "Tanggal", beta = 0), NA)

  turun <- c(seq(150, 10, length.out = 15), rep(5, 7))
  dn <- data.frame(Tanggal = tgl(22), A = turun)
  f <- pangan_forecast(dn[1:15, ], date_col = "Tanggal", h = 7, alpha = 0.8, beta = 0.8)$forecasts$ramalan_harga
  a <- pangan_forecast_accuracy(dn, date_col = "Tanggal", test_size = 7, alpha = 0.8, beta = 0.8)$predictions$prediksi
  expect_true(all(f >= 0))
  expect_equal(a, f)
})

test_that("tanggal ramalan bulanan akhir bulan benar", {
  d <- data.frame(
    Tanggal = as.Date(c("2023-09-30", "2023-10-31", "2023-11-30", "2023-12-31", "2024-01-31")),
    A = c(10, 11, 12, 13, 14))
  tg <- pangan_forecast(d, date_col = "Tanggal", h = 2, frequency = "monthly")$forecasts$tanggal
  expect_equal(tg, as.Date(c("2024-02-29", "2024-03-31")))
})

test_that("tanggal ramalan data hari kerja melompati akhir pekan", {
  hk <- seq(as.Date("2024-01-01"), by = "day", length.out = 14)
  hk <- hk[!format(hk, "%u") %in% c("6", "7")]          # 10 hari kerja, berakhir Jumat
  d <- data.frame(Tanggal = hk, A = 100 + seq_along(hk))
  tg <- pangan_forecast(d, date_col = "Tanggal", h = 3)$forecasts$tanggal
  expect_equal(tg, as.Date(c("2024-01-15", "2024-01-16", "2024-01-17")))
})

# ---------------- validasi seragam ----------------

test_that("komoditas tidak ada menghentikan forecast, accuracy, dan report", {
  d <- data.frame(Tanggal = tgl(30), A = 10000 + (0:29) * 100, B = 5000 + (0:29) * 10)
  expect_error(pangan_forecast(d, date_col = "Tanggal", commodities = c("A", "ZZZ")), "ZZZ")
  expect_error(pangan_forecast_accuracy(d, date_col = "Tanggal", commodities = c("A", "ZZZ")), "ZZZ")
  expect_error(pangan_report(d, date_col = "Tanggal", commodities = c("A", "ZZZ")), "ZZZ")
})

test_that("accuracy menolak tanggal duplikat dan mengembalikan objek berkelas", {
  d <- data.frame(Tanggal = tgl(30), A = 10000 + (0:29) * 100)
  expect_s3_class(pangan_forecast_accuracy(d, date_col = "Tanggal"), "pangan_forecast_accuracy")
  d$Tanggal[6] <- d$Tanggal[5]
  expect_error(pangan_forecast(d, date_col = "Tanggal"), "duplikat")
  expect_error(pangan_forecast_accuracy(d, date_col = "Tanggal"), "duplikat")
})

test_that("min_obs dependency dapat diatur (minimal 5 pada paket ini)", {
  d <- data.frame(Tanggal = tgl(10),
    A = c(1, 3, 2, 5, 4, 7, 6, 9, 8, 10), B = c(2, 1, 4, 3, 6, 5, 8, 7, 10, 9),
    C = c(NA, NA, NA, NA, NA, 7, 3, 1, 4, 2))
  luas <- pangan_dependency(d, date_col = "Tanggal", min_obs = 5)
  ketat <- pangan_dependency(d, date_col = "Tanggal", min_obs = 6)
  expect_true("C" %in% colnames(luas$correlation_matrix))
  expect_false("C" %in% colnames(ketat$correlation_matrix))
  expect_error(pangan_dependency(d, date_col = "Tanggal", min_obs = 3), "min_obs")
})

# ---------------- lead-lag ----------------

test_that("lead-lag menemukan arah dan jumlah lag yang diketahui", {
  set.seed(2); x <- rnorm(60); y <- c(rep(0, 3), x[1:57]) + rnorm(60, sd = 0.05)
  d <- data.frame(Tanggal = tgl(60), X = x, Y = y)
  tb <- pangan_lead_lag(d, date_col = "Tanggal", lag_max = 6)$strongest_relationships
  b <- tb[tb$komoditas_lead == "X" & tb$komoditas_lag == "Y", ]
  expect_equal(b$lag_periode, 3)
  expect_gt(b$korelasi, 0.99)
})

test_that("lag_max terlalu besar memberi peringatan, bukan error", {
  d <- data.frame(Tanggal = tgl(30), A = sin(1:30), B = cos(1:30))
  expect_warning(h <- pangan_lead_lag(d, date_col = "Tanggal", lag_max = 50), "lag_max")
  expect_true(is.list(h))
})

# ---------------- price shock ----------------

test_that("price_shock: tidak ada status NA, baris tak terhitung 'Tidak Dapat Dinilai'", {
  d <- data.frame(Tanggal = tgl(8), A = c(100, 101, NA, 102, 103, 150, 104, 105))
  s <- pangan_price_shock(d, date_col = "Tanggal", threshold = 1.5)$all_results
  expect_false(anyNA(s$status))
  expect_equal(s$status[3], "Tidak Dapat Dinilai")   # harga hilang
  expect_equal(s$status[4], "Tidak Dapat Dinilai")   # tepat setelah harga hilang
  expect_equal(s$status[2], "Normal")
})

test_that("price_shock metode persentase mendeteksi lonjakan dan penurunan balik", {
  d <- data.frame(Tanggal = tgl(8), A = c(100, 101, 102, 102, 103, 150, 104, 105))
  h <- pangan_price_shock(d, date_col = "Tanggal", method = "percentage", change_threshold = 10)
  expect_equal(sum(h$all_results$shock, na.rm = TRUE), 2)
  expect_equal(h$all_results$status[6], "Shock terdeteksi")
})

# ---------------- early warning ----------------

test_that("early_warning: alasan 'Belum cukup data' akurat", {
  d <- data.frame(Tanggal = tgl(12), A = c(100, 101, 100, 102, 101, 103, 102, 104, 103, 105, 104, 106))
  s <- pangan_early_warning(d, date_col = "Tanggal")$all_results
  b <- s[s$status == "Belum cukup data", ]
  expect_gt(nrow(b), 0)
  expect_false(any(grepl("ambang", b$alasan)))
})

test_that("early_warning: SD hampir nol tidak memicu alarm Z-score ekstrem", {
  h <- c(100, 100.001, 100.002, 100.001, 100.003, 100.002, 100.004, 100.003, 100.005, 101.5)
  d <- data.frame(Tanggal = tgl(10), A = h)
  expect_equal(pangan_early_warning(d, date_col = "Tanggal")$all_results$status[10], "Normal")
})

test_that("early_warning: ambang persentase cadangan bekerja saat SD nol", {
  d <- data.frame(Tanggal = tgl(10), A = c(rep(100, 9), 112))
  expect_equal(pangan_early_warning(d, date_col = "Tanggal")$all_results$status[10], "Waspada")
  d$A[10] <- 125
  expect_equal(pangan_early_warning(d, date_col = "Tanggal")$all_results$status[10], "Kritis")
})

test_that("early_warning: Z-score memberi status Kritis pada lonjakan nyata", {
  set.seed(5)
  d <- data.frame(Tanggal = tgl(15), A = 10000 * cumprod(1 + c(rnorm(14, 0, 0.02), 0.15)))
  s <- pangan_early_warning(d, date_col = "Tanggal")$all_results
  expect_equal(s$status[15], "Kritis")
  expect_true(is.finite(s$zscore[15]))
})
