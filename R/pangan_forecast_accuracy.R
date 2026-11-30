
#' Evaluasi Akurasi Peramalan Harga Pangan
#'
#' Mengevaluasi ketepatan peramalan harga komoditas pangan
#' menggunakan data latih dan data uji.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal.
#' @param commodities Nama kolom komoditas yang dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param test_size Jumlah observasi valid terakhir untuk data uji.
#' @param method Metode peramalan: "ses" atau "holt".
#' @param alpha Parameter pemulusan level, lebih dari 0 sampai 1.
#' @param beta Parameter pemulusan tren, 0 sampai 1.
#' @param plot Jika TRUE, tampilkan grafik aktual dan prediksi.
#'
#' @return List berisi accuracy, predictions, dan settings.
#' @export

pangan_forecast_accuracy <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    test_size = 7,
    method = "holt",
    alpha = 0.3,
    beta = 0.1,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame.", call. = FALSE)
  }
  
  if (nrow(data) < 3L) {
    stop("Data minimal harus memiliki 3 baris.", call. = FALSE)
  }
  
  if (
    length(date_col) != 1L ||
    is.na(date_col) ||
    !date_col %in% names(data)
  ) {
    stop("Kolom tanggal tidak ditemukan dalam data.", call. = FALSE)
  }
  
  if (
    length(test_size) != 1L ||
    !is.numeric(test_size) ||
    is.na(test_size) ||
    !is.finite(test_size) ||
    test_size < 1 ||
    test_size != floor(test_size)
  ) {
    stop(
      "test_size harus berupa satu bilangan bulat positif.",
      call. = FALSE
    )
  }
  
  if (
    length(method) != 1L ||
    is.na(method) ||
    !method %in% c("ses", "holt")
  ) {
    stop("method harus 'ses' atau 'holt'.", call. = FALSE)
  }
  
  if (
    length(alpha) != 1L ||
    !is.numeric(alpha) ||
    is.na(alpha) ||
    !is.finite(alpha) ||
    alpha <= 0 ||
    alpha > 1
  ) {
    stop("alpha harus lebih dari 0 hingga 1.", call. = FALSE)
  }
  
  if (
    length(beta) != 1L ||
    !is.numeric(beta) ||
    is.na(beta) ||
    !is.finite(beta) ||
    beta < 0 ||
    beta > 1
  ) {
    stop("beta harus antara 0 dan 1.", call. = FALSE)
  }
  
  # 2. Validasi nama komoditas
  kolom_tersedia <- setdiff(names(data), date_col)
  
  if (is.null(commodities)) {
    commodities <- kolom_tersedia
  } else {
    tidak_ada <- setdiff(commodities, kolom_tersedia)
    
    if (length(tidak_ada) > 0L) {
      stop(
        "Kolom komoditas tidak ditemukan: ",
        paste(tidak_ada, collapse = ", "),
        call. = FALSE
      )
    }
  }
  
  if (length(commodities) == 0L) {
    stop("Tidak ada kolom komoditas yang valid.", call. = FALSE)
  }
  
  # 3. Mengonversi tanggal
  tanggal <- data[[date_col]]
  
  if (inherits(tanggal, "POSIXt")) {
    tanggal <- as.Date(tanggal)
  } else if (inherits(tanggal, "Date")) {
    tanggal <- as.Date(tanggal)
  } else {
    tanggal <- .baca_tanggal(tanggal)
  }
  
  if (anyNA(tanggal)) {
    stop(
      "Ada tanggal yang tidak terbaca. Periksa format kolom tanggal.",
      call. = FALSE
    )
  }
  
  # 4. Menolak tanggal duplikat
  if (anyDuplicated(tanggal)) {
    stop(
      paste(
        "Terdapat tanggal duplikat.",
        "Pastikan satu observasi untuk setiap tanggal."
      ),
      call. = FALSE
    )
  }
  
  # 5. Menyiapkan dan mengurutkan data
  data_kerja <- data.frame(
    tanggal = tanggal,
    data[, commodities, drop = FALSE],
    check.names = FALSE
  )
  
  data_kerja <- data_kerja[
    order(data_kerja$tanggal),
    ,
    drop = FALSE
  ]
  
  # 6. Konversi harga menjadi numerik
  for (komoditas in commodities) {
    data_kerja[[komoditas]] <- .ke_numerik(
      data_kerja[[komoditas]],
      decimal_mark = ",",
      thousands_mark = "."
    )
    
    data_kerja[[komoditas]][
      !is.finite(data_kerja[[komoditas]])
    ] <- NA_real_
  }
  
  # 7. Evaluasi setiap komoditas
  daftar_akurasi <- list()
  daftar_prediksi <- list()
  
  for (komoditas in commodities) {
    
    nilai <- data_kerja[[komoditas]]
    
    # Mempertahankan urutan waktu dan mengambil nilai valid
    valid <- !is.na(nilai) & is.finite(nilai)
    
    nilai_valid <- nilai[valid]
    tanggal_valid <- data_kerja$tanggal[valid]
    
    n <- length(nilai_valid)
    
    if (n <= test_size + 2L) {
      warning(
        paste(
          "Data tidak cukup untuk komoditas:",
          komoditas,
          "- komoditas dilewati."
        ),
        call. = FALSE
      )
      next
    }
    
    # 8. Membagi data latih dan data uji
    n_train <- n - test_size
    
    data_train <- nilai_valid[seq_len(n_train)]
    data_uji <- nilai_valid[seq.int(n_train + 1L, n)]
    tanggal_uji <- tanggal_valid[seq.int(n_train + 1L, n)]
    
    # Harga historis negatif tidak diperbolehkan
    if (any(nilai_valid < 0)) {
      stop(
        paste0(
          "Ditemukan harga negatif pada komoditas ",
          komoditas,
          ". Periksa data sebelum peramalan."
        ),
        call. = FALSE
      )
    }
    
    # 9. Peramalan menggunakan helper bersama
    prediksi <- .ramal_ses_holt(
      x = data_train,
      h = test_size,
      method = method,
      alpha = alpha,
      beta = beta,
      batas_bawah_nol = TRUE
    )
    
    if (
      length(prediksi) != test_size ||
      any(!is.finite(prediksi))
    ) {
      stop(
        paste(
          "Hasil ramalan tidak valid untuk komoditas:",
          komoditas
        ),
        call. = FALSE
      )
    }
    
    # 10. Menghitung ukuran akurasi
    error <- data_uji - prediksi
    
    mae <- mean(abs(error))
    rmse <- sqrt(mean(error^2))
    
    indeks_mape <- data_uji != 0
    
    mape <- if (any(indeks_mape)) {
      mean(
        abs(
          error[indeks_mape] / data_uji[indeks_mape]
        )
      ) * 100
    } else {
      NA_real_
    }
    
    penyebut <- abs(data_uji) + abs(prediksi)
    indeks_smape <- penyebut != 0
    
    smape <- if (any(indeks_smape)) {
      mean(
        2 * abs(error[indeks_smape]) /
          penyebut[indeks_smape]
      ) * 100
    } else {
      NA_real_
    }
    
    # 11. Simpan hasil akurasi
    daftar_akurasi[[komoditas]] <- data.frame(
      komoditas = komoditas,
      metode = method,
      jumlah_data_latih = n_train,
      jumlah_data_uji = test_size,
      MAE = mae,
      RMSE = rmse,
      MAPE = mape,
      sMAPE = smape,
      row.names = NULL
    )
    
    # 12. Simpan prediksi
    daftar_prediksi[[komoditas]] <- data.frame(
      tanggal = tanggal_uji,
      komoditas = komoditas,
      aktual = data_uji,
      prediksi = prediksi,
      error = error,
      absolut_error = abs(error),
      row.names = NULL
    )
    
    # 13. Grafik jika diminta
    if (isTRUE(plot)) {
      
      graphics::plot(
        tanggal_uji,
        data_uji,
        type = "o",
        pch = 16,
        col = "black",
        xlab = "Tanggal",
        ylab = "Harga",
        main = paste("Aktual vs Prediksi:", komoditas)
      )
      
      graphics::lines(
        tanggal_uji,
        prediksi,
        type = "o",
        pch = 17,
        col = "blue"
      )
      
      graphics::legend(
        "topleft",
        legend = c("Aktual", "Prediksi"),
        col = c("black", "blue"),
        pch = c(16, 17),
        lty = 1,
        bty = "n"
      )
    }
  }
  
  # 14. Pastikan ada hasil yang dapat dievaluasi
  if (length(daftar_akurasi) == 0L) {
    stop(
      paste(
        "Tidak ada komoditas yang dapat dievaluasi.",
        "Periksa jumlah data valid dan nilai yang tersedia."
      ),
      call. = FALSE
    )
  }
  
  # 15. Gabungkan hasil
  hasil_akurasi <- do.call(rbind, daftar_akurasi)
  hasil_prediksi <- do.call(rbind, daftar_prediksi)
  
  rownames(hasil_akurasi) <- NULL
  rownames(hasil_prediksi) <- NULL
  
  # 16. Kembalikan hasil dengan kelas S3
  hasil <- list(
    accuracy = hasil_akurasi,
    predictions = hasil_prediksi,
    settings = list(
      method = method,
      test_size = test_size,
      alpha = alpha,
      beta = beta
    )
  )
  
  class(hasil) <- "pangan_forecast_accuracy"
  
  return(hasil)
}

