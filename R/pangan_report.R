
#' Membuat Laporan Analisis Harga Pangan
#'
#' Menggabungkan hasil analisis harga pangan menjadi
#' laporan yang merangkum perbandingan harga, korelasi,
#' ketergantungan, lead-lag, jaringan, guncangan harga,
#' peringatan dini, peramalan, dan akurasi peramalan.
#'
#' @param data Data frame yang berisi data harga pangan.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#' @param comparison_result Hasil analisis perbandingan harga.
#' @param correlation_result Hasil analisis korelasi.
#' @param dependency_result Hasil analisis ketergantungan.
#' @param lead_lag_result Hasil analisis lead-lag.
#' @param network_result Hasil analisis jaringan komoditas.
#' @param shock_result Hasil deteksi guncangan harga.
#' @param warning_result Hasil analisis peringatan dini.
#' @param forecast_result Hasil peramalan harga.
#' @param accuracy_result Hasil evaluasi akurasi peramalan.
#' @param output_file Lokasi file keluaran laporan jika digunakan.
#' @return Laporan yang merangkum hasil analisis harga pangan.
#' @export
pangan_report <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    comparison_result = NULL,
    correlation_result = NULL,
    dependency_result = NULL,
    lead_lag_result = NULL,
    network_result = NULL,
    shock_result = NULL,
    warning_result = NULL,
    forecast_result = NULL,
    accuracy_result = NULL,
    output_file = NULL
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame.")
  }
  
  if (!date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.")
  }
  
  # 2. Menentukan komoditas
  if (is.null(commodities)) {
    commodities <- setdiff(names(data), date_col)
  }
  
  # Komoditas yang tidak ditemukan menghentikan proses, sama seperti
  # fungsi analisis lain (tidak dibuang secara diam-diam).
  tidak_ada <- setdiff(commodities, setdiff(names(data), date_col))
  
  if (length(tidak_ada) > 0) {
    stop(
      "Kolom komoditas tidak ditemukan: ",
      paste(tidak_ada, collapse = ", ")
    )
  }
  
  if (length(commodities) == 0) {
    stop("Tidak ditemukan kolom komoditas yang valid.")
  }
  
  
  # 3. Mengubah dan memeriksa tanggal
  tanggal <- data[[date_col]]
  
  if (inherits(tanggal, "POSIXt")) {
    tanggal <- as.Date(tanggal)
  } else {
    tanggal <- .baca_tanggal(tanggal)
  }
  
  if (anyNA(tanggal)) {
    stop(
      "Kolom tanggal mengandung tanggal yang tidak terbaca. ",
      "Periksa format tanggal pada data.",
      call. = FALSE
    )
  }
  
  tanggal_valid <- tanggal
  
  
  # 4. Ringkasan data
  jumlah_observasi <- nrow(data)
  jumlah_komoditas <- length(commodities)
  
  ringkasan_data <- data.frame(
    informasi = c(
      "Jumlah observasi",
      "Jumlah komoditas",
      "Tanggal awal",
      "Tanggal akhir"
    ),
    nilai = c(
      as.character(jumlah_observasi),
      as.character(jumlah_komoditas),
      as.character(min(tanggal_valid)),
      as.character(max(tanggal_valid))
    ),
    stringsAsFactors = FALSE
  )
  
  
  # 5. Ringkasan statistik harga
  ringkasan_harga <- do.call(
    rbind,
    lapply(commodities, function(k) {
      
      x <- .ke_numerik(
        data[[k]],
        decimal_mark = ",",
        thousands_mark = "."
      )
      
      x <- x[is.finite(x)]
      
      if (length(x) == 0) {
        return(data.frame(
          komoditas = k,
          jumlah_data = 0,
          rata_rata = NA_real_,
          median = NA_real_,
          minimum = NA_real_,
          maksimum = NA_real_,
          simpangan_baku = NA_real_,
          stringsAsFactors = FALSE
        ))
      }
      
      data.frame(
        komoditas = k,
        jumlah_data = length(x),
        rata_rata = mean(x),
        median = median(x),
        minimum = min(x),
        maksimum = max(x),
        simpangan_baku = if (length(x) > 1) {
          stats::sd(x)
        } else {
          NA_real_
        },
        stringsAsFactors = FALSE
      )
    })
  )
  
  rownames(ringkasan_harga) <- NULL
  
  
  # 6. Menyusun seluruh hasil analisis
  hasil_analisis <- list(
    perbandingan_harga = comparison_result,
    korelasi = correlation_result,
    ketergantungan = dependency_result,
    lead_lag = lead_lag_result,
    jaringan_komoditas = network_result,
    price_shock = shock_result,
    peringatan_dini = warning_result,
    peramalan = forecast_result,
    akurasi_peramalan = accuracy_result
  )
  
  # 7. Membuat laporan
  laporan <- list(
    judul = "Laporan Analisis Harga Pangan",
    nama_fungsi = "PanganStat",
    tanggal_laporan = Sys.Date(),
    ringkasan_data = ringkasan_data,
    ringkasan_harga = ringkasan_harga,
    hasil_analisis = hasil_analisis
  )
  
  # 8. Menampilkan laporan ke konsol
  cat("\n====================================\n")
  cat("      LAPORAN ANALISIS HARGA PANGAN\n")
  cat("====================================\n")
  
  cat("\nA. RINGKASAN DATA\n")
  print(ringkasan_data, row.names = FALSE)
  
  cat("\nB. RINGKASAN STATISTIK HARGA\n")
  print(ringkasan_harga, row.names = FALSE)
  
  cat("\nC. STATUS HASIL ANALISIS\n")
  
  status_analisis <- data.frame(
    analisis = names(hasil_analisis),
    tersedia = vapply(
      hasil_analisis,
      function(x) !is.null(x),
      logical(1)
    ),
    row.names = NULL
  )
  
  print(status_analisis, row.names = FALSE)
  
  # 9. Menyimpan laporan jika file ditentukan
  if (!is.null(output_file)) {
    
    if (!is.character(output_file) ||
        length(output_file) != 1 ||
        is.na(output_file) ||
        !nzchar(output_file)) {
      stop("output_file harus berupa satu nama file yang valid.")
    }
    
    saveRDS(
      laporan,
      file = output_file
    )
    
    cat("\nLaporan berhasil disimpan ke:\n")
    cat(output_file, "\n")
  }
  
  # 10. Mengembalikan laporan
  invisible(laporan)
}
