#' Membandingkan Harga Antar-Komoditas Pangan
#'
#' Menghitung ringkasan statistik harga untuk setiap komoditas,
#' termasuk rata-rata, median, minimum, maksimum, simpangan baku,
#' koefisien variasi, serta perubahan harga.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal.
#' @param commodities Nama kolom komoditas yang akan dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param sort_by Kolom ringkasan yang digunakan untuk mengurutkan hasil.
#' @param decreasing Jika TRUE, urutan hasil dibuat menurun.
#' @param plot Jika TRUE, tampilkan grafik jika didukung fungsi.
#' @return Hasil ringkasan statistik harga setiap komoditas.
#' @examples
#' # Gunakan data harga pangan yang telah disiapkan
#' # hasil <- pangan_price_comparison(data)
#' @export

pangan_price_comparison <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    sort_by = "mean_price",
    decreasing = TRUE,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Input data harus berupa data.frame.")
  }
  
  if (nrow(data) == 0) {
    stop("Data tidak boleh kosong.")
  }
  
  if (!date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.")
  }
  
  
  # 2. Menyiapkan data tanggal
  tanggal_asli <- data[[date_col]]
  
  if (inherits(tanggal_asli, "POSIXt")) {
    tanggal <- as.Date(tanggal_asli)
  } else {
    tanggal <- .baca_tanggal(tanggal_asli)
  }
  
  if (length(tanggal) != nrow(data)) {
    stop("Jumlah tanggal tidak sesuai dengan jumlah baris data.")
  }
  
  if (anyNA(tanggal)) {
    stop(
      "Kolom tanggal mengandung tanggal kosong atau tidak valid. ",
      "Periksa data sebelum analisis.",
      call. = FALSE
    )
  }
  
  
  # 3. Menentukan kolom harga komoditas
  kolom_harga <- setdiff(names(data), date_col)
  
  if (length(kolom_harga) == 0) {
    stop("Tidak ditemukan kolom harga komoditas.")
  }
  
  # 4. Memilih komoditas jika diperlukan
  if (!is.null(commodities)) {
    
    komoditas_tidak_ada <- setdiff(
      commodities,
      kolom_harga
    )
    
    if (length(komoditas_tidak_ada) > 0) {
      stop(
        "Komoditas tidak ditemukan: ",
        paste(komoditas_tidak_ada, collapse = ", ")
      )
    }
    
    kolom_harga <- commodities
  }
  
  
  
  
  data_harga <- data[, kolom_harga, drop = FALSE]
  
  data_harga[] <- lapply(data_harga, function(x) {
    .ke_numerik(
      x,
      decimal_mark = ",",
      thousands_mark = "."
    )
  })
  
  data_harga <- as.data.frame(data_harga)
  
  
  # 6. Mengurutkan data berdasarkan tanggal
  urutan <- order(tanggal, na.last = TRUE)
  
  data_harga <- data_harga[urutan, , drop = FALSE]
  tanggal <- tanggal[urutan]
  
  # 7. Menghitung statistik setiap komoditas
  hasil <- lapply(names(data_harga), function(nama) {
    
    harga <- data_harga[[nama]]
    
    # Mengabaikan nilai NA, NaN, dan Inf
    harga[!is.finite(harga)] <- NA_real_
    
    harga_valid <- harga[!is.na(harga)]
    
    n_valid <- length(harga_valid)
    
    if (n_valid == 0) {
      return(data.frame(
        commodity = nama,
        n_valid = 0,
        mean_price = NA_real_,
        median_price = NA_real_,
        min_price = NA_real_,
        max_price = NA_real_,
        sd_price = NA_real_,
        cv_percent = NA_real_,
        first_price = NA_real_,
        last_price = NA_real_,
        change_price = NA_real_,
        change_percent = NA_real_
      ))
    }
    
    # Harga pertama dan terakhir berdasarkan tanggal
    indeks_valid <- which(!is.na(harga))
    
    harga_awal <- harga[indeks_valid[1]]
    harga_akhir <- harga[indeks_valid[length(indeks_valid)]]
    
    perubahan <- harga_akhir - harga_awal
    
    persentase_perubahan <- if (
      is.finite(harga_awal) && harga_awal != 0
    ) {
      (perubahan / harga_awal) * 100
    } else {
      NA_real_
    }
    
    rata_rata <- mean(harga_valid)
    simpangan_baku <- if (n_valid >= 2) {
      sd(harga_valid)
    } else {
      NA_real_
    }
    
    koef_variasi <- if (
      n_valid >= 2 &&
      is.finite(rata_rata) &&
      rata_rata != 0
    ) {
      (simpangan_baku / abs(rata_rata)) * 100
    } else {
      NA_real_
    }
    
    data.frame(
      commodity = nama,
      n_valid = n_valid,
      mean_price = rata_rata,
      median_price = median(harga_valid),
      min_price = min(harga_valid),
      max_price = max(harga_valid),
      sd_price = simpangan_baku,
      cv_percent = koef_variasi,
      first_price = harga_awal,
      last_price = harga_akhir,
      change_price = perubahan,
      change_percent = persentase_perubahan
    )
  })
  
  # 8. Menggabungkan hasil seluruh komoditas
  hasil <- do.call(rbind, hasil)
  rownames(hasil) <- NULL
  
  # 9. Memeriksa kriteria pengurutan
  if (!sort_by %in% names(hasil)) {
    stop(
      "sort_by tidak valid. Pilihan: ",
      paste(names(hasil), collapse = ", ")
    )
  }
  
  # 10. Mengurutkan hasil perbandingan
  hasil <- hasil[
    order(
      hasil[[sort_by]],
      decreasing = decreasing,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]
  
  rownames(hasil) <- NULL
  
  # 11. Menambahkan periode pengamatan
  tanggal_valid <- tanggal[!is.na(tanggal)]
  
  if (length(tanggal_valid) > 0) {
    attr(hasil, "periode") <- c(
      mulai = as.character(min(tanggal_valid)),
      akhir = as.character(max(tanggal_valid))
    )
  }
  
  # 12. Visualisasi opsional
  if (plot) {
    
    nilai <- hasil$mean_price
    nama <- hasil$commodity
    valid <- is.finite(nilai)
    
    if (any(valid)) {
      par(mar = c(5, 12, 4, 2))
      
      barplot(
        nilai[valid],
        names.arg = nama[valid],
        horiz = TRUE,
        las = 1,
        col = "steelblue",
        border = NA,
        main = "Perbandingan Rata-rata Harga Pangan",
        xlab = "Rata-rata harga (Rp)",
        cex.names = 0.75
      )
    } else {
      warning("Tidak ada nilai rata-rata yang dapat diplot.")
    }
  }
  
  # 13. Mengembalikan tabel hasil
  return(hasil)
}
