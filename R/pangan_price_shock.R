
#' Deteksi Guncangan Harga Komoditas Pangan
#'
#' Mendeteksi perubahan harga komoditas pangan yang tidak biasa
#' menggunakan Z-score robust atau perubahan persentase.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param method Metode deteksi: "zscore" atau "percentage".
#' @param threshold Ambang Z-score untuk mendeteksi shock.
#' @param change_threshold Ambang perubahan harga dalam persen.
#' @param plot Jika TRUE, tampilkan grafik harga dan shock.
#' @return Daftar hasil deteksi shock, ringkasan, dan pengaturan.
#' @export
pangan_price_shock <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    method = "zscore",
    threshold = 2,
    change_threshold = 10,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame atau tibble.")
  }
  
  if (nrow(data) < 2L) {
    stop("Data harus memiliki minimal dua baris.")
  }
  
  if (length(date_col) != 1L ||
      is.na(date_col) ||
      !date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.")
  }
  
  if (length(method) != 1L ||
      is.na(method) ||
      !method %in% c("zscore", "percentage")) {
    stop("method harus 'zscore' atau 'percentage'.")
  }
  
  if (length(threshold) != 1L ||
      !is.numeric(threshold) ||
      !is.finite(threshold) ||
      threshold <= 0) {
    stop("threshold harus berupa angka positif.")
  }
  
  if (length(change_threshold) != 1L ||
      !is.numeric(change_threshold) ||
      !is.finite(change_threshold) ||
      change_threshold < 0) {
    stop("change_threshold harus berupa angka >= 0.")
  }
  
  if (length(plot) != 1L ||
      is.na(plot) ||
      !is.logical(plot)) {
    stop("plot harus TRUE atau FALSE.")
  }
  
  # 2. Membaca dan memvalidasi tanggal
  tanggal <- data[[date_col]]
  
  if (inherits(tanggal, "Date") ||
      inherits(tanggal, "POSIXt")) {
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
  
  # 3. Memilih kolom komoditas
  kolom_komoditas <- setdiff(names(data), date_col)
  
  if (!is.null(commodities)) {
    tidak_ada <- setdiff(commodities, kolom_komoditas)
    
    if (length(tidak_ada) > 0L) {
      stop(
        "Kolom komoditas tidak ditemukan: ",
        paste(tidak_ada, collapse = ", "),
        call. = FALSE
      )
    }
    
    kolom_komoditas <- commodities
  }
  
  if (length(kolom_komoditas) == 0L) {
    stop("Tidak ada kolom komoditas yang dapat dianalisis.")
  }
  
  # 4. Mengubah harga menjadi numerik
  data_harga <- data[, kolom_komoditas, drop = FALSE]
  
  data_harga[] <- lapply(data_harga, function(x) {
    x <- .ke_numerik(
      x,
      decimal_mark = ",",
      thousands_mark = "."
    )
    
    x[!is.finite(x)] <- NA_real_
    x
  })
  
  data_harga <- as.data.frame(data_harga)
  
  # 5. Mengurutkan data berdasarkan tanggal
  urutan <- order(tanggal)
  tanggal <- tanggal[urutan]
  data_harga <- data_harga[urutan, , drop = FALSE]
  
  if (anyDuplicated(tanggal)) {
    stop(
      "Terdapat tanggal duplikat. Pastikan hanya ada satu observasi per tanggal.",
      call. = FALSE
    )
  }
  
  # 6. Fungsi analisis satu komoditas
  analisis_komoditas <- function(harga, nama_komoditas) {
    
    n <- length(harga)
    
    # Perubahan harga absolut
    perubahan <- c(NA_real_, diff(harga))
    
    # Persentase perubahan harga
    perubahan_persen <- rep(NA_real_, n)
    
    if (n >= 2L) {
      indeks <- 2:n
      
      harga_sebelumnya <- harga[indeks - 1L]
      harga_sekarang <- harga[indeks]
      
      valid <- is.finite(harga_sebelumnya) &
        is.finite(harga_sekarang) &
        harga_sebelumnya != 0
      
      indeks_valid <- indeks[valid]
      
      perubahan_persen[indeks_valid] <-
        (harga[indeks_valid] - harga[indeks_valid - 1L]) /
        harga[indeks_valid - 1L] * 100
    }
    
    # Z-score robust menggunakan median dan MAD
    zscore <- rep(NA_real_, n)
    valid_perubahan <- which(is.finite(perubahan))
    
    if (length(valid_perubahan) >= 3L) {
      
      nilai_perubahan <- perubahan[valid_perubahan]
      median_perubahan <- median(nilai_perubahan)
      
      mad_perubahan <- stats::mad(
        nilai_perubahan,
        center = median_perubahan,
        constant = 1.4826
      )
      
      if (is.finite(mad_perubahan) && mad_perubahan > 0) {
        
        zscore[valid_perubahan] <-
          (nilai_perubahan - median_perubahan) / mad_perubahan
        
      } else {
        
        # Fallback jika MAD nol, misalnya mayoritas perubahan sama.
        sd_perubahan <- sd(nilai_perubahan)
        
        if (is.finite(sd_perubahan) && sd_perubahan > 0) {
          zscore[valid_perubahan] <-
            (nilai_perubahan - mean(nilai_perubahan)) / sd_perubahan
        }
      }
    }
    
    # 7. Menentukan shock
    # NA dipertahankan sementara untuk perubahan yang tidak dapat dinilai.
    terdeteksi <- rep(NA, n)
    
    if (method == "zscore") {
      
      valid_deteksi <- is.finite(zscore)
      
      terdeteksi[valid_deteksi] <-
        abs(zscore[valid_deteksi]) >= threshold
      
    } else {
      
      valid_deteksi <- is.finite(perubahan_persen)
      
      terdeteksi[valid_deteksi] <-
        abs(perubahan_persen[valid_deteksi]) >= change_threshold
    }
    
    # Baris pertama tidak memiliki perubahan sebelumnya.
    # Sesuai aturan keluaran, baris pertama bukan shock.
    terdeteksi[1L] <- FALSE
    
    # Jika harga saat ini NA, shock tidak dinyatakan terdeteksi.
    harga_hilang <- !is.finite(harga)
    terdeteksi[harga_hilang] <- FALSE
    
    # 8. Menentukan arah perubahan
    arah <- rep(NA_character_, n)
    
    valid_arah <- is.finite(perubahan)
    
    arah[valid_arah & perubahan > 0] <- "Lonjakan harga"
    arah[valid_arah & perubahan < 0] <- "Penurunan harga"
    arah[valid_arah & perubahan == 0] <- "Tidak berubah"
    
    # 9. Menentukan status
    status <- ifelse(
      terdeteksi,
      "Shock terdeteksi",
      "Normal"
    )
    
    status <- as.character(status)
    
    # Harga hilang tidak boleh dianggap normal.
    status[harga_hilang] <- "Tidak Dapat Dinilai"
    
    # Perubahan yang tidak dapat dihitung (misalnya tepat setelah harga hilang)
    # juga tidak boleh dibiarkan NA pada kolom status.
    status[is.na(terdeteksi)] <- "Tidak Dapat Dinilai"
    
    # Baris pertama normal jika harga tersedia.
    if (!harga_hilang[1L]) {
      status[1L] <- "Normal"
    }
    
    data.frame(
      tanggal = tanggal,
      komoditas = nama_komoditas,
      harga = harga,
      perubahan_harga = perubahan,
      perubahan_persen = perubahan_persen,
      zscore = zscore,
      arah_perubahan = arah,
      shock = as.logical(terdeteksi),
      status = status,
      stringsAsFactors = FALSE
    )
  }
  
  # 10. Menganalisis seluruh komoditas
  hasil_list <- lapply(
    kolom_komoditas,
    function(nama) {
      analisis_komoditas(
        harga = data_harga[[nama]],
        nama_komoditas = nama
      )
    }
  )
  
  hasil <- do.call(rbind, hasil_list)
  rownames(hasil) <- NULL
  
  # 11. Mengurutkan hasil berdasarkan tanggal
  hasil <- hasil[
    order(hasil$tanggal, hasil$komoditas),
    ,
    drop = FALSE
  ]
  
  rownames(hasil) <- NULL
  
  # 12. Mengambil observasi yang terdeteksi sebagai shock
  shock_terdeteksi <- hasil[
    !is.na(hasil$shock) & hasil$shock,
    ,
    drop = FALSE
  ]
  
  if (nrow(shock_terdeteksi) > 0L) {
    
    nilai_pengurutan <- if (method == "zscore") {
      abs(shock_terdeteksi$zscore)
    } else {
      abs(shock_terdeteksi$perubahan_persen)
    }
    
    shock_terdeteksi <- shock_terdeteksi[
      order(nilai_pengurutan, decreasing = TRUE, na.last = TRUE),
      ,
      drop = FALSE
    ]
  }
  
  rownames(shock_terdeteksi) <- NULL
  
  # 13. Ringkasan shock per komoditas
  ringkasan <- do.call(
    rbind,
    lapply(kolom_komoditas, function(nama) {
      
      sub <- hasil[
        hasil$komoditas == nama,
        ,
        drop = FALSE
      ]
      
      jumlah_shock <- sum(sub$shock, na.rm = TRUE)
      
      data.frame(
        komoditas = nama,
        jumlah_observasi = nrow(sub),
        jumlah_shock = jumlah_shock,
        persentase_shock = if (nrow(sub) > 0L) {
          jumlah_shock / nrow(sub) * 100
        } else {
          NA_real_
        },
        jumlah_lonjakan = sum(
          sub$shock &
            sub$arah_perubahan == "Lonjakan harga",
          na.rm = TRUE
        ),
        jumlah_penurunan = sum(
          sub$shock &
            sub$arah_perubahan == "Penurunan harga",
          na.rm = TRUE
        ),
        stringsAsFactors = FALSE
      )
    })
  )
  
  ringkasan <- ringkasan[
    order(ringkasan$jumlah_shock, decreasing = TRUE),
    ,
    drop = FALSE
  ]
  
  rownames(ringkasan) <- NULL
  
  # 14. Visualisasi harga dan shock
  if (plot) {
    
    tersedia <- which(
      vapply(
        kolom_komoditas,
        function(nama) {
          sum(is.finite(data_harga[[nama]])) >= 2L
        },
        logical(1)
      )
    )
    
    if (length(tersedia) == 0L) {
      
      warning("Tidak ada komoditas dengan data harga yang cukup.")
      
    } else {
      
      nama_plot <- kolom_komoditas[tersedia[1L]]
      harga_plot <- data_harga[[nama_plot]]
      
      plot(
        tanggal,
        harga_plot,
        type = "l",
        xlab = "Tanggal",
        ylab = "Harga",
        main = paste("Pergerakan Harga", nama_plot)
      )
      
      shock_plot <- hasil[
        hasil$komoditas == nama_plot &
          !is.na(hasil$shock) &
          hasil$shock,
        ,
        drop = FALSE
      ]
      
      if (nrow(shock_plot) > 0L) {
        points(
          shock_plot$tanggal,
          shock_plot$harga,
          pch = 19
        )
      }
    }
  }
  
  # 15. Mengembalikan hasil
  output <- list(
    all_results = hasil,
    detected_shocks = shock_terdeteksi,
    commodity_summary = ringkasan,
    method = method,
    threshold = threshold,
    change_threshold = change_threshold
  )
  
  class(output) <- "pangan_price_shock"
  
  return(output)
}
