#' Sistem Peringatan Dini Harga Komoditas Pangan
#'
#' Menganalisis kenaikan harga komoditas pangan menggunakan Z-score
#' berdasarkan riwayat perubahan persentase harga sebelumnya. Jika
#' simpangan baku historis terlalu kecil atau tidak valid, fungsi
#' menggunakan ambang persentase sebagai aturan cadangan.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#' @param window Jumlah periode historis dalam jendela analisis. Default 7.
#' @param min_history Jumlah minimum perubahan historis. Default 5.
#' @param threshold_warning Ambang Z-score untuk status Waspada. Default 1.5.
#' @param threshold_critical Ambang Z-score untuk status Kritis. Default 2.5.
#' @param min_increase_pct Persentase kenaikan minimum untuk memicu
#'   peringatan. Default 2.
#' @param min_sd Batas minimum skor simpangan baku untuk mendukung
#'   deteksi peringatan. Default 1.
#' @param fallback_warning_pct Persentase kenaikan alternatif untuk
#'   kategori peringatan. Default 10.
#' @param fallback_critical_pct Persentase kenaikan alternatif untuk
#'   kategori kritis. Default 20.
#' @param plot Jika TRUE, tampilkan grafik komoditas pertama.
#'
#' @return List berisi hasil analisis, peringatan, ringkasan, dan pengaturan.
#' @export

pangan_early_warning <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    window = 7,
    min_history = 5,
    threshold_warning = 1.5,
    threshold_critical = 2.5,
    min_increase_pct = 2,
    min_sd = 1,
    fallback_warning_pct = 10,
    fallback_critical_pct = 20,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame atau tibble.", call. = FALSE)
  }
  
  if (nrow(data) < 2) {
    stop("Data harus memiliki minimal dua baris.", call. = FALSE)
  }
  
  if (
    length(date_col) != 1 ||
    !is.character(date_col) ||
    is.na(date_col) ||
    !date_col %in% names(data)
  ) {
    stop("Kolom tanggal tidak ditemukan dalam data.", call. = FALSE)
  }
  
  validasi_bilangan_bulat <- function(x, nama, minimum) {
    if (
      length(x) != 1 ||
      !is.numeric(x) ||
      !is.finite(x) ||
      x < minimum ||
      x != floor(x)
    ) {
      stop(
        nama, " harus berupa bilangan bulat minimal ", minimum, ".",
        call. = FALSE
      )
    }
  }
  
  validasi_angka_positif <- function(x, nama) {
    if (
      length(x) != 1 ||
      !is.numeric(x) ||
      !is.finite(x) ||
      x <= 0
    ) {
      stop(nama, " harus berupa angka positif.", call. = FALSE)
    }
  }
  
  validasi_bilangan_bulat(window, "window", 2)
  validasi_bilangan_bulat(min_history, "min_history", 3)
  
  if (min_history > window) {
    stop(
      "min_history tidak boleh lebih besar daripada window.",
      call. = FALSE
    )
  }
  
  validasi_angka_positif(threshold_warning, "threshold_warning")
  validasi_angka_positif(threshold_critical, "threshold_critical")
  validasi_angka_positif(min_sd, "min_sd")
  
  if (threshold_critical <= threshold_warning) {
    stop(
      "threshold_critical harus lebih besar daripada threshold_warning.",
      call. = FALSE
    )
  }
  
  if (
    length(min_increase_pct) != 1 ||
    !is.numeric(min_increase_pct) ||
    !is.finite(min_increase_pct) ||
    min_increase_pct < 0
  ) {
    stop("min_increase_pct harus berupa angka >= 0.", call. = FALSE)
  }
  
  if (
    length(fallback_warning_pct) != 1 ||
    !is.numeric(fallback_warning_pct) ||
    !is.finite(fallback_warning_pct) ||
    fallback_warning_pct <= min_increase_pct
  ) {
    stop(
      "fallback_warning_pct harus lebih besar daripada min_increase_pct.",
      call. = FALSE
    )
  }
  
  if (
    length(fallback_critical_pct) != 1 ||
    !is.numeric(fallback_critical_pct) ||
    !is.finite(fallback_critical_pct) ||
    fallback_critical_pct <= fallback_warning_pct
  ) {
    stop(
      "fallback_critical_pct harus lebih besar daripada fallback_warning_pct.",
      call. = FALSE
    )
  }
  
  if (
    length(plot) != 1 ||
    !is.logical(plot) ||
    is.na(plot)
  ) {
    stop("plot harus TRUE atau FALSE.", call. = FALSE)
  }
  
  # 2. Membaca kolom tanggal
  tanggal_asli <- data[[date_col]]
  
  if (inherits(tanggal_asli, "POSIXt")) {
    tanggal <- as.Date(tanggal_asli)
  } else {
    tanggal <- .baca_tanggal(tanggal_asli)
  }
  
  if (length(tanggal) != nrow(data) || anyNA(tanggal)) {
    stop(
      "Ada tanggal kosong atau tidak valid. Periksa kolom tanggal.",
      call. = FALSE
    )
  }
  
  # 3. Memilih kolom komoditas
  kolom_komoditas <- setdiff(names(data), date_col)
  
  if (!is.null(commodities)) {
    if (
      !is.character(commodities) ||
      length(commodities) == 0 ||
      anyNA(commodities) ||
      anyDuplicated(commodities)
    ) {
      stop(
        "commodities harus berupa nama kolom unik dalam bentuk character.",
        call. = FALSE
      )
    }
    
    tidak_ada <- setdiff(commodities, kolom_komoditas)
    
    if (length(tidak_ada) > 0) {
      stop(
        "Kolom komoditas tidak ditemukan: ",
        paste(tidak_ada, collapse = ", "),
        call. = FALSE
      )
    }
    
    kolom_komoditas <- commodities
  }
  
  if (length(kolom_komoditas) == 0) {
    stop("Tidak ada kolom komoditas yang dapat dianalisis.", call. = FALSE)
  }
  
  # 4. Mengambil dan mengonversi data harga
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
  
  # 6. Analisis per komoditas
  analisis_komoditas <- function(harga, nama_komoditas) {
    
    n <- length(harga)
    
    perubahan_harga <- rep(NA_real_, n)
    perubahan_persen <- rep(NA_real_, n)
    rata_rata_historis <- rep(NA_real_, n)
    sd_historis <- rep(NA_real_, n)
    zscore <- rep(NA_real_, n)
    
    status <- rep("Belum cukup data", n)
    
    # Menghitung perubahan harga dan persentasenya
    if (n >= 2) {
      sebelumnya <- harga[-n]
      sekarang <- harga[-1]
      
      valid <- is.finite(sebelumnya) & is.finite(sekarang)
      indeks <- which(valid) + 1L
      
      perubahan_harga[indeks] <-
        harga[indeks] - harga[indeks - 1L]
      
      valid_persen <- valid & sebelumnya != 0
      indeks_persen <- which(valid_persen) + 1L
      
      perubahan_persen[indeks_persen] <-
        (
          harga[indeks_persen] - harga[indeks_persen - 1L]
        ) / harga[indeks_persen - 1L] * 100
    }
    
    
    # Baseline hanya menggunakan perubahan sebelum tanggal saat ini
    for (i in seq_len(n)) {
      
      if (i < 2) {
        next
      }
      
      # Harga saat ini dan sebelumnya harus tersedia
      if (
        !is.finite(harga[i]) ||
        !is.finite(harga[i - 1L]) ||
        !is.finite(perubahan_persen[i])
      ) {
        status[i] <- "Tidak Dapat Dinilai"
        next
      }
      
      # Menentukan jendela historis sebelum tanggal saat ini
      awal <- max(2L, i - window)
      akhir <- i - 1L
      
      if (awal > akhir) {
        status[i] <- "Belum cukup data"
        next
      }
      
      # Menggunakan perubahan harga historis saja
      riwayat <- perubahan_persen[awal:akhir]
      riwayat <- riwayat[is.finite(riwayat)]
      
      # Memastikan jumlah riwayat memenuhi ketentuan
      if (length(riwayat) < min_history) {
        status[i] <- "Belum cukup data"
        next
      }
      
      # Menghitung statistik historis untuk semua perubahan
      rata <- mean(riwayat)
      simpangan <- sd(riwayat)
      
      rata_rata_historis[i] <- rata
      sd_historis[i] <- simpangan
      
      # Jika SD terlalu kecil atau tidak valid,
      # gunakan ambang persentase sebagai aturan cadangan
      if (!is.finite(simpangan) || simpangan < min_sd) {
        
        if (perubahan_persen[i] >= fallback_critical_pct) {
          status[i] <- "Kritis"
        } else if (perubahan_persen[i] >= fallback_warning_pct) {
          status[i] <- "Waspada"
        } else {
          status[i] <- "Normal"
        }
        
        next
      }
      
      # Hitung Z-score sebelum menentukan status
      zscore[i] <- (perubahan_persen[i] - rata) / simpangan
      
      # Kenaikan di bawah ambang minimum tetap Normal
      if (perubahan_persen[i] <= min_increase_pct) {
        status[i] <- "Normal"
        next
      }
      
      # Menentukan status berdasarkan Z-score
      if (zscore[i] >= threshold_critical) {
        status[i] <- "Kritis"
      } else if (zscore[i] >= threshold_warning) {
        status[i] <- "Waspada"
      } else {
        status[i] <- "Normal"
      }
      
      # Jika SD terlalu kecil atau tidak valid,
      # gunakan ambang persentase sebagai aturan cadangan
      if (!is.finite(simpangan) || simpangan < min_sd) {
        
        if (perubahan_persen[i] >= fallback_critical_pct) {
          status[i] <- "Kritis"
        } else if (
          perubahan_persen[i] >= fallback_warning_pct
        ) {
          status[i] <- "Waspada"
        } else {
          status[i] <- "Normal"
        }
        
        next
      }
      
      # Menghitung Z-score
      zscore[i] <- (perubahan_persen[i] - rata) / simpangan
      
      # Menentukan status peringatan
      if (zscore[i] >= threshold_critical) {
        status[i] <- "Kritis"
      } else if (zscore[i] >= threshold_warning) {
        status[i] <- "Waspada"
      } else {
        status[i] <- "Normal"
      }
    }
    
    
    # 7. Menentukan alasan berdasarkan status dan metode penilaian
    alasan <- vapply(seq_len(n), function(i) {
      
      if (status[i] == "Belum cukup data") {
        return(
          "Data historis belum mencukupi untuk penilaian peringatan"
        )
      }
      
      if (status[i] == "Tidak Dapat Dinilai") {
        return(
          "Harga saat ini atau harga periode sebelumnya tidak tersedia"
        )
      }
      
      if (status[i] == "Kritis") {
        if (is.finite(zscore[i])) {
          return(
            "Kenaikan harga sangat tidak biasa berdasarkan Z-score"
          )
        }
        
        return(
          "Kenaikan mencapai ambang persentase kritis saat SD historis terlalu kecil"
        )
      }
      
      if (status[i] == "Waspada") {
        if (is.finite(zscore[i])) {
          return(
            "Kenaikan harga perlu dipantau berdasarkan Z-score"
          )
        }
        
        return(
          "Kenaikan mencapai ambang persentase peringatan saat SD historis terlalu kecil"
        )
      }
      
      if (perubahan_persen[i] <= min_increase_pct) {
        return(
          "Kenaikan tidak melewati ambang persentase minimum"
        )
      }
      
      "Tidak memenuhi ambang peringatan"
      
    }, character(1))
    
    data.frame(
      tanggal = tanggal,
      komoditas = nama_komoditas,
      harga = harga,
      perubahan_harga = perubahan_harga,
      perubahan_persen = perubahan_persen,
      rata_rata_historis = rata_rata_historis,
      sd_historis = sd_historis,
      zscore = zscore,
      status = status,
      alasan = alasan,
      stringsAsFactors = FALSE
    )
  }
  
  # 8. Analisis seluruh komoditas
  hasil_list <- lapply(kolom_komoditas, function(nama) {
    analisis_komoditas(
      harga = data_harga[[nama]],
      nama_komoditas = nama
    )
  })
  
  hasil <- do.call(rbind, hasil_list)
  rownames(hasil) <- NULL
  
  # 9. Mengurutkan hasil
  hasil <- hasil[
    order(hasil$tanggal, hasil$komoditas),
    ,
    drop = FALSE
  ]
  
  rownames(hasil) <- NULL
  
  # 10. Mengambil baris berstatus Waspada atau Kritis
  peringatan <- hasil[
    hasil$status %in% c("Waspada", "Kritis"),
    ,
    drop = FALSE
  ]
  
  if (nrow(peringatan) > 0) {
    peringkat_status <- match(
      peringatan$status,
      c("Kritis", "Waspada")
    )
    
    peringkat_z <- ifelse(
      is.finite(peringatan$zscore),
      peringatan$zscore,
      -Inf
    )
    
    peringatan <- peringatan[
      order(
        peringkat_status,
        -peringkat_z,
        -peringatan$perubahan_persen
      ),
      ,
      drop = FALSE
    ]
  }
  
  rownames(peringatan) <- NULL
  
  # 11. Ringkasan per komoditas
  ringkasan <- do.call(rbind, lapply(kolom_komoditas, function(nama) {
    
    sub <- hasil[hasil$komoditas == nama, , drop = FALSE]
    
    jumlah_waspada <- sum(sub$status == "Waspada", na.rm = TRUE)
    jumlah_kritis <- sum(sub$status == "Kritis", na.rm = TRUE)
    
    data.frame(
      komoditas = nama,
      jumlah_observasi = nrow(sub),
      jumlah_waspada = jumlah_waspada,
      jumlah_kritis = jumlah_kritis,
      total_peringatan = jumlah_waspada + jumlah_kritis,
      status_terakhir = tail(sub$status, 1),
      stringsAsFactors = FALSE
    )
  }))
  
  ringkasan <- ringkasan[
    order(
      -ringkasan$jumlah_kritis,
      -ringkasan$jumlah_waspada
    ),
    ,
    drop = FALSE
  ]
  
  rownames(ringkasan) <- NULL
  
  # 12. Visualisasi satu komoditas
  if (plot) {
    
    nama_plot <- kolom_komoditas[1]
    
    sub_plot <- hasil[
      hasil$komoditas == nama_plot,
      ,
      drop = FALSE
    ]
    
    plot(
      sub_plot$tanggal,
      sub_plot$harga,
      type = "l",
      xlab = "Tanggal",
      ylab = "Harga",
      main = paste("Peringatan Dini Harga:", nama_plot)
    )
    
    indeks_waspada <- which(sub_plot$status == "Waspada")
    indeks_kritis <- which(sub_plot$status == "Kritis")
    
    if (length(indeks_waspada) > 0) {
      points(
        sub_plot$tanggal[indeks_waspada],
        sub_plot$harga[indeks_waspada],
        pch = 17
      )
    }
    
    if (length(indeks_kritis) > 0) {
      points(
        sub_plot$tanggal[indeks_kritis],
        sub_plot$harga[indeks_kritis],
        pch = 19
      )
    }
    
    legend(
      "topleft",
      legend = c("Waspada", "Kritis"),
      pch = c(17, 19),
      bty = "n"
    )
  }
  
  # 13. Mengembalikan hasil
  output <- list(
    all_results = hasil,
    warnings = peringatan,
    commodity_summary = ringkasan,
    settings = list(
      window = window,
      min_history = min_history,
      threshold_warning = threshold_warning,
      threshold_critical = threshold_critical,
      min_increase_pct = min_increase_pct,
      min_sd = min_sd,
      fallback_warning_pct = fallback_warning_pct,
      fallback_critical_pct = fallback_critical_pct
    )
  )
  
  class(output) <- "pangan_early_warning"
  
  return(output)
}
