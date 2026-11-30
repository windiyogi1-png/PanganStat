#' Analisis Lead-Lag Harga Komoditas Pangan
#'
#' Menganalisis hubungan waktu antara perubahan harga
#' satu komoditas dan harga komoditas lainnya berdasarkan
#' beberapa nilai lag yang ditentukan.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param lag_max Jumlah maksimum periode lag yang dianalisis.
#' @param method Metode korelasi, misalnya "pearson" atau "spearman".
#' @param min_obs Jumlah minimum observasi untuk menghitung korelasi.
#' @param plot Jika TRUE, tampilkan grafik jika didukung fungsi.
#' @return Daftar hasil analisis lead-lag antar-komoditas.
#' @export
pangan_lead_lag <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    lag_max = 7,
    method = "pearson",
    min_obs = 5,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame atau tibble.")
  }
  
  if (nrow(data) == 0) {
    stop("Data tidak boleh kosong.")
  }
  
  if (!date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.")
  }
  
  if (
    length(lag_max) != 1 ||
    !is.numeric(lag_max) ||
    is.na(lag_max) ||
    lag_max < 0 ||
    lag_max != floor(lag_max)
  ) {
    stop("lag_max harus berupa bilangan bulat >= 0.")
  }
  
  if (
    length(min_obs) != 1 ||
    !is.numeric(min_obs) ||
    is.na(min_obs) ||
    min_obs < 5 ||
    min_obs != floor(min_obs)
  ) {
    stop("min_obs harus berupa bilangan bulat >= 3.")
  }
  
  if (!method %in% c("pearson", "spearman", "kendall")) {
    stop("method harus pearson, spearman, atau kendall.")
  }
  
  # 2. Menyiapkan data tanggal
  tanggal <- data[[date_col]]
  
  if (inherits(tanggal, "POSIXt")) {
    tanggal <- as.Date(tanggal)
  } else {
    tanggal <- .baca_tanggal(tanggal)
  }
  
  if (anyNA(tanggal)) {
    stop(
      "Kolom tanggal mengandung tanggal yang tidak terbaca. ",
      "Periksa format kolom tanggal terlebih dahulu.",
      call. = FALSE
    )
  }
  
  # 3. Memilih kolom komoditas
  kolom_komoditas <- setdiff(names(data), date_col)
  
  if (!is.null(commodities)) {
    tidak_ada <- setdiff(commodities, kolom_komoditas)
    
    if (length(tidak_ada) > 0) {
      stop(
        "Kolom komoditas tidak ditemukan: ",
        paste(tidak_ada, collapse = ", ")
      )
    }
    
    kolom_komoditas <- commodities
  }
  
  if (length(kolom_komoditas) < 2) {
    stop("Minimal harus ada dua komoditas.")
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
  
  # Jika terdapat tanggal yang sama, hentikan proses
  if (anyDuplicated(tanggal)) {
    stop(
      "Terdapat tanggal duplikat. ",
      "Pastikan hanya ada satu observasi per tanggal."
    )
  }
  
  # 6. Menghapus komoditas yang tidak memenuhi syarat
  layak <- vapply(data_harga, function(x) {
    sum(!is.na(x)) >= min_obs &&
      length(unique(x[!is.na(x)])) >= 2
  }, logical(1))
  
  komoditas_dihapus <- names(data_harga)[!layak]
  
  data_harga <- data_harga[, layak, drop = FALSE]
  
  if (ncol(data_harga) < 2) {
    stop(
      "Minimal dua komoditas harus memiliki data yang cukup ",
      "dan nilai harga yang bervariasi."
    )
  }
  
  # 7. Membuat fungsi untuk menghitung korelasi pada setiap lag
  hitung_lag <- function(x, y, lag, method, min_obs) {
    
    # Lag sama atau lebih besar dari panjang seri tidak dapat dihitung
    if (lag >= length(x)) {
      return(c(correlation = NA_real_, n_observasi = 0))
    }
    
    if (lag == 0) {
      x_lag <- x
      y_lag <- y
    } else {
      # x mendahului y sebanyak lag periode
      x_lag <- x[seq_len(length(x) - lag)]
      y_lag <- y[(lag + 1):length(y)]
    }
    
    valid <- is.finite(x_lag) & is.finite(y_lag)
    
    x_valid <- x_lag[valid]
    y_valid <- y_lag[valid]
    
    n_valid <- length(x_valid)
    
    if (
      n_valid < min_obs ||
      length(unique(x_valid)) < 2 ||
      length(unique(y_valid)) < 2
    ) {
      return(
        c(
          correlation = NA_real_,
          n_observasi = n_valid
        )
      )
    }
    
    nilai_korelasi <- suppressWarnings(
      cor(x_valid, y_valid, method = method)
    )
    
    c(
      correlation = nilai_korelasi,
      n_observasi = n_valid
    )
  }
  
  if (lag_max > nrow(data_harga) - min_obs) {
    warning(
      "lag_max (", lag_max, ") terlalu besar untuk ", nrow(data_harga),
      " baris data dan min_obs = ", min_obs, ". Lag dengan observasi ",
      "berpasangan kurang dari min_obs menghasilkan NA.",
      call. = FALSE
    )
  }
  
  # 8. Menghitung hubungan lead-lag semua pasangan komoditas
  nama <- names(data_harga)
  jumlah <- length(nama)
  
  hasil_list <- list()
  indeks <- 1
  
  for (i in seq_len(jumlah)) {
    for (j in seq_len(jumlah)) {
      
      if (i == j) {
        next
      }
      
      x <- data_harga[[i]]
      y <- data_harga[[j]]
      
      for (lag in 0:lag_max) {
        
        hasil_hitung <- hitung_lag(
          x = x,
          y = y,
          lag = lag,
          method = method,
          min_obs = min_obs
        )
        
        hasil_list[[indeks]] <- data.frame(
          komoditas_lead = nama[i],
          komoditas_lag = nama[j],
          lag_periode = lag,
          korelasi = unname(hasil_hitung["correlation"]),
          n_observasi = as.integer(
            hasil_hitung["n_observasi"]
          ),
          stringsAsFactors = FALSE
        )
        
        indeks <- indeks + 1
      }
    }
  }
  
  hasil <- do.call(rbind, hasil_list)
  rownames(hasil) <- NULL
  
  # 9. Menambahkan arah hubungan
  hasil$arah_hubungan <- ifelse(
    is.na(hasil$korelasi),
    "Tidak dapat ditentukan",
    ifelse(
      hasil$korelasi > 0,
      "Positif",
      ifelse(
        hasil$korelasi < 0,
        "Negatif",
        "Tidak ada korelasi"
      )
    )
  )
  
  # 10. Menentukan kekuatan hubungan
  hasil$kekuatan_hubungan <- ifelse(
    is.na(hasil$korelasi),
    "Tidak cukup data",
    .label_kekuatan_hubungan(hasil$korelasi)
  )
  
  # 11. Mengambil lag dengan korelasi absolut terbesar
  hasil_tersedia <- hasil[
    !is.na(hasil$korelasi),
    ,
    drop = FALSE
  ]
  
  if (nrow(hasil_tersedia) > 0) {
    
    kunci_pasangan <- paste(
      hasil_tersedia$komoditas_lead,
      hasil_tersedia$komoditas_lag,
      sep = "|||"
    )
    
    kelompok <- split(
      hasil_tersedia,
      kunci_pasangan
    )
    
    hasil_terbaik <- do.call(
      rbind,
      lapply(kelompok, function(x) {
        x <- x[
          order(-abs(x$korelasi), x$lag_periode),
          ,
          drop = FALSE
        ]
        
        x[1, , drop = FALSE]
      })
    )
    
    rownames(hasil_terbaik) <- NULL
    
    hasil_terbaik <- hasil_terbaik[
      order(
        -abs(hasil_terbaik$korelasi),
        hasil_terbaik$lag_periode
      ),
      ,
      drop = FALSE
    ]
    
    rownames(hasil_terbaik) <- NULL
    
  } else {
    hasil_terbaik <- hasil_tersedia
  }
  
  # 12. Visualisasi hubungan lead-lag
  if (plot) {
    
    pasangan_tersedia <- unique(
      paste(
        hasil_tersedia$komoditas_lead,
        hasil_tersedia$komoditas_lag,
        sep = "|||"
      )
    )
    
    if (length(pasangan_tersedia) == 0) {
      warning(
        "Tidak ada pasangan dengan data yang cukup ",
        "untuk divisualisasikan."
      )
    } else {
      
      pasangan_plot <- strsplit(
        pasangan_tersedia[1],
        split = "|||",
        fixed = TRUE
      )[[1]]
      
      data_plot <- hasil[
        hasil$komoditas_lead == pasangan_plot[1] &
          hasil$komoditas_lag == pasangan_plot[2],
        ,
        drop = FALSE
      ]
      
      plot(
        data_plot$lag_periode,
        data_plot$korelasi,
        type = "b",
        pch = 19,
        xlab = "Lag (periode)",
        ylab = "Korelasi",
        main = paste(
          "Lead-Lag:",
          pasangan_plot[1],
          "terhadap",
          pasangan_plot[2]
        )
      )
      
      abline(h = 0, lty = 2)
    }
  }
  
  # 13. Mengembalikan hasil
  output <- list(
    lead_lag_results = hasil,
    strongest_relationships = hasil_terbaik,
    method = method,
    max_lag = lag_max,
    min_observations = min_obs,
    removed_commodities = komoditas_dihapus
  )
  
  class(output) <- "pangan_lead_lag"
  
  return(output)
}
