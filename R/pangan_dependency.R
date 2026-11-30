#' Analisis Ketergantungan Harga Komoditas Pangan
#'
#' Menganalisis hubungan antarharga komoditas menggunakan
#' korelasi dan mengelompokkan hubungan berdasarkan
#' nilai ambang korelasi yang ditentukan.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param method Metode korelasi, misalnya "pearson" atau "spearman".
#' @param use Cara menangani nilai yang hilang dalam perhitungan korelasi.
#' @param threshold Nilai ambang absolut korelasi untuk menghitung
#'   jumlah pasangan kuat.
#' @param min_obs Jumlah minimum observasi valid untuk menghitung
#'   ketergantungan antar-komoditas. Default 5.
#' @param plot Jika TRUE, tampilkan grafik korelasi.
#' @return Daftar hasil analisis ketergantungan harga antar-komoditas.
#' @export
pangan_dependency <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    method = "pearson",
    use = "pairwise.complete.obs",
    threshold = 0.70,
    min_obs = 5,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame atau tibble.",
         call. = FALSE)
  }
  
  if (nrow(data) == 0) {
    stop("Data tidak boleh kosong.", call. = FALSE)
  }
  
  if (!date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.",
         call. = FALSE)
  }
  
  if (!method %in% c("pearson", "spearman", "kendall")) {
    stop("method harus pearson, spearman, atau kendall.",
         call. = FALSE)
  }
  
  if (!use %in% c(
    "pairwise.complete.obs",
    "complete.obs"
  )) {
    stop(
      "use harus pairwise.complete.obs atau complete.obs.",
      call. = FALSE
    )
  }
  
  if (
    length(threshold) != 1 ||
    !is.numeric(threshold) ||
    !is.finite(threshold) ||
    threshold < 0 ||
    threshold > 1
  ) {
    stop(
      "threshold harus berupa angka antara 0 dan 1.",
      call. = FALSE
    )
  }
  
  if (
    length(min_obs) != 1 ||
    !is.numeric(min_obs) ||
    !is.finite(min_obs) ||
    min_obs < 5 ||
    min_obs != floor(min_obs)
  ) {
    stop(
      "min_obs harus berupa bilangan bulat >= 5.",
      call. = FALSE
    )
  }
  
  if (!is.logical(plot) || length(plot) != 1 ||
      is.na(plot)) {
    stop("plot harus TRUE atau FALSE.", call. = FALSE)
  }
  
  # 2. Memilih kolom harga komoditas
  kolom_komoditas <- setdiff(names(data), date_col)
  
  if (!is.null(commodities)) {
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
  
  if (length(kolom_komoditas) < 2) {
    stop("Minimal harus ada dua komoditas.",
         call. = FALSE)
  }
  
  # 3. Mengubah data harga menjadi numerik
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
  
  # 4. Menghapus komoditas yang tidak memenuhi syarat
  layak <- vapply(data_harga, function(x) {
    nilai_valid <- x[!is.na(x)]
    
    length(nilai_valid) >= min_obs &&
      length(unique(nilai_valid)) >= 2
  }, logical(1))
  
  komoditas_dihapus <- names(data_harga)[!layak]
  
  data_harga <- data_harga[, layak, drop = FALSE]
  
  if (ncol(data_harga) < 2) {
    stop(
      "Minimal dua komoditas harus memiliki setidaknya ",
      min_obs, " observasi dan nilai harga yang bervariasi.",
      call. = FALSE
    )
  }
  
  # 5. Menghitung matriks korelasi
  matriks_korelasi <- cor(
    data_harga,
    method = method,
    use = use
  )
  
  # 6. Menghitung jumlah observasi setiap pasangan
  jumlah <- ncol(data_harga)
  nama <- colnames(data_harga)
  
  matriks_n <- matrix(
    NA_integer_,
    nrow = jumlah,
    ncol = jumlah,
    dimnames = list(nama, nama)
  )
  
  if (use == "complete.obs") {
    baris_valid <- complete.cases(data_harga)
  }
  
  for (i in seq_len(jumlah)) {
    for (j in seq_len(jumlah)) {
      
      if (use == "complete.obs") {
        matriks_n[i, j] <- sum(baris_valid)
      } else {
        valid <- !is.na(data_harga[[i]]) &
          !is.na(data_harga[[j]])
        
        matriks_n[i, j] <- sum(valid)
      }
    }
  }
  
  # 7. Membuat tabel ketergantungan antar-komoditas
  pasangan <- which(
    upper.tri(matriks_korelasi),
    arr.ind = TRUE
  )
  
  hasil_pasangan <- data.frame(
    komoditas_1 = nama[pasangan[, 1]],
    komoditas_2 = nama[pasangan[, 2]],
    korelasi = matriks_korelasi[pasangan],
    n_observasi = matriks_n[pasangan],
    stringsAsFactors = FALSE
  )
  
  # Pasangan dengan observasi kurang dari min_obs
  # tidak digunakan dalam interpretasi
  hasil_pasangan$korelasi[
    hasil_pasangan$n_observasi < min_obs
  ] <- NA_real_
  
  # Korelasi yang tidak dapat dihitung tidak diberi label kekuatan
  hasil_pasangan$kekuatan_hubungan <- ifelse(
    is.na(hasil_pasangan$korelasi),
    "Tidak cukup data",
    .label_kekuatan_hubungan(hasil_pasangan$korelasi)
  )
  
  # 8. Menentukan tingkat ketergantungan
  hasil_pasangan$tingkat_ketergantungan <- ifelse(
    is.na(hasil_pasangan$korelasi),
    "Tidak cukup data",
    ifelse(
      abs(hasil_pasangan$korelasi) >= threshold,
      "Memenuhi ambang",
      "Di bawah ambang"
    )
  )
  
  # 9. Menentukan arah hubungan
  hasil_pasangan$arah_hubungan <- ifelse(
    is.na(hasil_pasangan$korelasi),
    "Tidak dapat ditentukan",
    ifelse(
      hasil_pasangan$korelasi > 0,
      "Positif",
      ifelse(
        hasil_pasangan$korelasi < 0,
        "Negatif",
        "Tidak ada korelasi"
      )
    )
  )
  
  # 10. Mengurutkan berdasarkan kekuatan korelasi absolut
  hasil_pasangan <- hasil_pasangan[
    order(
      abs(hasil_pasangan$korelasi),
      decreasing = TRUE,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]
  
  rownames(hasil_pasangan) <- NULL
  
  # 11. Ringkasan ketergantungan setiap komoditas
  ringkasan <- data.frame(
    komoditas = nama,
    rata_rata_korelasi = NA_real_,
    rata_rata_korelasi_absolut = NA_real_,
    jumlah_pasangan_kuat = integer(jumlah),
    stringsAsFactors = FALSE
  )
  
  for (i in seq_len(jumlah)) {
    
    korelasi_lain <- matriks_korelasi[i, -i]
    jumlah_lain <- matriks_n[i, -i]
    
    # Abaikan pasangan yang tidak memenuhi min_obs
    korelasi_lain[jumlah_lain < min_obs] <- NA_real_
    
    if (all(is.na(korelasi_lain))) {
      ringkasan$rata_rata_korelasi[i] <- NA_real_
      ringkasan$rata_rata_korelasi_absolut[i] <- NA_real_
    } else {
      ringkasan$rata_rata_korelasi[i] <-
        mean(korelasi_lain, na.rm = TRUE)
      
      ringkasan$rata_rata_korelasi_absolut[i] <-
        mean(abs(korelasi_lain), na.rm = TRUE)
    }
    
    ringkasan$jumlah_pasangan_kuat[i] <- sum(
      jumlah_lain >= min_obs &
        abs(matriks_korelasi[i, -i]) >= threshold,
      na.rm = TRUE
    )
  }
  
  ringkasan <- ringkasan[
    order(
      ringkasan$rata_rata_korelasi_absolut,
      decreasing = TRUE,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]
  
  rownames(ringkasan) <- NULL
  
  # 12. Membuat visualisasi
  if (plot) {
    
    nilai_plot <- matriks_korelasi
    nilai_plot[matriks_n < min_obs] <- NA_real_
    
    heatmap(
      nilai_plot,
      Rowv = NA,
      Colv = NA,
      scale = "none",
      margins = c(10, 10),
      main = paste(
        "Ketergantungan Harga Komoditas Pangan",
        paste0("(Metode ", method, ")")
      )
    )
  }
  
  # 13. Mengembalikan hasil
  hasil <- list(
    correlation_matrix = matriks_korelasi,
    observation_matrix = matriks_n,
    dependency_pairs = hasil_pasangan,
    commodity_summary = ringkasan,
    method = method,
    use = use,
    threshold = threshold,
    min_obs = min_obs,
    removed_commodities = komoditas_dihapus
  )
  
  class(hasil) <- "pangan_dependency"
  
  return(hasil)
}