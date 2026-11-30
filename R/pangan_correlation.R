#' Analisis Korelasi Harga Komoditas Pangan
#'
#' Menghitung korelasi antarharga komoditas pangan,
#' termasuk matriks korelasi, nilai p, jumlah observasi,
#' dan ringkasan hubungan antar-komoditas.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal pada data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param method Metode korelasi, misalnya "pearson" atau "spearman".
#' @param use Cara menangani nilai yang hilang dalam perhitungan korelasi.
#' @param min_obs Jumlah minimum observasi valid untuk menghitung
#'   korelasi. Default 5.
#' @param plot Jika TRUE, tampilkan grafik jika didukung fungsi.
#' @return Daftar hasil yang mencakup matriks korelasi dan ringkasan analisis.
#' @export
pangan_correlation <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    method = "pearson",
    use = "pairwise.complete.obs",
    min_obs = 5,
    plot = FALSE
) {
  
  # 1. Validasi input
  if (!is.data.frame(data)) {
    stop("Input data harus berupa data.frame.")
  }
  
  if (nrow(data) == 0) {
    stop("Data tidak boleh kosong.")
  }
  
  if (!date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.")
  }
  
  if (!method %in% c("pearson", "spearman", "kendall")) {
    stop("method harus pearson, spearman, atau kendall.")
  }
  
  if (!use %in% c(
    "pairwise.complete.obs",
    "complete.obs"
  )) {
    stop(
      "use harus pairwise.complete.obs atau complete.obs."
    )
  }
  
  if (
    length(min_obs) != 1 ||
    !is.numeric(min_obs) ||
    !is.finite(min_obs) ||
    min_obs < 3 ||
    min_obs != as.integer(min_obs)
  ) {
    stop("min_obs harus berupa bilangan bulat minimal 3.")
  }
  
  # 2. Menentukan kolom komoditas
  kolom_harga <- setdiff(names(data), date_col)
  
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
  
  if (length(kolom_harga) < 2) {
    stop("Minimal diperlukan dua komoditas.")
  }
  
  
  
  # 3. Mengubah kolom harga menjadi numerik
  data_harga <- data[, kolom_harga, drop = FALSE]
  
  data_harga[] <- lapply(data_harga, function(x) {
    .ke_numerik(
      x,
      decimal_mark = ",",
      thousands_mark = "."
    )
  })
  
  data_harga <- as.data.frame(data_harga)
  
  # Menangani nilai tidak terhingga
  data_harga[] <- lapply(data_harga, function(x) {
    x[!is.finite(x)] <- NA_real_
    x
  })
  
  
  # 4. Menghapus kolom yang tidak memiliki variasi
  # Korelasi tidak dapat dihitung jika seluruh nilai sama
  kolom_bervariasi <- vapply(
    data_harga,
    function(x) {
      nilai <- x[!is.na(x)]
      length(nilai) >= min_obs &&
        length(unique(nilai)) >= 2
    },
    logical(1)
  )
  
  kolom_dihapus <- names(data_harga)[!kolom_bervariasi]
  
  data_harga <- data_harga[
    , kolom_bervariasi, drop = FALSE
  ]
  
  if (ncol(data_harga) < 2) {
    stop(
      "Kurang dari dua komoditas memiliki variasi ",
      "dan observasi yang memadai."
    )
  }
  
  # 5. Menentukan observasi yang digunakan
  if (use == "complete.obs") {
    
    data_harga <- data_harga[
      complete.cases(data_harga),
      ,
      drop = FALSE
    ]
  }
  
  if (nrow(data_harga) < min_obs) {
    stop(
      "Observasi valid tidak mencukupi setelah ",
      "penanganan nilai hilang."
    )
  }
  
  # 6. Menghitung matriks korelasi
  matriks_korelasi <- cor(
    data_harga,
    method = method,
    use = use
  )
  
  # 7. Menghitung jumlah observasi untuk setiap pasangan
  jumlah_komoditas <- ncol(data_harga)
  
  matriks_n <- matrix(
    NA_integer_,
    nrow = jumlah_komoditas,
    ncol = jumlah_komoditas,
    dimnames = list(
      names(data_harga),
      names(data_harga)
    )
  )
  
  for (i in seq_len(jumlah_komoditas)) {
    for (j in seq_len(jumlah_komoditas)) {
      
      if (use == "pairwise.complete.obs") {
        valid <- complete.cases(
          data_harga[, c(i, j), drop = FALSE]
        )
      } else {
        valid <- rep(TRUE, nrow(data_harga))
      }
      
      matriks_n[i, j] <- sum(valid)
    }
  }
  
  # 8. Menghitung p-value setiap pasangan
  matriks_p <- matrix(
    NA_real_,
    nrow = jumlah_komoditas,
    ncol = jumlah_komoditas,
    dimnames = list(
      names(data_harga),
      names(data_harga)
    )
  )
  
  for (i in seq_len(jumlah_komoditas)) {
    for (j in seq_len(jumlah_komoditas)) {
      
      if (i == j) {
        matriks_p[i, j] <- 0
        next
      }
      
      valid <- complete.cases(
        data_harga[, c(i, j), drop = FALSE]
      )
      
      x <- data_harga[[i]][valid]
      y <- data_harga[[j]][valid]
      
      if (
        length(x) < min_obs ||
        length(unique(x)) < 2 ||
        length(unique(y)) < 2
      ) {
        next
      }
      
      hasil_uji <- tryCatch(
        suppressWarnings(
          cor.test(
            x,
            y,
            method = method,
            exact = FALSE
          )
        ),
        error = function(e) NULL
      )
      
      if (!is.null(hasil_uji)) {
        matriks_p[i, j] <- hasil_uji$p.value
      }
    }
  }
  
  # 9. Membentuk tabel pasangan korelasi unik
  indeks_pasangan <- which(
    upper.tri(matriks_korelasi),
    arr.ind = TRUE
  )
  
  tabel_pasangan <- data.frame(
    commodity_1 = rownames(matriks_korelasi)[
      indeks_pasangan[, 1]
    ],
    commodity_2 = colnames(matriks_korelasi)[
      indeks_pasangan[, 2]
    ],
    correlation = matriks_korelasi[
      indeks_pasangan
    ],
    p_value = matriks_p[indeks_pasangan],
    n_pair = matriks_n[indeks_pasangan],
    stringsAsFactors = FALSE
  )
  
  # 10. Mengelompokkan arah hubungan
  tabel_pasangan$relationship <- ifelse(
    is.na(tabel_pasangan$correlation),
    NA_character_,
    ifelse(
      tabel_pasangan$correlation > 0,
      "Positif",
      ifelse(
        tabel_pasangan$correlation < 0,
        "Negatif",
        "Tidak berkorelasi secara linear"
      )
    )
  )
  
  # 11. Mengurutkan pasangan berdasarkan kekuatan korelasi
  tabel_pasangan <- tabel_pasangan[
    order(
      abs(tabel_pasangan$correlation),
      decreasing = TRUE,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]
  
  rownames(tabel_pasangan) <- NULL
  
  # 12. Membuat tabel ringkasan korelasi
  ringkasan <- data.frame(
    commodity = colnames(matriks_korelasi),
    mean_correlation = vapply(
      seq_len(ncol(matriks_korelasi)),
      function(j) {
        nilai <- matriks_korelasi[-j, j]
        if (all(is.na(nilai))) {
          NA_real_
        } else {
          mean(nilai, na.rm = TRUE)
        }
      },
      numeric(1)
    ),
    mean_absolute_correlation = vapply(
      seq_len(ncol(matriks_korelasi)),
      function(j) {
        nilai <- abs(matriks_korelasi[-j, j])
        if (all(is.na(nilai))) {
          NA_real_
        } else {
          mean(nilai, na.rm = TRUE)
        }
      },
      numeric(1)
    )
  )
  
  ringkasan <- ringkasan[
    order(
      ringkasan$mean_absolute_correlation,
      decreasing = TRUE,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]
  
  rownames(ringkasan) <- NULL
  
  # 13. Visualisasi opsional
  if (plot) {
    
    matriks_plot <- matriks_korelasi
    
    if (anyNA(matriks_plot)) {
      warning(
        "Beberapa korelasi tidak dapat dihitung; ",
        "sel tersebut akan tampak kosong pada grafik."
      )
    }
    
    warna <- colorRampPalette(
      c("blue", "white", "red")
    )(100)
    
    nilai_plot <- matriks_plot
    nilai_plot[is.na(nilai_plot)] <- 0
    
    par(mar = c(10, 10, 4, 2))
    
    image(
      x = seq_len(ncol(nilai_plot)),
      y = seq_len(nrow(nilai_plot)),
      z = t(nilai_plot[nrow(nilai_plot):1, , drop = FALSE]),
      col = warna,
      zlim = c(-1, 1),
      axes = FALSE,
      xlab = "",
      ylab = "",
      main = paste(
        "Matriks Korelasi Harga Pangan",
        toupper(method)
      )
    )
    
    axis(
      1,
      at = seq_len(ncol(nilai_plot)),
      labels = colnames(nilai_plot),
      las = 2,
      cex.axis = 0.6
    )
    
    axis(
      2,
      at = seq_len(nrow(nilai_plot)),
      labels = rev(rownames(nilai_plot)),
      las = 2,
      cex.axis = 0.6
    )
    
    box()
  }
  
  # 14. Mengembalikan hasil
  hasil <- list(
    correlation_matrix = matriks_korelasi,
    p_value_matrix = matriks_p,
    observation_matrix = matriks_n,
    correlation_pairs = tabel_pasangan,
    commodity_summary = ringkasan,
    method = method,
    missing_data_method = use,
    removed_commodities = kolom_dihapus
  )
  
  class(hasil) <- "pangan_correlation"
  
  return(hasil)
}
