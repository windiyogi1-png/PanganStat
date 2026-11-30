#' Analisis Jaringan Harga Komoditas Pangan
#'
#' Membentuk jaringan hubungan antar-komoditas berdasarkan
#' korelasi harga. Komoditas direpresentasikan sebagai simpul
#' (node), sedangkan hubungan antar-komoditas direpresentasikan
#' sebagai sisi (edge).
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#'   Jika NULL, seluruh kolom selain tanggal digunakan.
#' @param method Metode korelasi, misalnya "pearson" atau "spearman".
#' @param threshold Nilai ambang absolut korelasi untuk menentukan
#'   hubungan yang dimasukkan ke jaringan.
#' @param min_obs Jumlah minimum observasi untuk menghitung korelasi.
#' @param plot Jika TRUE, tampilkan visualisasi jaringan jika didukung fungsi.
#' @return Daftar yang berisi informasi simpul dan sisi jaringan harga.
#' @export
pangan_network <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    method = "pearson",
    threshold = 0.70,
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
  
  if (!method %in% c("pearson", "spearman", "kendall")) {
    stop("method harus pearson, spearman, atau kendall.")
  }
  
  if (
    length(threshold) != 1 ||
    !is.numeric(threshold) ||
    is.na(threshold) ||
    threshold < 0 ||
    threshold > 1
  ) {
    stop("threshold harus berupa angka antara 0 dan 1.")
  }
  
  if (
    length(min_obs) != 1 ||
    !is.numeric(min_obs) ||
    is.na(min_obs) ||
    min_obs < 3 ||
    min_obs != floor(min_obs)
  ) {
    stop("min_obs harus berupa bilangan bulat minimal 3.")
  }
  
  # 2. Memilih kolom harga komoditas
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
  
  
  
  # 3. Mengubah harga menjadi numerik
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
  
  # 4. Memeriksa kelayakan setiap komoditas
  layak <- vapply(data_harga, function(x) {
    sum(!is.na(x)) >= min_obs &&
      length(unique(x[!is.na(x)])) >= 2
  }, logical(1))
  
  komoditas_dihapus <- names(data_harga)[!layak]
  data_harga <- data_harga[, layak, drop = FALSE]
  
  if (ncol(data_harga) < 2) {
    stop(
      "Minimal dua komoditas harus memiliki data yang cukup ",
      "dan harga yang bervariasi."
    )
  }
  
  # 5. Menghitung matriks korelasi
  matriks_korelasi <- cor(
    data_harga,
    method = method,
    use = "pairwise.complete.obs"
  )
  
  # 6. Menghitung jumlah observasi setiap pasangan
  nama <- colnames(data_harga)
  jumlah <- length(nama)
  
  matriks_n <- matrix(
    0L,
    nrow = jumlah,
    ncol = jumlah,
    dimnames = list(nama, nama)
  )
  
  for (i in seq_len(jumlah)) {
    for (j in seq_len(jumlah)) {
      matriks_n[i, j] <- sum(
        !is.na(data_harga[[i]]) &
          !is.na(data_harga[[j]])
      )
    }
  }
  
  # 7. Membentuk tabel node
  nodes <- data.frame(
    id = nama,
    degree = integer(jumlah),
    weighted_degree = numeric(jumlah),
    stringsAsFactors = FALSE
  )
  
  # 8. Membentuk tabel edge
  pasangan <- which(
    upper.tri(matriks_korelasi),
    arr.ind = TRUE
  )
  
  edges <- data.frame(
    from = nama[pasangan[, 1]],
    to = nama[pasangan[, 2]],
    correlation = matriks_korelasi[pasangan],
    n_observations = matriks_n[pasangan],
    stringsAsFactors = FALSE
  )
  
  # 9. Mempertahankan pasangan yang memenuhi threshold
  edges <- edges[
    !is.na(edges$correlation) &
      edges$n_observations >= min_obs &
      abs(edges$correlation) >= threshold,
    ,
    drop = FALSE
  ]
  
  rownames(edges) <- NULL
  
  # 10. Menghitung degree dan weighted degree
  if (nrow(edges) > 0) {
    
    for (i in seq_len(jumlah)) {
      
      nama_node <- nodes$id[i]
      
      terhubung <- edges[
        edges$from == nama_node |
          edges$to == nama_node,
        ,
        drop = FALSE
      ]
      
      nodes$degree[i] <- nrow(terhubung)
      
      nodes$weighted_degree[i] <- sum(
        abs(terhubung$correlation),
        na.rm = TRUE
      )
    }
  }
  
  # 11. Mengurutkan node berdasarkan banyaknya hubungan
  nodes <- nodes[
    order(
      -nodes$degree,
      -nodes$weighted_degree
    ),
    ,
    drop = FALSE
  ]
  
  rownames(nodes) <- NULL
  
  # 12. Menambahkan jenis hubungan
  
  edges$strength <- .label_kekuatan_hubungan(
    edges$correlation
  )
  
  edges$strength <- ifelse(
    abs(edges$correlation) >= 0.70,
    "Kuat",
    ifelse(
      abs(edges$correlation) >= 0.40,
      "Sedang",
      "Lemah"
    )
  )
  
  # 13. Membuat matriks jaringan
  matriks_jaringan <- matriks_korelasi
  
  matriks_jaringan[
    matriks_n < min_obs |
      abs(matriks_jaringan) < threshold
  ] <- 0
  
  diag(matriks_jaringan) <- 0
  
  # 14. Visualisasi jaringan
  if (plot) {
    
    if (nrow(edges) == 0) {
      
      warning(
        "Tidak ada hubungan yang memenuhi threshold. ",
        "Coba turunkan nilai threshold."
      )
      
    } else {
      
      # Membuat graf menggunakan fungsi dasar R
      posisi <- seq(
        0,
        2 * pi,
        length.out = jumlah + 1
      )[-(jumlah + 1)]
      
      x_pos <- cos(posisi)
      y_pos <- sin(posisi)
      
      names(x_pos) <- nama
      names(y_pos) <- nama
      
      plot(
        NA,
        xlim = c(-1.3, 1.3),
        ylim = c(-1.3, 1.3),
        asp = 1,
        axes = FALSE,
        xlab = "",
        ylab = "",
        main = "Jaringan Korelasi Harga Komoditas"
      )
      
      for (i in seq_len(nrow(edges))) {
        
        x1 <- x_pos[edges$from[i]]
        y1 <- y_pos[edges$from[i]]
        x2 <- x_pos[edges$to[i]]
        y2 <- y_pos[edges$to[i]]
        
        lwd <- 1 + 4 * abs(edges$correlation[i])
        
        lty <- if (edges$correlation[i] < 0) {
          2
        } else {
          1
        }
        
        segments(
          x1, y1, x2, y2,
          lwd = lwd,
          lty = lty
        )
      }
      
      points(
        x_pos,
        y_pos,
        pch = 21,
        bg = "lightblue",
        cex = 1.5
      )
      
      text(
        x_pos * 1.12,
        y_pos * 1.12,
        labels = nama,
        cex = 0.7
      )
      
      legend(
        "topleft",
        legend = c(
          "Garis penuh: korelasi positif",
          "Garis putus-putus: korelasi negatif",
          "Ketebalan garis: kekuatan korelasi"
        ),
        bty = "n",
        cex = 0.7
      )
    }
  }
  
  # 15. Mengembalikan hasil
  output <- list(
    nodes = nodes,
    edges = edges,
    correlation_matrix = matriks_korelasi,
    network_matrix = matriks_jaringan,
    method = method,
    threshold = threshold,
    min_observations = min_obs,
    removed_commodities = komoditas_dihapus
  )
  
  class(output) <- "pangan_network"
  
  return(output)
}
