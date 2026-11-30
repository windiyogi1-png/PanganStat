
#' Peramalan Harga Komoditas Pangan
#'
#' Meramalkan harga komoditas pangan untuk beberapa periode
#' ke depan menggunakan metode SES atau Holt.
#'
#' @param data Data frame yang berisi tanggal dan harga komoditas.
#' @param date_col Nama kolom tanggal dalam data.
#' @param commodities Nama kolom komoditas yang dianalisis.
#' @param h Jumlah periode ke depan yang diramalkan.
#' @param method Metode peramalan, yaitu "ses" atau "holt".
#' @param alpha Parameter pemulusan level antara 0 dan 1.
#' @param beta Parameter pemulusan tren antara 0 dan 1.
#' @param frequency Frekuensi data: NULL, "daily", "weekly", atau "monthly".
#' @param plot Jika TRUE, tampilkan grafik ramalan.
#' @details
#' Nilai harga yang hilang (`NA`) dikeluarkan dari rangkaian
#' yang digunakan untuk peramalan. Observasi yang tersisa
#' diperlakukan sebagai rangkaian dengan jarak antarobservasi
#' yang sama. Oleh karena itu, celah tanggal pada data tidak
#' diperhitungkan secara eksplisit dalam model peramalan.
#' Hasil peramalan perlu ditafsirkan dengan mempertimbangkan
#' karakteristik tersebut.
#' @return Daftar hasil ramalan, ringkasan, dan pengaturan peramalan.
#' @export
pangan_forecast <- function(
    data,
    date_col = "Komoditas (Rp)",
    commodities = NULL,
    h = 7,
    method = "holt",
    alpha = 0.3,
    beta = 0.1,
    frequency = NULL,
    plot = FALSE
) {
  
  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame atau tibble.")
  }
  
  if (nrow(data) < 3L) {
    stop("Data harus memiliki minimal tiga baris.")
  }
  
  if (length(date_col) != 1L ||
      !date_col %in% names(data)) {
    stop("Kolom tanggal tidak ditemukan dalam data.")
  }
  
  if (length(method) != 1L ||
      is.na(method) ||
      !method %in% c("ses", "holt")) {
    stop("method harus 'ses' atau 'holt'.")
  }
  
  if (length(h) != 1L ||
      !is.numeric(h) ||
      !is.finite(h) ||
      h < 1 ||
      h != floor(h)) {
    stop("h harus berupa bilangan bulat minimal 1.")
  }
  
  if (length(alpha) != 1L ||
      !is.numeric(alpha) ||
      !is.finite(alpha) ||
      alpha <= 0 ||
      alpha > 1) {
    stop("alpha harus lebih dari 0 dan maksimal 1.")
  }
  
  if (length(beta) != 1L ||
      !is.numeric(beta) ||
      !is.finite(beta) ||
      beta < 0 ||
      beta > 1) {
    stop("beta harus antara 0 dan 1.")
  }
  
  if (!is.null(frequency)) {
    if (length(frequency) != 1L ||
        is.na(frequency) ||
        !frequency %in% c("daily", "weekly", "monthly")) {
      stop(
        "frequency harus NULL, 'daily', 'weekly', atau 'monthly'.",
        call. = FALSE
      )
    }
  }
  
  if (length(plot) != 1L || is.na(plot) || !is.logical(plot)) {
    stop("plot harus TRUE atau FALSE.")
  }
  
  # 2. Membaca dan memvalidasi tanggal
  tanggal <- data[[date_col]]
  
  if (inherits(tanggal, "POSIXt") ||
      inherits(tanggal, "Date")) {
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
  
  if (anyDuplicated(tanggal)) {
    stop(
      "Terdapat tanggal duplikat. Pastikan satu observasi untuk setiap tanggal.",
      call. = FALSE
    )
  }
  
  urutan <- order(tanggal)
  tanggal <- tanggal[urutan]
  data <- data[urutan, , drop = FALSE]
  
  # 3. Memilih komoditas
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
    stop("Tidak ada kolom komoditas untuk diramalkan.")
  }
  
  # 4. Menyiapkan data harga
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
  
  # 5. Membentuk tanggal ramalan
  buat_tanggal_ramalan <- function(tanggal, h, frequency) {
    
    tanggal_terakhir <- max(tanggal)
    
    # Default: hari kerja Senin sampai Jumat
    if (is.null(frequency)) {
      tanggal_kandidat <- seq(
        from = tanggal_terakhir + 1,
        by = "day",
        length.out = h + 2 * ceiling(h / 5) + 7
      )
      
      nomor_hari <- as.POSIXlt(tanggal_kandidat)$wday
      
      tanggal_kandidat <- tanggal_kandidat[
        !nomor_hari %in% c(0, 6)
      ]
      
      return(tanggal_kandidat[seq_len(h)])
    }
    
    # Frekuensi harian
    if (frequency == "daily") {
      return(tanggal_terakhir + seq_len(h))
    }
    
    # Frekuensi mingguan
    if (frequency == "weekly") {
      return(tanggal_terakhir + 7 * seq_len(h))
    }
    
    # Frekuensi bulanan
    hari_asli <- as.integer(format(tanggal_terakhir, "%d"))
    
    awal_bulan_asli <- as.Date(
      format(tanggal_terakhir, "%Y-%m-01")
    )
    
    awal_bulan_berikutnya <- as.Date(
      format(awal_bulan_asli + 32, "%Y-%m-01")
    )
    
    akhir_bulan_asli <- tanggal_terakhir ==
      (as.Date(format(tanggal_terakhir + 1, "%Y-%m-01")) - 1)
    
    tanggal_bulanan <- vapply(
      seq_len(h),
      function(i) {
        
        bulan_total <-
          as.integer(format(tanggal_terakhir, "%Y")) * 12 +
          as.integer(format(tanggal_terakhir, "%m")) - 1 + i
        
        tahun_baru <- bulan_total %/% 12
        bulan_baru <- bulan_total %% 12 + 1
        
        awal_bulan <- as.Date(
          sprintf("%04d-%02d-01", tahun_baru, bulan_baru)
        )
        
        awal_bulan_selanjutnya <- if (bulan_baru == 12) {
          as.Date(sprintf("%04d-01-01", tahun_baru + 1))
        } else {
          as.Date(sprintf(
            "%04d-%02d-01",
            tahun_baru, bulan_baru + 1
          ))
        }
        
        hari_terakhir <- as.integer(
          awal_bulan_selanjutnya - awal_bulan
        )
        
        hari_tujuan <- if (
          tanggal_terakhir ==
          (as.Date(format(tanggal_terakhir + 1, "%Y-%m-01")) - 1)
        ) {
          hari_terakhir
        } else {
          min(hari_asli, hari_terakhir)
        }
        
        as.numeric(awal_bulan + hari_tujuan - 1)
      },
      numeric(1)
    )
    
    as.Date(tanggal_bulanan, origin = "1970-01-01")
  }
  
  # 6. Meramalkan satu komoditas
  ramal_satu_komoditas <- function(harga, nama_komoditas) {
    
    harga_valid <- harga[is.finite(harga)]
    
    if (length(harga_valid) < 3L) {
      stop(
        "Data harga komoditas '", nama_komoditas,
        "' kurang dari tiga observasi valid.",
        call. = FALSE
      )
    }
    
    if (any(harga_valid < 0)) {
      stop(
        "Harga komoditas '", nama_komoditas,
        "' mengandung nilai negatif.",
        call. = FALSE
      )
    }
    
    ramalan <- .ramal_ses_holt(
      x = harga_valid,
      h = h,
      method = method,
      alpha = alpha,
      beta = beta,
      batas_bawah_nol = TRUE
    )
    
    data.frame(
      komoditas = nama_komoditas,
      periode = seq_len(h),
      ramalan_harga = ramalan,
      stringsAsFactors = FALSE
    )
  }
  
  # 7. Meramalkan seluruh komoditas
  hasil_list <- lapply(
    kolom_komoditas,
    function(nama) {
      ramal_satu_komoditas(
        harga = data_harga[[nama]],
        nama_komoditas = nama
      )
    }
  )
  
  hasil_ramalan <- do.call(rbind, hasil_list)
  rownames(hasil_ramalan) <- NULL
  
  # 8. Menambahkan tanggal ramalan
  tanggal_ramalan <- buat_tanggal_ramalan(
    tanggal = tanggal,
    h = h,
    frequency = frequency
  )
  
  hasil_ramalan$tanggal <- tanggal_ramalan[
    hasil_ramalan$periode
  ]
  
  hasil_ramalan <- hasil_ramalan[
    ,
    c("tanggal", "komoditas", "periode", "ramalan_harga")
  ]
  
  # 9. Membuat ringkasan ramalan
  ringkasan <- do.call(
    rbind,
    lapply(kolom_komoditas, function(nama) {
      
      sub <- hasil_ramalan[
        hasil_ramalan$komoditas == nama,
        ,
        drop = FALSE
      ]
      
      data.frame(
        komoditas = nama,
        ramalan_periode_pertama = sub$ramalan_harga[1],
        ramalan_periode_terakhir =
          sub$ramalan_harga[nrow(sub)],
        rata_rata_ramalan = mean(sub$ramalan_harga),
        stringsAsFactors = FALSE
      )
    })
  )
  
  rownames(ringkasan) <- NULL
  
  # 10. Visualisasi satu komoditas
  if (plot) {
    
    nama_plot <- kolom_komoditas[1]
    harga_plot <- data_harga[[nama_plot]]
    
    ramalan_plot <- hasil_ramalan[
      hasil_ramalan$komoditas == nama_plot,
      ,
      drop = FALSE
    ]
    
    plot(
      tanggal,
      harga_plot,
      type = "l",
      xlab = "Tanggal",
      ylab = "Harga",
      main = paste("Ramalan Harga", nama_plot),
      xlim = range(c(tanggal, ramalan_plot$tanggal)),
      ylim = range(
        c(harga_plot, ramalan_plot$ramalan_harga),
        na.rm = TRUE
      )
    )
    
    lines(
      ramalan_plot$tanggal,
      ramalan_plot$ramalan_harga,
      lty = 2,
      lwd = 2
    )
    
    points(
      ramalan_plot$tanggal,
      ramalan_plot$ramalan_harga,
      pch = 19
    )
    
    legend(
      "topleft",
      legend = c("Harga aktual", "Harga ramalan"),
      lty = c(1, 2),
      pch = c(NA, 19),
      bty = "n"
    )
  }
  
  # 11. Mengembalikan hasil
  output <- list(
    forecasts = hasil_ramalan,
    summary = ringkasan,
    method = method,
    horizon = h,
    alpha = alpha,
    beta = beta,
    frequency = frequency
  )
  
  class(output) <- "pangan_forecast"
  
  return(output)
}
