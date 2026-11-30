
# Validasi input bersama untuk peramalan
.validasi_peramalan <- function(
    data, date_col, commodities, method,
    h, alpha, beta, tanggal
) {
  if (!is.data.frame(data)) {
    stop("data harus berupa data.frame.", call. = FALSE)
  }
  
  if (length(method) != 1L || is.na(method) ||
      !method %in% c("ses", "holt")) {
    stop("method harus 'ses' atau 'holt'.", call. = FALSE)
  }
  
  if (length(h) != 1L || !is.numeric(h) ||
      is.na(h) || !is.finite(h) ||
      h < 1 || h != floor(h)) {
    stop("h harus berupa bilangan bulat minimal 1.",
         call. = FALSE)
  }
  
  if (length(alpha) != 1L || !is.numeric(alpha) ||
      is.na(alpha) || !is.finite(alpha) ||
      alpha <= 0 || alpha > 1) {
    stop("alpha harus lebih dari 0 hingga 1.",
         call. = FALSE)
  }
  
  if (length(beta) != 1L || !is.numeric(beta) ||
      is.na(beta) || !is.finite(beta) ||
      beta < 0 || beta > 1) {
    stop("beta harus antara 0 dan 1.",
         call. = FALSE)
  }
  
  if (anyNA(tanggal)) {
    stop("Ada tanggal yang tidak terbaca.",
         call. = FALSE)
  }
  
  if (anyDuplicated(tanggal)) {
    stop("Terdapat tanggal duplikat.",
         call. = FALSE)
  }
  
  tersedia <- setdiff(names(data), date_col)
  
  if (is.null(commodities)) {
    commodities <- tersedia
  } else {
    tidak_ada <- setdiff(commodities, tersedia)
    
    if (length(tidak_ada) > 0L) {
      stop(
        "Kolom komoditas tidak ditemukan: ",
        paste(tidak_ada, collapse = ", "),
        call. = FALSE
      )
    }
  }
  
  if (length(commodities) == 0L) {
    stop("Tidak ada kolom komoditas yang valid.",
         call. = FALSE)
  }
  
  commodities
}


# Peramalan SES/Holt bersama
.ramal_ses_holt <- function(
    x, h, method = "holt", alpha = 0.3, beta = 0.1,
    batas_bawah_nol = TRUE
) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  
  if (length(x) < 3L) {
    return(rep(NA_real_, h))
  }
  
  n <- length(x)
  level <- x[1]
  
  if (method == "ses") {
    for (i in 2:n) {
      level <- alpha * x[i] + (1 - alpha) * level
    }
    
    ramalan <- rep(level, h)
    
  } else {
    tren <- x[2] - x[1]
    
    for (i in 2:n) {
      level_lama <- level
      
      level <- alpha * x[i] +
        (1 - alpha) * (level + tren)
      
      tren <- beta * (level - level_lama) +
        (1 - beta) * tren
    }
    
    ramalan <- level + seq_len(h) * tren
  }
  
  if (batas_bawah_nol) {
    ramalan <- pmax(ramalan, 0)
  }
  
  as.numeric(ramalan)
}
