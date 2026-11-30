
.baca_tanggal <- function(x,
                          format = NULL,
                          min_year = 1900L,
                          max_year = 2100L) {
  
  if (is.null(x)) {
    stop("Input tanggal tidak boleh NULL.", call. = FALSE)
  }
  
  if (inherits(x, "Date")) {
    hasil <- x
  } else {
    teks <- trimws(as.character(x))
    teks[teks == ""] <- NA_character_
    
    if (!is.null(format)) {
      hasil <- as.Date(teks, format = format)
    } else {
      iso <- !is.na(teks) &
        grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", teks)
      
      hasil <- as.Date(
        rep(NA_character_, length(teks))
      )
      
      hasil[iso] <- as.Date(
        teks[iso],
        format = "%Y-%m-%d"
      )
      
      format_lain <- !is.na(teks) & !iso
      
      if (any(format_lain)) {
        stop(
          paste0(
            "Format tanggal tidak dikenali atau ambigu. ",
            "Gunakan format ISO YYYY-MM-DD atau ubah kolom tanggal ",
            "menjadi Date terlebih dahulu, misalnya ",
            "as.Date(x, format = '%d/%m/%Y')."
          ),
          call. = FALSE
        )
      }
    }
  }
  
  tahun <- as.integer(format(hasil, "%Y"))
  
  tahun_tidak_valid <- !is.na(hasil) &
    (tahun < min_year | tahun > max_year)
  
  if (any(tahun_tidak_valid)) {
    stop(
      "Tanggal menghasilkan tahun di luar rentang yang diizinkan.",
      call. = FALSE
    )
  }
  
  if (any(!is.na(x) & is.na(hasil))) {
    stop(
      "Ada tanggal yang gagal diparsing. Periksa format tanggal.",
      call. = FALSE
    )
  }
  
  hasil
}
