
.ke_numerik <- function(x,
                        decimal_mark = ",",
                        thousands_mark = ".") {
  
  if (is.factor(x)) {
    x <- as.character(x)
  }
  
  if (is.numeric(x)) {
    return(as.numeric(x))
  }
  
  teks <- trimws(as.character(x))
  hilang <- is.na(x) | teks %in% c("", "-")
  teks[hilang] <- NA_character_
  
  if (!decimal_mark %in% c(",", ".")) {
    stop("decimal_mark harus ',' atau '.'.")
  }
  
  if (!thousands_mark %in% c(",", ".", "")) {
    stop("thousands_mark harus ',', '.', atau ''.")
  }
  
  if (thousands_mark != "" &&
      decimal_mark == thousands_mark) {
    stop("Pemisah ribuan dan desimal tidak boleh sama.")
  }
  
  if (thousands_mark != "") {
    teks <- gsub(thousands_mark, "", teks, fixed = TRUE)
  }
  
  if (decimal_mark != ".") {
    teks <- gsub(decimal_mark, ".", teks, fixed = TRUE)
  }
  
  hasil <- suppressWarnings(as.numeric(teks))
  gagal <- !hilang & is.na(hasil)
  
  if (any(gagal)) {
    warning(
      sum(gagal),
      " nilai gagal dikonversi menjadi angka.",
      call. = FALSE
    )
  }
  
  hasil
}
