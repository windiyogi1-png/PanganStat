
.label_kekuatan_hubungan <- function(
    r,
    batas_sedang = 0.40,
    batas_kuat = 0.70
) {
  if (!is.numeric(r)) {
    stop("r harus berupa nilai numerik.", call. = FALSE)
  }
  
  if (
    length(batas_sedang) != 1L ||
    length(batas_kuat) != 1L ||
    !is.finite(batas_sedang) ||
    !is.finite(batas_kuat) ||
    batas_sedang < 0 ||
    batas_kuat > 1 ||
    batas_sedang >= batas_kuat
  ) {
    stop("Batas kategori kekuatan hubungan tidak valid.",
         call. = FALSE)
  }
  
  hasil <- rep(NA_character_, length(r))
  valid <- is.finite(r) & abs(r) <= 1
  nilai <- abs(r[valid])
  
  hasil[valid] <- ifelse(
    nilai >= batas_kuat,
    "Kuat",
    ifelse(
      nilai >= batas_sedang,
      "Sedang",
      "Lemah"
    )
  )
  
  hasil
}
