# ================================================================
# IRTcompass - helpers.R
# Helper umum: deteksi jenis data, ringkasan, konversi theta.
# ================================================================


# ================================================================
# 4. FUNGSI HELPER UMUM
# ================================================================

# Deteksi jenis data dengan perbaikan Edge Case
detect_data_type <- function(data) {
  categories_per_item <- apply(data, 2, function(x) length(unique(na.omit(x))))
  
  if (any(categories_per_item < 2)) {
    warning("Ada butir soal dengan variasi jawaban < 2 (konstan/semua responden jawab sama).")
  }
  
  unique_vals <- sort(unique(unlist(data), na.rm = TRUE))
  max_categories <- max(categories_per_item)
  min_categories <- min(categories_per_item)
  
  if (max_categories == 2 && all(unique_vals %in% c(0, 1))) {
    return("Dikotomus")
  }
  
  if (min_categories == 2 && max_categories > 2) {
    return("Mixed-format")
  }
  
  if (min_categories > 2) {
    return("Politomus")
  }
  
  return("Mixed-format")
}

# Hitung ringkasan dataset
summarize_dataset <- function(data, filename = "") {
  n_peserta <- nrow(data)
  n_butir <- ncol(data)
  n_sel <- n_peserta * n_butir
  n_missing <- sum(is.na(data))
  pct_missing <- round(n_missing / n_sel * 100, 2)
  
  data.frame(
    Informasi = c("Nama File", "Jumlah Peserta", "Jumlah Butir",
                  "Jumlah Sel Data", "Missing Value", "Persentase Missing"),
    Nilai = c(filename, n_peserta, n_butir, n_sel,
              n_missing, paste0(pct_missing, " %"))
  )
}

# Deteksi butir dikotomus dan politomus pada mixed-format
detect_mixed_items <- function(data) {
  n_categories <- apply(data, 2, function(x) length(unique(na.omit(x))))
  
  list(
    dikotomus = names(which(n_categories == 2)),
    politomus = names(which(n_categories > 2)),
    n_dikotomus = sum(n_categories == 2),
    n_politomus = sum(n_categories > 2)
  )
}

# Konversi Theta ke Skor (Mendukung Vector/Unidimensi & Matrix/Multidimensi)
convert_theta_to_score <- function(theta, min_score = 0, max_score = 100,
                                   theta_min = NULL, theta_max = NULL) {

  resolve_range <- function(col, fallback_min, fallback_max) {
    lo <- if (!is.null(theta_min) && is.finite(theta_min)) theta_min else fallback_min
    hi <- if (!is.null(theta_max) && is.finite(theta_max)) theta_max else fallback_max
    c(lo, hi)
  }

  # Jika theta berupa Matrix/DataFrame (Untuk MIRT Multidimensi)
  if (is.matrix(theta) || is.data.frame(theta)) {
    res <- apply(theta, 2, function(col) {
      obs_min <- min(col, na.rm = TRUE); obs_max <- max(col, na.rm = TRUE)
      rng <- resolve_range(col, obs_min, obs_max)
      t_min <- rng[1]; t_max <- rng[2]
      if (t_max == t_min) return(rep(mean(c(min_score, max_score)), length(col)))

      score <- min_score + (col - t_min) / (t_max - t_min) * (max_score - min_score)
      score <- pmin(pmax(score, min(min_score, max_score)), max(min_score, max_score))
      return(round(score, 2))
    })
    return(as.data.frame(res))
  }

  # Jika theta berupa Vector (Untuk Unidimensi)
  obs_min <- min(theta, na.rm = TRUE)
  obs_max <- max(theta, na.rm = TRUE)
  rng <- resolve_range(theta, obs_min, obs_max)
  theta_min_v <- rng[1]; theta_max_v <- rng[2]

  if (theta_max_v == theta_min_v) {
    return(rep(mean(c(min_score, max_score)), length(theta)))
  }

  score <- min_score + (theta - theta_min_v) / (theta_max_v - theta_min_v) * (max_score - min_score)
  score <- pmin(pmax(score, min(min_score, max_score)), max(min_score, max_score))
  return(round(score, 2))

}
