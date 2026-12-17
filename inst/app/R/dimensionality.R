# ================================================================
# 3S IRT - dimensionality.R
# Uji kelayakan dimensi untuk IRT: MAP -> EVR -> ECV -> DETECT,
# disertai scree plot & Horn's parallel analysis.
# ================================================================

# Parallel analysis (Horn, 1965): distribusi eigenvalue acak dari matriks
# korelasi data tidak berkorelasi berukuran N x k (normal baku), diulang
# B kali; ambang per peringkat adalah persentil ke-95.
.dim_parallel_eigenvalues <- function(N, k, B = 100L) {
  N <- suppressWarnings(as.integer(N)); k <- suppressWarnings(as.integer(k))
  B <- suppressWarnings(as.integer(B))
  if (length(N) != 1L || length(k) != 1L || length(B) != 1L ||
      !is.finite(N) || !is.finite(k) || !is.finite(B) || N < 3L || k < 2L || B < 1L)
    return(NULL)
  evs <- replicate(B, {
    x <- matrix(stats::rnorm(N * k), nrow = N, ncol = k)
    eigen(stats::cor(x), symmetric = TRUE, only.values = TRUE)$values
  })
  evs <- tryCatch(as.matrix(evs), error = function(e) NULL)
  if (is.null(evs) || nrow(evs) != k) return(NULL)
  list(
    mean = rowMeans(evs),
    p95 = apply(evs, 1, function(z) stats::quantile(z, probs = 0.95, names = FALSE)),
    n_rep = B, N = N
  )
}

# Indeks DETECT eksploratori (Stout, Habing, Douglas, & Kim, 1996; Zhang &
# Stout, 1999) via sirt::expl.detect. Secara teori:
# - butir diskalakan ke [0,1] per butir agar kovarians kondisional sebanding
#   lintas format dikotomus/politomus (DETECT mentah sebanding hanya untuk
#   butir 0/1);
# - conditioning pada skor total dengan smoothing nonparametrik (mode
#   default sirt, skor distandardisasi internal) — kovarians kondisional
#   diharapkan negatif pada data unidimensi dengan independensi lokal;
# - partisi eksploratori 2 klaster Ward adalah uji dua-kelompok yang
#   menjadi target DETECT; nilai yang dipakai adalah DETECT.est untuk
#   partisi itu (bukan maksimum atas seluruh vektor keluaran, yang
#   memuat ASSI/RATIO/MADCOV100/MCOV100);
# - seluruh baris lengkap dipakai (N.est = N) agar hasil deterministik dan
#   tidak bergantung pada split-sample acak.
# Bila sirt tidak terpasang / data lengkap kurang / butir < 4, DETECT
# dikembalikan NA dengan catatan — pemanggil jatuh ke matriks MAP-EVR-ECV.
.dim_detect <- function(data, seed = 12345L) {
  base <- list(available = FALSE, detect = NA_real_, assi = NA_real_,
               ratio = NA_real_, level = NA_integer_,
               classification = NA_character_, n_items_used = 0L,
               n_complete = 0L, note = "")
  if (!requireNamespace("sirt", quietly = TRUE)) {
    base$note <- "Paket sirt tidak terpasang; indeks DETECT tidak dihitung."
    return(base)
  }
  d <- tryCatch(as.data.frame(data), error = function(e) NULL)
  if (is.null(d) || ncol(d) < 2L) { base$note <- "Data tidak cukup untuk DETECT."; return(base) }
  d[] <- lapply(d, function(x) suppressWarnings(as.numeric(x)))
  cc <- d[stats::complete.cases(d), , drop = FALSE]
  base$n_complete <- nrow(cc)
  if (nrow(cc) < 30L) {
    base$note <- "Kasus lengkap kurang dari 30; DETECT tidak dihitung."
    return(base)
  }
  keep <- vapply(cc, function(x) {
    r <- range(x); is.finite(r[1]) && is.finite(r[2]) && r[2] > r[1]
  }, logical(1))
  cc <- cc[, keep, drop = FALSE]
  base$n_items_used <- ncol(cc)
  if (ncol(cc) < 4L) {
    base$note <- "Kurang dari 4 butir bervariasi setelah kasus lengkap; DETECT tidak dihitung."
    return(base)
  }
  cc01 <- as.data.frame(lapply(cc, function(x) {
    r <- range(x); (x - r[1]) / (r[2] - r[1])
  }))
  score <- rowSums(cc01)
  f <- tempfile(fileext = ".pdf")
  dev_open <- tryCatch({ grDevices::pdf(f); TRUE }, error = function(e) FALSE)
  res <- tryCatch({
    utils::capture.output(det_res <- sirt::expl.detect(
      data = cc01, score = score, nclusters = 2L,
      N.est = nrow(cc01), seed = seed))
    det_res
  }, error = function(e) e)
  if (isTRUE(dev_open)) tryCatch({
    while (grDevices::dev.cur() > 1L) grDevices::dev.off()
    unlink(f)
  }, error = function(e) NULL)
  if (inherits(res, "error")) {
    base$note <- paste0("DETECT gagal dihitung: ", conditionMessage(res))
    return(base)
  }
  m <- res$detect.unweighted
  val <- tryCatch(suppressWarnings(as.numeric(m[1, "DETECT.est"])), error = function(e) NA_real_)
  if (length(val) != 1L || !is.finite(val)) {
    base$note <- "DETECT gagal dihitung: nilai DETECT.est tidak terbaca."
    return(base)
  }
  base$available <- TRUE
  base$detect <- val
  base$assi <- tryCatch(suppressWarnings(as.numeric(m[1, "ASSI.est"])), error = function(e) NA_real_)
  base$ratio <- tryCatch(suppressWarnings(as.numeric(m[1, "RATIO.est"])), error = function(e) NA_real_)
  base$level <- if (val < 0.20) 1L else if (val <= 0.40) 2L else 3L
  base$classification <- if (val < 0.20) "Essential unidimensionality"
    else if (val <= 0.40) "Weak multidimensionality"
    else if (val <= 1.00) "Moderate multidimensionality"
    else "Strong multidimensionality"
  base
}

# Matriks keputusan 24 kombinasi: MAP (1 vs >1) x EVR (>=3) x ECV (>=0,70)
# x DETECT (3 tingkat). Aman (irt_safe) mengikuti rekomendasi barisnya:
# TRUE hanya bila rekomendasi secara eksplisit melanjutkan ke 1D-IRT.
.dim_verdict_24 <- function(is_map, is_evr, is_ecv, detect_level) {
  key <- paste0(ifelse(isTRUE(is_map), "1", "0"), ifelse(isTRUE(is_evr), "1", "0"),
                ifelse(isTRUE(is_ecv), "1", "0"), as.integer(detect_level))
  tab <- list(
    "1111" = c("Strictly Unidimensional", "success", "TRUE", "Gunakan 1D-IRT", "Use 1D-IRT", "1"),
    "1112" = c("Essentially Unidimensional", "success", "TRUE", "Gunakan 1D-IRT", "Use 1D-IRT", "2"),
    "1113" = c("Ambiguous (IRT Conflict)", "warning", "FALSE", "Uji Bifactor vs 1D-IRT", "Test Bifactor vs 1D-IRT", "3"),
    "1101" = c("Essentially Unidimensional", "info", "TRUE", "Gunakan 1D-IRT", "Use 1D-IRT", "4"),
    "1102" = c("Tending Unidimensional", "info", "FALSE", "Cek Bifactor IRT", "Check Bifactor IRT", "5"),
    "1103" = c("Tending Multidimensional", "warning", "FALSE", "Gunakan MIRT", "Use MIRT", "6"),
    "1011" = c("Essentially Unidimensional", "info", "TRUE", "Gunakan 1D-IRT", "Use 1D-IRT", "7"),
    "1012" = c("Tending Unidimensional", "info", "FALSE", "Cek Bifactor IRT", "Check Bifactor IRT", "8"),
    "1013" = c("Tending Multidimensional", "warning", "FALSE", "Gunakan MIRT", "Use MIRT", "9"),
    "1001" = c("Essentially Unidimensional", "info", "TRUE", "Gunakan 1D-IRT", "Use 1D-IRT", "10"),
    "1002" = c("Tending Multidimensional", "warning", "FALSE", "Gunakan MIRT / Bifactor", "Use MIRT / Bifactor", "11"),
    "1003" = c("Tending Multidimensional (Strong)", "danger", "FALSE", "Wajib MIRT", "MIRT required", "12"),
    "0111" = c("Essentially Unidimensional", "info", "TRUE", "Gunakan 1D-IRT (Abaikan MAP)", "Use 1D-IRT (Ignore MAP)", "13"),
    "0112" = c("Tending Unidimensional", "info", "FALSE", "Gunakan 1D-IRT atau Bifactor", "Use 1D-IRT or Bifactor", "14"),
    "0113" = c("Tending Multidimensional", "warning", "FALSE", "Gunakan MIRT", "Use MIRT", "15"),
    "0101" = c("Ambiguous (Bifactor Candidate)", "warning", "FALSE", "Uji Bifactor IRT", "Test Bifactor IRT", "16"),
    "0102" = c("Tending Multidimensional", "warning", "FALSE", "Gunakan MIRT", "Use MIRT", "17"),
    "0103" = c("Multidimensional", "danger", "FALSE", "Wajib MIRT", "MIRT required", "18"),
    "0011" = c("Ambiguous (Bifactor Candidate)", "warning", "FALSE", "Uji Bifactor IRT", "Test Bifactor IRT", "19"),
    "0012" = c("Tending Multidimensional", "warning", "FALSE", "Gunakan MIRT", "Use MIRT", "20"),
    "0013" = c("Multidimensional", "danger", "FALSE", "Wajib MIRT", "MIRT required", "21"),
    "0001" = c("Ambiguous (Total Conflict)", "warning", "FALSE", "Bandingkan fit 1D vs MIRT", "Compare 1D vs MIRT fit", "22"),
    "0002" = c("Multidimensional", "danger", "FALSE", "Wajib MIRT", "MIRT required", "23"),
    "0003" = c("Strictly Multidimensional", "danger", "FALSE", "Wajib MIRT", "MIRT required", "24")
  )
  v <- tab[[key]]
  if (is.null(v)) return(NULL)
  list(status = v[1], badge = v[2],
       color = switch(v[2], success = "green", info = "yellow",
                      warning = "orange", danger = "red", "yellow"),
       irt_safe = identical(v[3], "TRUE"),
       recommendation = v[4], recommendation_en = v[5],
       rule_id = suppressWarnings(as.integer(v[6])))
}

#' Check dimensionality for unidimensional IRT
#'
#' Runs the recommended pipeline to assess whether item responses
#' are suitable for unidimensional IRT calibration:
#' \enumerate{
#'   \item Velicer's Minimum Average Partial (MAP) test (stopping rule);
#'   \item Eigenvalue Ratio (EVR; Reckase, 1979);
#'   \item Explained Common Variance (ECV; Reise et al., 2013);
#'   \item DETECT index (Stout et al., 1996; Zhang & Stout, 1999), computed
#'     via \code{sirt::expl.detect} when the \pkg{sirt} package is available;
#'   \item Horn's parallel analysis (descriptive, for the scree plot).
#' }
#' The final verdict uses the 24-combination decision matrix over
#' MAP/EVR/ECV/DETECT when DETECT is available and falls back to the
#' 8-combination MAP/EVR/ECV matrix otherwise. ECV passes at >= 0.70.
#' For dichotomous data a tetrachoric correlation matrix is used, and for
#' polytomous data a polychoric correlation matrix; if that fails, Pearson
#' correlations are used as a fallback.
#'
#' @param data A data frame or matrix of item responses.
#' @param n_factors_max Maximum number of factors to consider for the MAP
#'   criterion. Defaults to \code{min(8, ncol(data) - 1)}.
#' @param seed Seed for the (deterministic) parallel analysis and DETECT.
#' @param n_parallel Number of random replications for parallel analysis.
#' @param use_detect Whether to compute the DETECT index (requires \pkg{sirt}).
#'
#' @return A list with the results of the steps and a final verdict
#'   (\code{status}, \code{color}, \code{badge}, \code{irt_safe},
#'   \code{explanation}, \code{recommendation}).
#' @export
check_dimensionality <- function(data, n_factors_max = NULL, seed = 12345L,
                                 n_parallel = 100L, use_detect = TRUE) {
  # RNG lokal: parallel analysis & DETECT deterministik tanpa mengganggu
  # keadaan RNG pemanggil (sesi aplikasi memakai seed-nya sendiri).
  if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    .old_seed <- get(".Random.seed", envir = .GlobalEnv)
    on.exit(assign(".Random.seed", .old_seed, envir = .GlobalEnv), add = TRUE)
  } else {
    on.exit(if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  }
  set.seed(seed)
  data <- as.data.frame(data)
  k <- ncol(data)
  if (k < 3) stop("Dibutuhkan minimal 3 butir untuk uji dimensi.")

  vals <- unlist(data)
  vals <- vals[!is.na(vals)]
  is_dicho <- length(unique(vals)) <= 2 && all(vals %in% c(0, 1))

  # --- Matriks korelasi (tetrachoric / polychoric, fallback Pearson) ---
  rho <- tryCatch({
    if (is_dicho) psych::tetrachoric(data)$rho else psych::polychoric(data)$rho
  }, error = function(e) NULL)
  if (is.null(rho) || any(!is.finite(rho))) {
    rho <- tryCatch(stats::cor(data, use = "pairwise.complete.obs"),
                    error = function(e) NULL)
  }
  if (is.null(rho)) stop("Gagal menghitung matriks korelasi.")

  # --- Tahap 1: Velicer's MAP (stopping rule) ---
  nv <- if (is.null(n_factors_max)) min(8, k - 1) else min(n_factors_max, k - 1)
  vss <- tryCatch(psych::VSS(data, n = nv, plot = FALSE, rotate = "none"),
                  error = function(e) NULL)
  map_vals <- if (!is.null(vss)) as.numeric(vss$map) else numeric(0)
  m_min <- if (length(map_vals) > 0) which.min(map_vals) else NA_integer_
  map_min_value <- if (length(map_vals) > 0) map_vals[m_min] else NA_real_
  is_map <- !is.na(m_min) && m_min == 1

  # --- Tahap 2: Eigenvalue Ratio (EVR) ---
  ev <- eigen(rho, symmetric = TRUE, only.values = TRUE)$values
  evr <- if (length(ev) >= 2) ev[1] / ev[2] else NA_real_
  is_evr <- !is.na(evr) && evr >= 3.0

  # --- Tahap 3: Explained Common Variance (ECV, EFA PAF, minimal 2 faktor) ---
  nfac <- max(2, if (!is.na(m_min)) m_min else 2)
  nfac <- min(nfac, k - 1)
  ecv <- NA_real_
  if (nfac >= 2) {
    fa <- tryCatch(psych::fa(rho, nfactors = nfac, rotate = "none", fm = "pa"),
                   error = function(e) NULL)
    if (!is.null(fa)) {
      L <- unclass(fa$loadings)
      ss <- colSums(L^2)
      if (sum(ss) > 0) ecv <- ss[1] / sum(ss)
    }
  }
  is_ecv <- !is.na(ecv) && ecv >= 0.70

  # --- Tahap pendukung: Horn's parallel analysis (scree) ---
  n_cc <- sum(stats::complete.cases(data))
  par <- .dim_parallel_eigenvalues(if (is.finite(n_cc) && n_cc >= 10L) n_cc else nrow(data),
                                   length(ev), n_parallel)
  n_pa <- if (!is.null(par)) sum(ev > par$p95) else NA_integer_

  # --- Tahap 4: DETECT (kovarians kondisional nonparametrik) ---
  det <- if (isTRUE(use_detect)) .dim_detect(data, seed = seed)
    else list(available = FALSE, detect = NA_real_, assi = NA_real_,
              ratio = NA_real_, level = NA_integer_,
              classification = NA_character_, n_items_used = 0L,
              n_complete = 0L, note = "DETECT diminta tidak dihitung.")

  # --- Matriks keputusan (ECV, EVR, MAP) ---
  key <- paste0(ifelse(is_ecv, "1", "0"), ifelse(is_evr, "1", "0"),
                ifelse(is_map, "1", "0"))
  verdicts <- list(
    "111" = c("Strictly Unidimensional", "green", "TRUE",
              "Asumsi unidimensionalitas terpenuhi secara ketat; estimasi model unidimensi dapat dilanjutkan."),
    "101" = c("Essentially Unidimensional", "green", "TRUE",
              "Asumsi unidimensionalitas esensial terpenuhi; potensi bias parameter akibat dimensi sekunder dapat diabaikan untuk keperluan estimasi unidimensi."),
    "110" = c("Essential with Minor Residual", "yellow", "TRUE",
              "Unidimensionalitas esensial terpenuhi dengan residu minor; independensi lokal antarbutir perlu diperiksa, misalnya melalui statistik Q3."),
    "100" = c("Borderline / Bifactor Indicated", "yellow", "TRUE",
              "Hasil berada pada batas (borderline); model bifaktor atau pemisahan subskala patut dipertimbangkan sebelum penskoran unidimensi diterapkan."),
    "011" = c("Weak Dominance", "yellow", "TRUE",
             "Pola menunjukkan dominasi lemah faktor pertama; daya beda butir yang rendah perlu ditelaah karena dapat melemahkan bukti unidimensionalitas."),
    "001" = c("Multidimensional Tendency", "orange", "FALSE",
              "Kecenderungan multidimensional terindikasi; struktur dimensionalitas perlu dikonfirmasi, misalnya melalui CFA, sebelum model unidimensi diterapkan."),
    "010" = c("Inconclusive", "red", "FALSE",
              "Bukti tidak konklusif dan data tidak stabil; analisis eksploratori perlu diulang dengan data atau spesifikasi yang lebih memadai."),
    "000" = c("Strictly Multidimensional", "red", "FALSE",
              "Unidimensionalitas tidak terpenuhi; model multidimensi atau penskoran terpisah per subskala diperlukan.")
  )
  vd <- verdicts[[key]]
  if (is.null(vd)) vd <- c("Tidak dapat disimpulkan", "yellow", "FALSE", "Periksa data.")
  rec_en_map <- c(
    "Strictly Unidimensional" = "Use 1D-IRT",
    "Essentially Unidimensional" = "Use 1D-IRT",
    "Essential with Minor Residual" = "Use 1D-IRT; check local independence (e.g., Q3)",
    "Borderline / Bifactor Indicated" = "Test a bifactor model or split subscales before unidimensional scoring",
    "Weak Dominance" = "Examine low-discrimination items; confirm the structure before unidimensional scoring",
    "Multidimensional Tendency" = "Confirm the dimensional structure (e.g., CFA) before applying a unidimensional model",
    "Inconclusive" = "Repeat the exploratory analysis with more adequate data or specifications",
    "Strictly Multidimensional" = "Use a multidimensional model or score subscales separately"
  )
  # Bila DETECT tersedia, vonis memakai matriks 24 kombinasi; bila tidak,
  # cadangan matriks 8 kombinasi di atas tetap berlaku persis seperti lama.
  vd24 <- if (isTRUE(det$available) && is.finite(det$level))
    .dim_verdict_24(is_map, is_evr, is_ecv, det$level) else NULL
  if (!is.null(vd24)) {
    verdict <- list(status = vd24$status, color = vd24$color, badge = vd24$badge,
                    irt_safe = vd24$irt_safe, recommendation = vd24$recommendation,
                    recommendation_en = vd24$recommendation_en,
                    rule_id = vd24$rule_id, rule_basis = "24 (MAP-EVR-ECV-DETECT)")
  } else {
    verdict <- list(status = vd[1],
                    color = vd[2],
                    badge = switch(vd[2], green = "success", yellow = "info",
                                   orange = "warning", red = "danger", "info"),
                    irt_safe = identical(vd[3], "TRUE"),
                    recommendation = vd[4],
                    recommendation_en = unname(rec_en_map[vd[1]] %||% vd[4]),
                    rule_id = NA_integer_, rule_basis = "8 (MAP-EVR-ECV)")
  }

  # --- Narasi otomatis ---
  fmt <- function(x, d = 3) if (is.na(x)) "NA" else formatC(x, format = "f", digits = d)
  explanation <- paste0(
    "Statistik MAP mencapai minimum pada faktor ke-", m_min, " (", fmt(map_min_value), "), ",
    if (is_map) "yang mendukung unidimensionalitas. " else "yang mengindikasikan adanya dimensi tambahan. ",
    "Rasio eigenvalue (EVR) sebesar ", fmt(evr),
    if (is_evr) " berada pada atau melampaui acuan 3,00, yang menunjukkan dominasi faktor pertama yang kuat. "
    else " berada di bawah acuan 3,00, yang menunjukkan bahwa dimensi sekunder masih bersaing dengan faktor pertama. ",
    "ECV sebesar ", fmt(ecv),
    if (is_ecv) " memenuhi acuan 0,70, yang menunjukkan bahwa varians bersama didominasi oleh faktor pertama."
    else " belum memenuhi acuan 0,70, yang menunjukkan bahwa varians bersama masih tersebar antar dimensi."
  )
  if (!is_evr && is_ecv) {
    explanation <- paste0(explanation,
      " Meskipun dimensi sekunder terdeteksi, dominasi faktor pertama pada varians bersama menunjukkan bahwa estimasi unidimensi tetap dapat dipertimbangkan.")
  }
  if (!is_ecv && !is.na(m_min) && m_min > 1) {
    explanation <- paste0(explanation,
      " Secara keseluruhan, bukti yang tersedia menunjukkan bahwa asumsi unidimensionalitas tidak terpenuhi.")
  }
  if (is.finite(det$detect)) {
    kelas_id <- switch(det$classification,
      "Essential unidimensionality" = "unidimensionalitas esensial",
      "Weak multidimensionality" = "multidimensionalitas lemah",
      "Moderate multidimensionality" = "multidimensionalitas moderat",
      "Strong multidimensionality" = "multidimensionalitas kuat",
      "tergolong di luar kisaran klasifikasi DETECT")
    explanation <- paste0(explanation,
      " Indeks DETECT sebesar ", fmt(det$detect),
      " tergolong ", kelas_id,
      ", sebagai konfirmasi berbasis kovarians kondisional nonparametrik (Stout et al., 1996; Zhang & Stout, 1999).")
  } else if (isTRUE(use_detect) && nzchar(det$note %||% "")) {
    explanation <- paste0(explanation, " Indeks DETECT tidak tersedia: ", det$note)
  }
  if (is.finite(n_pa)) {
    explanation <- paste0(explanation,
      " Analisis paralel Horn menyarankan ", n_pa,
      " faktor berdasarkan eigenvalue empiris yang melampaui ambang simulasi persentil ke-95.")
  }

  list(
    step_0_parallel = list(
      method = "Horn's Parallel Analysis (95th percentile)",
      eigenvalues = round(ev, 4),
      parallel_mean = if (!is.null(par)) round(par$mean, 4) else rep(NA_real_, length(ev)),
      parallel_95 = if (!is.null(par)) round(par$p95, 4) else rep(NA_real_, length(ev)),
      n_factors_pa = n_pa,
      n_rep = if (!is.null(par)) par$n_rep else 0L,
      N = if (!is.null(par)) par$N else NA_integer_
    ),
    scree = list(
      eigenvalues = round(ev, 4),
      parallel_95 = if (!is.null(par)) round(par$p95, 4) else rep(NA_real_, length(ev)),
      n_factors_pa = n_pa
    ),
    step_1_map = list(
      method = "Velicer's Minimum Average Partial",
      map_values = round(map_vals, 4),
      m_min = m_min,
      map_min_value = round(map_min_value, 4),
      is_unidimensional = is_map,
      status = if (is_map) "pass" else "warning"
    ),
    step_2_evr = list(
      method = "Eigenvalue Ratio (Reckase, 1979)",
      eigenvalue_1 = round(ev[1], 3),
      eigenvalue_2 = if (length(ev) >= 2) round(ev[2], 3) else NA_real_,
      evr = round(evr, 3),
      threshold = 3.0,
      is_dominant = is_evr,
      status = if (is_evr) "pass" else "warning"
    ),
    step_3_ecv = list(
      method = "Explained Common Variance (Reise et al., 2013)",
      ecv_value = round(ecv, 3),
      threshold = 0.70,
      is_essential = is_ecv,
      status = if (is_ecv) "pass" else "warning"
    ),
    step_4_detect = list(
      method = "DETECT (Stout et al., 1996; Zhang & Stout, 1999)",
      detect = if (is.finite(det$detect)) round(det$detect, 4) else NA_real_,
      assi = if (is.finite(det$assi)) round(det$assi, 4) else NA_real_,
      ratio = if (is.finite(det$ratio)) round(det$ratio, 4) else NA_real_,
      level = det$level,
      classification = det$classification,
      available = isTRUE(det$available),
      n_items_used = det$n_items_used,
      n_complete = det$n_complete,
      note = det$note %||% ""
    ),
    final_verdict = list(
      status = verdict$status,
      color = verdict$color,
      badge = verdict$badge,
      irt_safe = verdict$irt_safe,
      explanation = explanation,
      recommendation = verdict$recommendation,
      recommendation_en = verdict$recommendation_en,
      rule_id = verdict$rule_id,
      rule_basis = verdict$rule_basis,
      detect_level = det$level
    )
  )
}

# Scree plot + parallel analysis dari satu/berapa hasil check_dimensionality.
# `details` adalah daftar bernama hasil check_dimensionality (nama = dimensi).
build_scree_pa_plot <- function(details, l = "id") {
  en <- identical(l, "en")
  lab_emp <- if (en) "Empirical eigenvalue" else "Eigenvalue empiris"
  lab_par <- if (en) "Parallel threshold (95th pct.)" else "Ambang paralel (persentil ke-95)"
  lab_x <- if (en) "Component" else "Komponen"
  lab_y <- if (en) "Eigenvalue" else "Eigenvalue"
  if (is.null(details) || !length(details))
    details <- list()
  if (!is.null(details$step_0_parallel)) details <- list(Keseluruhan = details)
  rows <- list()
  for (nm in names(details)) {
    d <- details[[nm]]
    ev <- d$scree$eigenvalues %||% d$step_0_parallel$eigenvalues
    pp <- d$scree$parallel_95 %||% d$step_0_parallel$parallel_95
    if (is.null(ev) || !length(ev)) next
    if (length(pp) != length(ev)) pp <- rep(NA_real_, length(ev))
    rows[[length(rows) + 1L]] <- data.frame(
      Dimensi = if (en && identical(nm, "Keseluruhan")) "Overall" else nm,
      Komponen = seq_along(ev), Empiris = ev, Paralel95 = pp,
      stringsAsFactors = FALSE)
  }
  if (!length(rows)) {
    return(ggplot2::ggplot() +
             ggplot2::annotate("text", x = 0, y = 0,
                               label = if (en) "Scree plot unavailable" else "Scree plot tidak tersedia") +
             ggplot2::theme_minimal())
  }
  df <- do.call(rbind, rows)
  p <- ggplot2::ggplot(df, ggplot2::aes(x = Komponen)) +
    ggplot2::geom_line(ggplot2::aes(y = Empiris, color = "emp"), linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(y = Empiris, color = "emp"), size = 1.6) +
    ggplot2::geom_line(ggplot2::aes(y = Paralel95, color = "par"),
                       linetype = "dashed", linewidth = 0.8) +
    ggplot2::scale_color_manual(values = c(emp = "#2563eb", par = "#dc2626"),
                                breaks = c("emp", "par"),
                                labels = c(emp = lab_emp, par = lab_par),
                                name = NULL) +
    ggplot2::labs(x = lab_x, y = lab_y) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom",
                   panel.grid.minor = ggplot2::element_blank())
  if (length(unique(df$Dimensi)) > 1L)
    p <- p + ggplot2::facet_wrap(~Dimensi, scales = "free_y")
  p
}
