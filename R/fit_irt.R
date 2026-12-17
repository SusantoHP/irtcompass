# ================================================================
# IRTcompass - fit_irt.R
# Master fungsi estimasi IRT (unidimensi & multidimensi).
# ================================================================

# ================================================================
# 2. MASTER FUNGSI: IRT UNIDIMENSI
# ================================================================
# DESKRIPSI:
# Menangani seluruh model IRT Unidimensi (Dikotomus, Politomus, Mixed).
# 
# PANDUAN `itemtypes`:
# - 1 Nama (Seragam): "1PL", "2PL", "3PL", "graded", "gpcm", dll.
# - Array (Campuran): c("2PL", "graded", "gpcm", ...) -> Panjang harus = Jml Soal.
# ================================================================
fit_irt_unidim <- function(data,
                           itemtypes = "2PL",
                           use_prior = FALSE,
                           prior_a = c("lnorm", 0.4, 0.3),
                           prior_d = c("norm", 0, 2),
                           prior_g = c("beta", 5, 20),
                           prior_u = c("beta", 20, 2),
                           method = "EM",
                           technical = list(NCYCLES = 500)) {
  
  # Jika input berupa 1 nama model tunggal, duplikasi ke seluruh butir soal
  if (length(itemtypes) == 1) {
    itemtypes <- rep(itemtypes, ncol(data))
  }
  
  # Validasi panjang vektor itemtypes
  if (length(itemtypes) != ncol(data)) {
    stop("Panjang 'itemtypes' harus sama dengan jumlah kolom/butir soal pada data.")
  }
  
  # Standarisasi penamaan mirt (1PL pada mirt menggunakan sebutan 'Rasch')
  itemtypes[itemtypes == "1PL"] <- "Rasch"
  
  # Ambil struktur awal parameter dari mirt
  sv <- mirt(data, 1, itemtype = itemtypes, pars = "values")
  prior_col <- if ("prior.type" %in% names(sv)) "prior.type" else "prior_type"
  
  # Helper internal untuk menetapkan nilai prior
  set_prior <- function(sv, rows, spec) {
    sv[rows, prior_col] <- spec[1]
    sv[rows, "prior_1"] <- as.numeric(spec[2])
    sv[rows, "prior_2"] <- as.numeric(spec[3])
    sv
  }
  
  # Penerapan prior secara selektif berdasarkan parameter yang ada pada model
  if (use_prior) {
    if (any(sv$name == "a1")) sv <- set_prior(sv, sv$name == "a1" & sv$est, prior_a)
    
    d_rows <- grepl("^d", sv$name) & sv$est
    if (any(d_rows)) sv <- set_prior(sv, d_rows, prior_d)
    
    if (any(sv$name == "g")) sv <- set_prior(sv, sv$name == "g" & sv$est, prior_g)
    if (any(sv$name == "u")) sv <- set_prior(sv, sv$name == "u" & sv$est, prior_u)
  }
  
  # Running model IRT dengan mirt
  model <- mirt(data, 1, itemtype = itemtypes, pars = sv,
                method = method, technical = technical)
  
  return(model)
}

# ================================================================
# 3. MASTER FUNGSI: IRT MULTIDIMENSI
# ================================================================
# DESKRIPSI:
# Menangani MIRT (Eksploratori & Konfirmatori) serta (Kompensatori & Non-Komp).
#
# ATURAN:
# - mode = "eksploratori" -> `model` berupa ANGKA (misal: 2).
# - mode = "konfirmatori" -> `model` berupa SINTAKS (misal: "F1=1-5 \n F2=6-10").
# - interaction = "non-kompensatori" otomatis merubah model jadi PC2PL/PC3PL.
# ================================================================
fit_irt_multidim <- function(data,
                             model, 
                             mode = c("eksploratori", "konfirmatori"),
                             interaction = c("kompensatori", "non-kompensatori"),
                             itemtypes = "2PL",
                             use_prior = FALSE,
                             prior_a = c("norm", 1, 1), # Wajib NORM karena rotasi EFA bisa negatif
                             prior_d = c("norm", 0, 2),
                             prior_g = c("beta", 5, 20),
                             prior_u = c("beta", 20, 2),
                             method = "QMCEM", # QMCEM lebih stabil di Shiny dibanding MHRM
                             SE = FALSE,       # Matikan SE by default agar kalkulasi(x) cepat
                             TOL = NULL,       # Toleransi konvergensi EM (mirt top-level arg)
                             technical = list(NCYCLES = 1000)) {
  
  mode <- match.arg(mode)
  interaction <- match.arg(interaction)
  
  # Validasi Input Model (EFA vs CFA)
  if (mode == "eksploratori" && !is.numeric(model)) {
    stop("Untuk Eksploratori (EFA), argumen 'model' harus berupa angka (jumlah dimensi).")
  }
  if (mode == "konfirmatori" && is.numeric(model)) {
    stop("Untuk Konfirmatori (CFA), argumen 'model' harus berupa string sintaks faktor.")
  }
  
  # Penyelarasan panjang itemtypes
  if (length(itemtypes) == 1) {
    itemtypes <- rep(itemtypes, ncol(data))
  }
  
  if (length(itemtypes) != ncol(data)) {
    stop("Panjang 'itemtypes' harus sama dengan jumlah kolom/butir soal pada data.")
  }
  
  itemtypes[itemtypes == "1PL"] <- "Rasch"
  
  # Handling Non-Kompensatori (Ubah ke PC2PL / PC3PL)
  if (interaction == "non-kompensatori") {
    itemtypes[itemtypes %in% c("Rasch", "2PL")] <- "PC2PL"
    itemtypes[itemtypes == "3PL"] <- "PC3PL"
    
    unsupported_pc <- setdiff(unique(itemtypes), c("PC2PL", "PC3PL", "PC4PL"))
    if (length(unsupported_pc) > 0) {
      stop(paste(
        "Non-Kompensatori HANYA mendukung model dikotomus. Model tidak didukung:", 
        paste(unsupported_pc, collapse = ", ")
      ))
    }
  }
  
  # Tarik nilai awal mirt
  sv <- mirt(data, model, itemtype = itemtypes, pars = "values")
  prior_col <- if ("prior.type" %in% names(sv)) "prior.type" else "prior_type"
  
  set_prior <- function(sv, rows, spec) {
    sv[rows, prior_col] <- spec[1]
    sv[rows, "prior_1"] <- as.numeric(spec[2])
    sv[rows, "prior_2"] <- as.numeric(spec[3])
    sv
  }
  
  # Penerapan Prior (Banyak Dimensi)
  if (use_prior) {
    a_rows <- grepl("^a[0-9]+$", sv$name) & sv$est
    if (any(a_rows)) sv <- set_prior(sv, a_rows, prior_a)
    
    d_rows <- grepl("^d([0-9]+)?$", sv$name) & sv$est
    if (any(d_rows)) sv <- set_prior(sv, d_rows, prior_d)
    
    if (any(sv$name == "g")) sv <- set_prior(sv, sv$name == "g" & sv$est, prior_g)
    if (any(sv$name == "u")) sv <- set_prior(sv, sv$name == "u" & sv$est, prior_u)
  }
  
  # Running model
  # Catatan: TOL adalah argumen top-level mirt (BUKAN di technical; mirt baru
  # menolak 'TOL' di dalam technical). NULL berarti default mirt dipertahankan.
  mod <- mirt(data, model = model, itemtype = itemtypes, pars = sv, 
              method = method, SE = SE, TOL = TOL, technical = technical)
  
  return(mod)
}

