# ================================================================
# 3S IRT - Software Statistika Sederhana Series Item Response Theory
# global.R (UPDATED & OPTIMIZED)
# ================================================================

# ================================================================
# 1. LIBRARY
# ================================================================
library(shiny)
library(bslib)
library(mirt)
library(readxl)
library(DT)
library(ggplot2)
library(psych)
library(dplyr)
library(tidyr)
library(writexl)
library(shinyjs)
library(shinyWidgets)
library(htmltools)
library(plotly)

# ================================================================
# 1b. KONFIGURASI RUNTIME
# ================================================================
# Default Shiny hanya mengizinkan unggahan 5 MB. Dataset IRT (respons
# peserta x butir) sering jauh lebih besar, jadi batasnya dinaikkan.
options(shiny.maxRequestSize = 100 * 1024^2)

# Kompatibilitas operator null-coalescing `%||%` untuk R < 4.4.0
# (beberapa paket seperti bslib/rlang mengekspornya, tapi jangan
# menggantungkan diri pada versi R pengguna).
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# Kamus Internasionalisasi (Multi-Bahasa)
source("R/i18n_dict.R")
source("R/i18n_glossary.R")
source("R/dimensionality.R")
source("R/interpretasi.R")
source("R/laporan_narasi.R")
source("R/ai_helper.R")

# ================================================================
# 1b. REGISTRY WORKSPACE (Simpan/Muat Sesi Analisis)
# ================================================================
# Tiap modul mendaftarkan hook:
#   ws_reg_save(key, fn)  -> fn() mengembalikan daftar status modul
#   ws_reg_load(key, fn)  -> fn(status) memulihkan status modul
# Pemuatan dilakukan berurutan sesuai WS_LOAD_ORDER agar input
# induk (mis. jenis_analisis) terpasang sebelum turunannya.
WS_SAVE_HOOKS <- new.env(parent = emptyenv())
WS_LOAD_HOOKS <- new.env(parent = emptyenv())
WS_LOAD_ORDER <- c("input_data", "konfigurasi", "evaluasi", "hasil",
                   "penskoran", "dif")
ws_reg_save <- function(key, fn) WS_SAVE_HOOKS[[key]] <- fn
ws_reg_load <- function(key, fn) WS_LOAD_HOOKS[[key]] <- fn
ws_snapshot_shared <- function(shared) {
  st <- reactiveValuesToList(shared)
  st <- st[!vapply(st, is.function, logical(1))]   # buang closure laporan
  # Rahasia AI tidak pernah ditulis ke berkas workspace: hanya disimpan di
  # berkas pengaturan lokal ai_settings.rds (lihat blok di bawah). Registri
  # "pernah terkoneksi" (ai_connected) ikut di-strip: sumber tunggalnya
  # berkas lokal itu, agar restore tidak menimpa dengan registri basi.
  # ai_connected_session (baru teruji sesi ini, belum disimpan) juga di-strip.
  for (nm in c("ai_famous", "ai_custom", "ai_connected",
               "ai_connected_session")) st[[nm]] <- NULL
  if (!is.null(st$ai_cfg)) st$ai_cfg$key <- ""
  st
}

# ---- Pengaturan koneksi AI persisten (lokal, di luar snapshot workspace) ----
# Snapshot workspace SENGAJA men-strip API key (berkas aman dibagikan),
# tetapi pengguna tidak perlu mengetik ulang setiap sesi: provider terkenal
# (model+key), slot kustom, model aktif, dan mode AI disimpan di berkas lokal
# ai_settings.rds pada folder data pengguna (sama folder dengan
# sesi_folder.conf). Berkas ini HANYA untuk mesin ini \u2014 jangan dibagikan
# bersama folder data pengguna.
ai_settings_path <- function()
  file.path(dirname(ws_folder_conf_path()), "ai_settings.rds")

.ai_settings_empty <- function(famous, custom) {
  has_f <- any(vapply(famous %||% list(), function(x)
    nzchar(x$key %||% "") || nzchar(x$model %||% ""), logical(1)))
  !has_f && !length(custom %||% list())
}

ai_settings_load <- function() {
  p <- ai_settings_path()
  if (!file.exists(p)) return(list())
  tryCatch(readRDS(p), error = function(e) list())
}

ai_settings_save <- function(famous, custom, active, mode, connected = NULL) {
  p <- ai_settings_path()
  # Pengaman: jangan timpa setting tersimpan dengan keadaan kosong
  # (mis. sesaat selama restore sesi).
  if (.ai_settings_empty(famous, custom) && file.exists(p)) {
    old <- ai_settings_load()
    if (!.ai_settings_empty(old$ai_famous, old$ai_custom))
      return(invisible(FALSE))
  }
  rec <- list(ai_famous = famous %||% list(), ai_custom = custom %||% list(),
              ai_active = active %||% "gemini", ai_mode = isTRUE(mode),
              ai_connected = connected %||% character(0),
              disimpan = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  dir.create(dirname(p), showWarnings = FALSE, recursive = TRUE)
  ok <- tryCatch({ saveRDS(rec, p); TRUE }, error = function(e) FALSE)
  invisible(ok)
}

ai_settings_apply <- function(shared) {
  s <- ai_settings_load()
  if (!length(s)) return(invisible(FALSE))
  # OpenCode dihapus dari daftar provider: bersihkan sisa setting lamanya.
  if (!is.null(s$ai_famous$opencode)) s$ai_famous$opencode <- NULL
  if (!is.null(s$ai_connected))
    s$ai_connected <- setdiff(s$ai_connected, "opencode")
  if (identical(s$ai_active, "opencode")) s$ai_active <- "gemini"
  if (!is.null(s$ai_famous)) shared$ai_famous <- s$ai_famous
  if (!is.null(s$ai_custom)) shared$ai_custom <- s$ai_custom
  if (!is.null(s$ai_connected)) shared$ai_connected <- s$ai_connected
  act <- s$ai_active %||% ""
  if (nzchar(act)) shared$ai_active <- act
  # Mode AI selalu OFF saat aplikasi dibuka (default aman). Setelan koneksi
  # (key, provider, daftar model, koneksi cepat) tetap dimuat, tetapi pengguna
  # menyalakan sendiri sakelar Mode AI pada sesi baru.
  shared$ai_mode <- FALSE
  cfg <- tryCatch(ai_resolve_cfg(shiny::isolate(list(
    ai_active = shared$ai_active, ai_famous = shared$ai_famous,
    ai_custom = shared$ai_custom))), error = function(e) NULL)
  shared$ai_cfg <- cfg %||% list(model = "-")
  invisible(TRUE)
}

# Jumlah faktor model mirt (versi global; dipakai beberapa modul)
get_model_nfact <- function(mod) {
  tryCatch({
    nf <- extract.mirt(mod, "nfact")
    if (is.null(nf) || length(nf) != 1L || is.na(nf)) 1L else as.integer(nf)
  }, error = function(e) 1L)
}

# Ekstraksi parameter kanonik dari matriks coef mirt (satu format untuk
# semua modul): menangani coef mentah (a1, d1, ...) maupun IRTpars
# (a, b, ...) untuk dikotomus dan politomus, uni- dan multidimensi.
extract_params_matrix <- function(m) {
  if (is.null(m) || !is.matrix(m)) return(NULL)
  cn <- colnames(m)
  if (is.null(cn)) return(NULL)
  a_cols <- grep("^a[0-9]*$", cn, value = TRUE)
  if (!length(a_cols)) return(NULL)
  am <- suppressWarnings(matrix(as.numeric(m[, a_cols, drop = FALSE]),
                                ncol = length(a_cols)))
  dom <- tryCatch(max.col(abs(am), ties.method = "first"),
                  error = function(e) rep(1L, nrow(am)))
  b_cols <- grep("^b[0-9]*$", cn, value = TRUE)
  d_cols <- grep("^d[0-9]*$", cn, value = TRUE)
  if (length(b_cols)) {
    bmat <- suppressWarnings(matrix(as.numeric(m[, b_cols, drop = FALSE]),
                                    ncol = length(b_cols)))
  } else if (length(d_cols)) {
    a_dom <- am[cbind(seq_len(nrow(am)), dom)]
    bmat <- sweep(-suppressWarnings(matrix(as.numeric(m[, d_cols, drop = FALSE]),
                                           ncol = length(d_cols))), 1, a_dom, "/")
  } else return(NULL)
  bmat[!is.finite(bmat)] <- NA_real_
  b_mean <- rowMeans(bmat, na.rm = TRUE)
  b_mean[!is.finite(b_mean)] <- NA_real_
  g_col <- intersect(c("g1", "g"), cn)[1]
  u_col <- intersect(c("u1", "u"), cn)[1]
  list(
    items = rownames(m) %||% paste0("I", seq_len(nrow(m))),
    a = am, a_cols = a_cols, dom = dom,
    bmat = bmat, b = b_mean, b1 = bmat[, 1],
    g = if (!is.na(g_col)) suppressWarnings(as.numeric(m[, g_col])) else rep(NA_real_, nrow(m)),
    u = if (!is.na(u_col)) suppressWarnings(as.numeric(m[, u_col])) else rep(NA_real_, nrow(m))
  )
}

# Ekstraksi parameter kanonik dari objek model mirt (coef mentah diutamakan
# agar semantik a/b/d sama seperti hitungan lama di modul; IRTpars jadi cadangan).
extract_item_params <- function(mod) {
  cf <- tryCatch(coef(mod, simplify = TRUE)$items, error = function(e) NULL)
  if (is.null(cf) || !is.matrix(cf))
    cf <- tryCatch(coef(mod, simplify = TRUE, IRTpars = TRUE)$items, error = function(e) NULL)
  if (is.null(cf) || !is.matrix(cf)) return(NULL)
  extract_params_matrix(cf)
}

# Profil model terpusat: jumlah faktor, status multidimensi, label dimensi,
# daftar butir, dan parameter terekstrak. Dipakai modul-modul alih-alih
# memeriksa ulang nf/nama faktor di banyak tempat.
model_profile <- function(mod) {
  nf <- get_model_nfact(mod)
  ep <- tryCatch(extract_item_params(mod), error = function(e) NULL)
  items <- if (!is.null(ep)) ep$items
    else tryCatch(colnames(mod@Data$data), error = function(e) character(0))
  if (is.null(items)) items <- character(0)
  list(
    nf = nf,
    is_mirt = isTRUE(is.finite(nf) && nf >= 2L),
    dims = if (is.finite(nf) && nf >= 1L) paste0("F", seq_len(nf)) else character(0),
    items = items,
    params = ep
  )
}

# ================================================================
# 1c. AUTOSAVE SESI (4 momen) + salinan unduhan
# ================================================================
# Folder: <folder pengguna>/IRTcompass_sesi ; fallback folder aplikasi.
WS_SESSION <- new.env(parent = emptyenv())   # folder sesi untuk sesi aktif

# Preferensi folder sesi menempel antar sesi: disimpan ke berkas kecil
WS_FOLDER_CONF <- file.path(getwd(), "sesi_folder.conf")
# Folder data aplikasi lintas platform sesuai kebijakan CRAN (R_user_dir),
# dengan kompatibilitas folder lama Documents/IRTcompassData bila sudah ada.
ws_default_data_dir <- function() {
  up <- Sys.getenv("USERPROFILE", unset = "")
  legacy <- if (nzchar(up)) file.path(up, "Documents", "IRTcompassData") else ""
  if (nzchar(legacy) && dir.exists(legacy)) return(legacy)
  d <- tryCatch(tools::R_user_dir("irtcompass", "data"), error = function(e) "")
  if (!nzchar(d)) d <- file.path(tempdir(), "IRTcompassData")
  d
}
ws_folder_conf_path <- function() {
  # Utamakan folder data pengguna; paket terinstal tidak boleh ditulisi.
  d <- ws_default_data_dir()
  ok <- dir.exists(d) || tryCatch({ dir.create(d, recursive = TRUE, showWarnings = FALSE); dir.exists(d) },
                                 error = function(e) FALSE)
  if (isTRUE(ok)) return(file.path(d, "sesi_folder.conf"))
  file.path(getwd(), "sesi_folder.conf")
}
ws_read_folder_conf <- function() {
  tryCatch({
    p <- trimws(suppressWarnings(readLines(ws_folder_conf_path(), warn = FALSE))[1])
    if (nzchar(p) && dir.exists(p)) return(p)
  }, error = function(e) NULL)
  # Bawaan bila belum pernah diatur: folder data pengguna (R_user_dir)
  def <- ws_default_data_dir()
  if (dir.exists(def) || tryCatch({ dir.create(def, recursive = TRUE); dir.exists(def) },
                                 error = function(e) FALSE)) def else NULL
}
ws_write_folder_conf <- function(p) {
  tryCatch(suppressWarnings(writeLines(p, ws_folder_conf_path())), error = function(e) NULL)
  invisible(NULL)
}

# Nama folder dataset dari nama berkas data (tanpa ekstensi, disanitasi).
ws_sanitize_name <- function(x) {
  nm <- basename(x %||% "")
  nm <- sub("\\.[^.]*$", "", nm)
  nm <- gsub("[^A-Za-z0-9_-]+", "_", nm)
  nm <- gsub("^_+|_+$", "", nm)
  if (!nzchar(nm)) nm <- "sesi"
  substr(nm, 1L, 60L)
}

# Folder induk semua sesi: <folder pengguna>/IRTcompass_sesi
ws_sesi_base <- function(shared = NULL) {
  base <- WS_SESSION$folder
  if ((is.null(base) || !nzchar(base) || !dir.exists(base)) && !is.null(shared))
    base <- shared$sesi_folder
  if (is.null(base) || !nzchar(base) || !dir.exists(base)) base <- getwd()
  d <- file.path(base, "IRTcompass_sesi")
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  d
}
ws_autosave_dir <- function(shared = NULL) ws_sesi_base(shared)

# Tetapkan dataset aktif dari nama berkas data (dipanggil saat data dimuat /
# sesi dipulihkan) supaya autosave masuk folder dataset yang benar.
ws_set_dataset <- function(filename) {
  WS_SESSION$name <- ws_sanitize_name(filename)
  invisible(WS_SESSION$name)
}

# Folder sesi milik dataset aktif: <induk>/<nama dataset>/
ws_dataset_dir <- function(shared = NULL) {
  nm <- WS_SESSION$name
  if ((is.null(nm) || !nzchar(nm)) && !is.null(shared))
    nm <- ws_sanitize_name(shared$filename)
  if (is.null(nm) || !nzchar(nm)) nm <- "sesi"
  d <- file.path(ws_sesi_base(shared), nm)
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  d
}

# Ambil snapshot penuh sesi (shared + status modul)
ws_capture <- function(shared) {
  list(
    workspace_version = "IRTcompass v1",
    disimpan          = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    shared            = ws_snapshot_shared(shared),
    modules           = lapply(WS_SAVE_HOOKS, function(fn)
      tryCatch(fn(), error = function(e) NULL))
  )
}

# Simpan otomatis per tahap ke folder dataset dengan nama berkas tetap
# (<tahap>.rds, ditimpa tiap autosave tahap yang sama) \u2014 jumlah berkas
# terbatas per konstruksi (estimasi/hasil/skor/dif), tanpa rolling.
# Penulisan atomik via berkas .tmp lalu rename.
ws_autosave <- function(shared, tahap) {
  d <- ws_dataset_dir(shared)
  tag <- gsub("[^A-Za-z0-9_-]+", "_", tahap %||% "umum")
  f <- file.path(d, paste0(tag, ".rds"))
  tmp <- paste0(f, ".tmp")
  ok <- tryCatch({
    saveRDS(ws_capture(shared), tmp)
    file.rename(tmp, f)
  }, error = function(e) FALSE)
  invisible(if (isTRUE(ok)) f else NULL)
}

# Salin berkas unduhan (PDF/Excel) ke subfolder Unduhan/ folder dataset aktif
ws_autocopy_file <- function(file, nama = NULL) {
  tryCatch({
    d <- file.path(ws_dataset_dir(), "Unduhan")
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    nm <- if (!is.null(nama) && nzchar(nama)) nama else basename(file)
    tgt <- file.path(d, nm)
    if (!identical(normalizePath(file, mustWork = FALSE),
                   normalizePath(tgt, mustWork = FALSE)))
      file.copy(file, tgt, overwrite = TRUE)
  }, error = function(e) FALSE)
  invisible(NULL)
}

# Override downloadHandler: setelah konten selesai ditulis, salin otomatis
# ke folder sesi memakai nama berkas final (bukan nama temporer).
.DLH_ORIG <- shiny::downloadHandler
downloadHandler <- function(filename, content, contentType = NULL,
                            outputArgs = list()) {
  nmFn <- filename
  ctFn <- contentType
  .DLH_ORIG(
    filename = nmFn,
    content = function(file) {
      content(file)
      tryCatch({
        nm <- tryCatch(nmFn(), error = function(e) NULL)
        ws_autocopy_file(file, nama = nm)
      }, error = function(e) NULL)
    },
    contentType = ctFn,
    outputArgs = outputArgs
  )
}

# Baca berkas workspace dan pulihkan sesi (dipakai muat manual & autosave)
ws_restore_from <- function(path, shared) {
  err <- NULL
  ok <- tryCatch({
    snap <- readRDS(path)
    if (is.null(snap$workspace_version) ||
        !grepl("^IRTcompass", snap$workspace_version))
      stop("Berkas bukan workspace IRTcompass.")
    sh <- snap$shared
    sh <- sh[!vapply(sh, is.function, logical(1))]
    shared$ws_restoring <- TRUE
    for (nm in names(sh)) shared[[nm]] <- sh[[nm]]
    keys <- intersect(WS_LOAD_ORDER, names(snap$modules))
    for (k in keys) {
      fn <- WS_LOAD_HOOKS[[k]]
      st <- snap$modules[[k]]
      if (is.function(fn) && !is.null(st))
        tryCatch(fn(st), error = function(e) NULL)
    }
    ws_set_dataset(shared$filename)
    TRUE
  }, error = function(e) { err <<- conditionMessage(e); FALSE })
  list(ok = isTRUE(ok), err = err)
}

# Ikon kompas sederhana untuk tombol panduan (SVG inline, tanpa file)
guide_icon <- function() {
  HTML('<svg viewBox="0 0 24 24" width="16" height="16" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="12" cy="12" r="9"/><polygon points="15.8,8.2 13.4,13.4 8.2,15.8 10.6,10.6" fill="currentColor" stroke="none"/></svg>')
}

# Sumber logo aplikasi (SVG). Di app root, file disajikan dari folder www/.
APP_LOGO_SRC <- "kompas.svg"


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

# ================================================================
# 5. THEME APLIKASI SHINY
# ================================================================
app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#2C3E50",
  secondary = "#18BC9C",
  success = "#18BC9C",
  info = "#3498DB",
  warning = "#F39C12",
  danger = "#E74C3C",
  base_font = font_google("Inter"),
  heading_font = font_google("Inter"),
  code_font = font_google("Fira Code"),
  font_scale = 0.9
)