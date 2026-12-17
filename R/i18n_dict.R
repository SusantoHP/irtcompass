# ================================================================
# 3S IRT - i18n_dict.R
# Kamus Multi-Bahasa Native Terpusat (Scalable)
# ================================================================

APP_LANGUAGES <- list(
  "id" = list(name = "Bahasa Indonesia", flag = "\U0001F1EE\U0001F1E9", dir = "ltr"),
  "en" = list(name = "English", flag = "\U0001F1EC\U0001F1E7", dir = "ltr")
)

# Label pilihan bahasa (dipakai di UI).
lang_choices <- function() {
  labels <- vapply(names(APP_LANGUAGES), function(k)
    trimws(paste(APP_LANGUAGES[[k]]$flag, APP_LANGUAGES[[k]]$name)), character(1))
  stats::setNames(names(APP_LANGUAGES), unname(labels))
}

# Arah tulisan (ltr/rtl) untuk suatu bahasa.
lang_dir <- function(lang) {
  if (is.null(lang) || !lang %in% names(APP_LANGUAGES)) return("ltr")
  APP_LANGUAGES[[lang]]$dir %||% "ltr"
}

APP_TRANSLATIONS <- list(
  # --- Welcome / Hero Section ---
  app_name = list(
    id = "IRTcompass",
    en = "IRTcompass"
  ),
  app_subtitle = list(
    id = "Analisis Item Response Theory Interaktif dengan Dukungan Keputusan",
    en = "Interactive Item Response Theory Analysis with Decision Support"
  ),
  app_tagline = list(
    id = "Comprehensive, Practical, and Intelligent Item Response Theory Analysis",
    en = "Comprehensive, Practical, and Intelligent Item Response Theory Analysis"
  ),
  lang_select_title = list(
    id = "Pilih Bahasa Aplikasi:",
    en = "Select Language:"
  ),
  btn_start = list(
    id = "Mulai Menggunakan Aplikasi",
    en = "Get Started"
  ),
  
  # --- About Software ---
  about_title = list(
    id = "Tentang Aplikasi",
    en = "About the Application"
  ),
  about_desc1 = list(
    id = paste(
      "IRTcompass menyediakan analisis Item Response Theory (IRT) untuk data respons dikotomus, politomus, dan",
      "campuran dengan model unidimensi dan multidimensi. Estimasi parameter butir dilakukan melalui 'mirt'",
      "(Chalmers, 2012) <doi:10.18637/jss.v048.i06> dengan prior parameter butir yang dapat dikonfigurasi, mendukung",
      "1PL (Rasch), 2PL, 3PL, dan 4PL untuk butir dikotomus serta GRM, GPCM, dan PCM untuk butir politomus, termasuk",
      "varian nonkompensatori PC2PL dan PC3PL."
    ),
    en = paste(
      "IRTcompass provides Item Response Theory (IRT) analysis for dichotomous, polytomous, and mixed-format",
      "response data using unidimensional and multidimensional models. Item parameters are estimated through 'mirt'",
      "(Chalmers, 2012) <doi:10.18637/jss.v048.i06> with configurable item parameter priors, supporting 1PL (Rasch),",
      "2PL, 3PL, and 4PL for dichotomous items and GRM, GPCM, and PCM for polytomous items, including",
      "noncompensatory variants PC2PL and PC3PL."
    )
  ),
  about_desc2 = list(
    id = paste(
      "Perbandingan model menggunakan kriteria informasi dan uji kecocokan M2/C2. Unidimensionalitas dinilai melalui",
      "Minimum Average Partial (MAP), Eigenvalue Ratio (EVR), Explained Common Variance (ECV), dan indeks DETECT;",
      "independensi lokal melalui Q3 Yen serta statistik chi-square LD."
    ),
    en = paste(
      "Model comparison uses information criteria and the M2/C2 goodness-of-fit test. Unidimensionality is assessed",
      "via Minimum Average Partial (MAP), Eigenvalue Ratio (EVR), Explained Common Variance (ECV), and the DETECT",
      "index, and local independence via Yen's Q3 and the LD chi-square statistic."
    )
  ),
  about_desc3 = list(
    id = paste(
      "Aplikasi juga menyediakan estimasi kemampuan dengan penskoran profil multidimensi, konversi skor, analisis",
      "Differential Item Functioning (DIF) dengan butir anchor dan kendali multiplisitas, Wright map, serta peta TIF",
      "multidimensi dan galat baku."
    ),
    en = paste(
      "The application further provides ability estimation with multidimensional profile scoring, score conversion,",
      "Differential Item Functioning (DIF) analysis with anchor items and multiplicity control, Wright maps, and",
      "multidimensional TIF and standard error maps."
    )
  ),
  about_desc4 = list(
    id = paste(
      "Narasi pendukung keputusan disusun dari ambang yang dapat disesuaikan pengguna; sesi analisis mendukung",
      "simpan/muat dan autosave; laporan PDF multi-halaman tersedia untuk peneliti, pengembang instrumen, pengajar,",
      "dan mahasiswa."
    ),
    en = paste(
      "Decision support narratives are driven by user-adjustable thresholds; analysis sessions support save/restore",
      "and auto-save; and multi-page PDF reports are available for researchers, test developers, teachers, and",
      "students."
    )
  )
)


APP_TRANSLATIONS <- c(APP_TRANSLATIONS, list(
  # --- Core Capabilities ---
  cap_section_title = list(
    id = "Kemampuan Aplikasi",
    en = "Core Capabilities"
  ),
  cap_irt_title = list(
    id = "Analisis IRT Lengkap",
    en = "Comprehensive IRT Analysis"
  ),
  cap_irt_items = list(
    id = c(
      "IRT Dikotomi Unidimensi (1PL, 2PL, 3PL, 4PL)",
      "IRT Politomi Unidimensi (GRM, GPCM, PCM)",
      "IRT Format Campuran Unidimensi (Dikotomi + Politomi)",
      "IRT Dikotomi Multidimensi (1PL, 2PL, 3PL, 4PL)",
      "IRT Politomi Multidimensi (GRM, GPCM, PCM)",
      "IRT Format Campuran Multidimensi (Dikotomi + Politomi)"
    ),
    en = c(
      "Unidimensional Dichotomous IRT (1PL, 2PL, 3PL, 4PL)",
      "Unidimensional Polytomous IRT (GRM, GPCM, PCM)",
      "Unidimensional Mixed-Format IRT (Dichotomous + Polytomous)",
      "Multidimensional Dichotomous IRT (1PL, 2PL, 3PL, 4PL)",
      "Multidimensional Polytomous IRT (GRM, GPCM, PCM)",
      "Multidimensional Mixed-Format IRT (Dichotomous + Polytomous)"
    )
  ),
  cap_irt_note = list(
    id = "Semua model di atas dapat dijalankan dengan maupun tanpa Prior Parameter.",
    en = "All models above can be run with or without Prior Parameter."
  ),
  cap_dss_title = list(
    id = "Analisis Pendukung & DSS",
    en = "Decision Support & Diagnostics"
  ),
  cap_dss_items = list(
    id = c(
      "Pemilihan & Komparasi Model Otomatis (DSS Akal Sehat)",
      "Evaluasi Kesesuaian Model (AIC, BIC, SABIC, HQ, Log-Likelihood)",
      "Pengujian Asumsi Unidimensi & Independensi Lokal (Q3, LD \u03C7\u00B2)",
      "Kalibrasi Parameter Butir dengan Opsi Prior Bayes",
      "Estimasi Kemampuan Peserta (EAP, MAP, ML, WLE)",
      "Reliabilitas Empirik & Marginal",
      "Analisis Bias Butir / Differential Item Functioning (DIF)"
    ),
    en = c(
      "Automated Model Comparison & Selection (DSS Engine)",
      "Model Fit Evaluation (AIC, BIC, SABIC, HQ, Log-Likelihood)",
      "Unidimensionality & Local Independence Checks (Q3, LD \u03C7\u00B2)",
      "Item Parameter Calibration with Bayesian Priors",
      "Person Ability Estimation (EAP, MAP, ML, WLE)",
      "Empirical & Marginal Reliability Estimation",
      "Differential Item Functioning (DIF) Analysis"
    )
  ),
  cap_viz_title = list(
    id = "Visualisasi & Ekspor",
    en = "Visualization & Reporting"
  ),
  cap_viz_items = list(
    id = c(
      "Kurva Karakteristik Butir (ICC)",
      "Fungsi Informasi Butir & Tes (IIF & TIF)",
      "Standard Error of Measurement (SEM)",
      "Wright Map (sebaran peserta vs letak butir)",
      "Peta TIF & SEM Multidimensi (2D + Surface 3D Interaktif)",
      "Visualisasi DIF Interaktif",
      "Interpretasi Hasil Otomatis",
      "Ekspor Data & Laporan (Excel, PDF, HTML, Grafik)"
    ),
    en = c(
      "Item Characteristic Curves (ICC)",
      "Item & Test Information Functions (IIF & TIF)",
      "Standard Error of Measurement (SEM)",
      "Wright Map (examinee distribution vs item locations)",
      "Multidimensional TIF & SEM Maps (2D + Interactive 3D Surface)",
      "Interactive DIF Plots",
      "Automated Narrative Interpretations",
      "Full Data & Report Export (Excel, PDF, HTML, Graphics)"
    )
  ),
  cap_sesi_title = list(
    id = "Sesi Analisis & Asisten AI",
    en = "Analysis Sessions & AI Assistant"
  ),
  cap_sesi_items = list(
    id = c(
      "Simpan & Muat Sesi Analisis (.rds) \u2014 lanjut tanpa estimasi ulang",
      "Autosave otomatis pada 4 momen analisis + salinan semua unduhan di folder data Anda",
      "Mode AI Interpretasi (opsional, API key milik pengguna): interpretasi & chat per bagian",
      "Halaman Referensi seluruh rujukan yang digunakan"
    ),
    en = c(
      "Save & Load Analysis Sessions (.rds) \u2014 continue without re-estimation",
      "Auto-save at 4 analysis milestones + copies of every download in your data folder",
      "AI Interpretation Mode (optional, user-supplied API key): per-section interpretation & chat",
      "References page listing all sources used"
    )
  ),
  
  # --- Workflow ---
  workflow_title = list(
    id = "Alur Kerja Analisis",
    en = "Analysis Workflow"
  ),
  step1 = list(id = "Input Data", en = "Data Input"),
  step2 = list(id = "Konfigurasi", en = "Configuration"),
  step3 = list(id = "Pemilihan Model", en = "Model Selection"),
  step4 = list(id = "Hasil Analisis", en = "Item Results"),
  step5 = list(id = "Penskoran", en = "Scoring"),
  step6 = list(id = "Analisis DIF", en = "DIF Analysis"),
  
  # --- Developer & Institution ---
  dev_section_title = list(
    id = "Pengembang",
    en = "Developer"
  ),
  dev_name = list(
    id = "Hari Purnomo Susanto, Ari Setiawan, Syarief Fajaruddin, Mega Isvandiana Purnamasari, Faturahman, Mobinta Kusuma, Johri Sabaryati",
    en = "Hari Purnomo Susanto, Ari Setiawan, Syarief Fajaruddin, Mega Isvandiana Purnamasari, Faturahman, Mobinta Kusuma, Johri Sabaryati"
  ),
  dev_role = list(
    id = "Pengembang Software",
    en = "Software Developer"
  ),
  dev_inst = list(
    id = "STKIP PGRI Pacitan",
    en = "STKIP PGRI Pacitan"
  ),
  meta_affiliation = list(
    id = "ORCID",
    en = "ORCID"
  ),
  affiliation_title = list(
    id = "Institusi dan identitas penulis ORCID",
    en = "Institution and author ORCID identity"
  ),
  dev_loc = list(
    id = "Pacitan, Jawa Timur, Indonesia",
    en = "Pacitan, East Java, Indonesia"
  ),
  contact_title = list(
    id = "Kontak",
    en = "Contact"
  ),
  license_title = list(
    id = "Lisensi",
    en = "License"
  ),
  license_badge = list(
    id = "GPL-3",
    en = "GPL-3"
  ),
  license_desc = list(
    id = "Dirilis sebagai paket R dengan lisensi GPL-3 untuk penelitian dan pengembangan ilmu pengetahuan.",
    en = "Released as an R package under the GPL-3 license for research and scientific development."
  ),
  license_short = list(
    id = "Penelitian & pengembangan ilmu",
    en = "Research & scientific development"
  ),
  # --- Meta deliverables (kartu identitas perangkat lunak) ---
  meta_built_by = list(
    id = "Dikembangkan oleh",
    en = "Developed by"
  ),
  meta_contact = list(
    id = "Kontak",
    en = "Contact"
  ),
  meta_license = list(
    id = "Lisensi",
    en = "License"
  ),
  meta_copyright = list(
    id = "Hak cipta",
    en = "Copyright"
  )
))

#' Helper fungsi untuk mengambil teks translasi
#' @noRd
tr <- function(key, lang = "en") {
  if (is.null(lang) || !lang %in% names(APP_LANGUAGES)) {
    lang <- "en"
  }
  entry <- APP_TRANSLATIONS[[key]]
  if (is.null(entry)) return(key)
  val <- entry[[lang]]
  if (is.null(val)) return(entry[["id"]])
  return(val)
}


# ================================================================
# CATATAN: kamus teks flat (I18N_GLOSSARY) + jembatan JavaScript
# berada di berkas terpisah: R/i18n_glossary.R
# (d sourced global.R setelah i18n_dict.R)
#
# Funaksi di bawah dipakai sisi server untuk teks DINAMIS:
#   tr_text(teks, lang)  -> judul plot, nama kolom DataTable,
#                           interpretasi hasil, pesanDynamic
# Teks yang TIDAK ada di kamus -> ditampilkan apa adanya (aman).
# ================================================================

#' Terjemahkan teks Indonesia ke bahasa tujuan.
#' @param txt Teks (bisa vektor, atau hasil paste0 yang sudah dirakit)
#' @param lang Kode bahasa tujuan ("id" = tanpa perubahan)
#' @return Teks terjemahan; jika tidak ada di kamus, teks asli dikembalikan.
tr_text <- function(txt, lang = "en") {
  if (is.null(lang) || length(lang) == 0 || is.na(lang[1]) ||
      !lang[1] %in% names(APP_LANGUAGES)) {
    lang <- "en"
  }
  if (lang == "id") return(txt)
  if (is.null(txt) || length(txt) == 0) return(txt)

  txt <- as.character(txt)
  vapply(txt, function(x) {
    hit <- I18N_GLOSSARY[[x]]
    if (is.null(hit) || length(hit) == 0L || is.na(hit[1])) x else as.character(hit[1])
  }, character(1), USE.NAMES = FALSE)
}

#' Reactive helper: bahasa aktif (dipakai di setiap modul server).
#' Membaca shared$lang; fallback ke "id" bila belum di-set / tidak valid.
#' @noRd
current_lang <- function(shared) {
  reactive({
    lang <- shared$lang
    if (is.null(lang) || length(lang) == 0 || is.na(lang[1]) ||
        !lang[1] %in% names(APP_LANGUAGES)) "en" else lang[1]
  })
}

#' Bahasa aktif sebagai pembacaan LANGSUNG shared$lang (bukan reactive
#' expression). Dipakai di dalam renderUI: pembacaan langsung mendaftarkan
#' dependensi reaktif pada shared$lang sehingga teks interpretasi selalu
#' ter-render ulang saat bahasa diganti, baik dari Beranda maupun sidebar.
#' @noRd
lang_now <- function(shared) {
  lang <- shared$lang
  if (is.null(lang) || length(lang) == 0 || is.na(lang[1]) ||
      !lang[1] %in% names(APP_LANGUAGES)) "en" else lang[1]
}

#' Bungkus teks dinamis agar otomatis mengikuti bahasa aktif.
#' Memakai wrapper ini agar output ikut berubah saat bahasa diganti:
#'   output$txt_x <- i18n_txt("Kalimat Bahasa Indonesia", shared)
#' Contoh dengan htmltools:
#'   output$txt_x <- i18n_txt(div("Judul Plot"), shared)
#' @param value Teks (character) atau tag htmltools.
#' @param shared Objek shared reactiveValues.
#' @param render Fungsi render Shiny. Default otomatis: renderText untuk
#'   character, renderUI untuk tag htmltools.
i18n_txt <- function(value, shared, render = NULL) {
  lang <- current_lang(shared)
  is_tag <- inherits(value, "shiny.tag") || inherits(value, "shiny.tag.list")
  if (is.null(render)) render <- if (is_tag) shiny::renderUI else shiny::renderText
  render({
    shiny::req(lang())
    if (is_tag) value else tr_text(value, lang())
  })
}

