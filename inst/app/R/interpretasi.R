# ================================================================
# 3S IRT - interpretasi.R
# Registri ambang interpretasi (default + dapat diubah pengguna di
# halaman Konfigurasi) dan pembangun teks interpretasi yang dipakai
# lintas modul: Hasil, Penskoran, Evaluasi, DIF.
#
# Aturan main:
#   - Tidak ada angka ambang yang ditulis di dalam kalimat; kalimat
#     selalu mengambil nilai dari cfg (interp_cfg/shared$interp).
#   - Tiap kelompok ambang punya acuan literatur di IRT_AMBANG_ACUAN.
#     Ambang yang TIDAK punya dasar literatur ditandai eksplisit
#     sebagai konvensi aplikasi dan kalimatnya tidak boleh berbunyi
#     seperti vonis mutu.
#   - Fragmen kalimat berupa string Indonesia statis yang dilewatkan
#     tr_text() agar mode bilingual menerjemahkan teks sambil angka
#     hasil analisis tetap utuh.
# ================================================================

# ----------------------------------------------------------------
# 1. AMBANG DEFAULT
# ----------------------------------------------------------------
IRT_AMBANG_DEFAULT <- list(
  # --- daya beda / diskriminasi (a) ---
  # Pita lima tingkat mengacu pada Baker & Kim (2004) sebagaimana
  # dirangkum Zein & Akhtar (2024): <=0.34 sangat rendah, 0.35-0.64
  # rendah, 0.65-1.34 sedang, 1.35-1.70 tinggi, >=1.71 sangat tinggi.
  a_sangat_rendah  = 0.35,
  a_rendah         = 0.65,
  a_tinggi         = 1.35,
  a_sangat_tinggi  = 1.71,
  # Konvensi aplikasi: a di atas ini nyaris mustahil pada data edukasional
  # dan biasanya menandakan estimasi tidak stabil / butir konvergen.
  a_tidak_wajar    = 4.00,
  # --- tingkat kesukaran / letak butir (b) ---
  # Tidak ada cutoff universal. b dibaca relatif terhadap sebaran theta
  # sampel; margin tolerance di bawah menentukan seberapa jauh dari
  # sebaran sebelum butir disebut "di luar". Rentang -3..3 pada plot
  # adalah konvensi visual mirt, bukan batas psikometrik.
  b_margin         = 0.50,
  # --- tebakan semu (g) ---
  # Hanya pembanding deskriptif terhadap peluang tebakan 1/k.
  g_margin         = 0.05,
  # Penyaringan aplikasi (bukan cutoff literatur): g sebesar ini layak
  # ditelaah kontennya, bukan alasan otomatis membuang butir.
  g_perhatian      = 0.35,
  # Jumlah opsi jawaban butir pilihan ganda. 0 = tidak diketahui, sehingga
  # perbandingan g dengan peluang tebakan 1/k dilewati.
  n_opsi           = 0,
  # Batas kategori dinamis (jumlah batas dikendalikan pengguna di Konfigurasi;
  # default = pita Baker & Kim untuk a, konvensi logit untuk b, peluang tebakan untuk g).
  a_batas = c(0.35, 0.65, 1.35, 1.71),
  b_batas = c(-1.5, -0.5, 0.5, 1.5),
  g_batas = c(0.20, 0.30),
  # --- informasi tes & presisi ---
  # Pita diturunkan dari tier reliabilitas yang berujukan (Nunnally,
  # 1978/1994; AERA/APA/NCME, 2014) lewat identitas SEM = 1/sqrt(I) pada
  # skala standar (SD = 1): SEM <= sqrt(1 - r) ekuivalen reliabilitas r,
  # yaitu r = 0,90 -> SEM <= 0,316 (I >= 10); r = 0,80 -> SEM <= 0,447
  # (I >= 5); r = 0,70 -> SEM <= 0,548 (I >= 3,33).
  info_tinggi      = 10.00,
  info_sedang      = 5.00,
  info_rendah      = 3.33,
  # --- reliabilitas menurut tujuan keputusan ---
  rel_riset        = 0.70,
  rel_individu     = 0.80,
  rel_tinggi       = 0.90,
  # --- uji kecocokan butir (alpha nominal; tanpa koreksi uji jamak) ---
  alpha_fit        = 0.05,
  # --- pengaman deskriptif aplikasi ---
  sd_konstan       = 0.01,
  rasio_eigen      = 3.00,
  n_total_min      = 500,
  # --- independensi lokal ---
  q3_flag          = 0.20,
  alpha_ld         = 0.05,
  # --- kategori politomus (hanya model Rasch politomus non-kumulatif) ---
  kat_min_obs      = 10,
  step_logit_min   = 1.00,
  step_logit_max   = 5.00
)

# Acuan tiap kelompok ambang. Ditampilkan apa adanya (tidak diterjemahkan)
# karena berupa sitasi.
IRT_AMBANG_ACUAN <- list(
  a    = "Baker, F. B., & Kim, S.-H. (2004). Item Response Theory: Parameter Estimation Techniques (2nd ed.). Dekker -- pita daya beda sangat rendah/rendah/sedang/tinggi/sangat tinggi yang lazim dikutip (ringkasan: Zein & Akhtar, 2024). Batas ini acuan praktis, bukan hasil uji empiris, dan boleh diubah.",
  b    = "de Ayala, R. J. (2013). The Theory and Practice of Item Response Theory. Guilford; Embretson, S. E., & Reise, S. P. (2000). Item Response Theory for Psychologists. Erlbaum -- butir yang letaknya jauh di luar sebaran theta sampel menyumbang sedikit informasi bagi mayoritas peserta. Tidak ada cutoff absolut; rentang -3 sampai 3 pada plot mirt hanyalah konvensi visual. Pita kategori bawaan aplikasi pada skala logit adalah -1,5/-0,5/0,5/1,5 dan dapat diubah jumlah maupun nilainya di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi).",
  g    = "Baker & Kim (2004); Hulin, Barton & Schucco (1983), Educational and Psychological Measurement, 43 -- parameter g dibaca relatif terhadap peluang tebakan 1/k pada opsi pilihan ganda. Tidak ada ambang baku untuk menilai mutu g, sehingga keluaran aplikasi ini deskriptif.",
  info = "Chalmers, R. P. (2012). Journal of Statistical Software, 48(6), 1-29; de Ayala (2013); Embretson & Reise (2000) -- identitas SEM(theta) = 1/sqrt(I(theta)) bersifat asimptik (landasan Cramer-Rao). Pita presisi diturunkan dari tier reliabilitas (Nunnally, 1978/1994; AERA/APA/NCME, 2014) melalui identitas SEM = 1/sqrt(I) pada skala standar (SD = 1): SEM <= 0,55 (I >= 3,33) setara reliabilitas >= 0,70; SEM <= 0,45 (I >= 5) setara >= 0,80; SEM <= 0,32 (I >= 10) setara >= 0,90. PADA MODEL MULTIDIMENI angka ini juga bergantung pada arah baca: informasi tes adalah fungsi kuadratik psi' I(theta) psi sehingga skalarnya hanya bermakna setelah sebuah arah dipilih (Reckase, 2009, bab informasi pada suatu arah; de Ayala, 2013), dan vektor 'degrees' pada mirt::iteminfo/testinfo adalah mekanisme pemilihan arah itu (Chalmers, 2012). Hanya arah dengan vektor kosinus satuan yang menghasilkan angka berskala banding antar model; konvensi default 45 derajat per faktor pada mirt membuat angka membesar sebanding nfaktor/2, jadi pita presisi harus dibaca bersama arah baca yang dilaporkan.",
  rel  = "Nunnally, J. C. (1978). Psychometric Theory (2nd ed.). McGraw-Hill; Nunnally & Bernstein (1994) -- 0.70 untuk penelitian, 0.80-0.90 untuk keputusan individual. AERA/APA/NCME (2014), Standards for Educational and Psychological Testing -- tidak ada satu ambang universal; ambang harus dibenarkan menurut konsekuensi keputusan. (Catatan: kutipan '0.70 cukup untuk penelitian' yang sering diatribusikan ke Lance, Butts & Michels, 2006 adalah kekeliruan pengutipan yang perlu dihindari.)",
  fit  = "Orlando, K. L., & Thum, Y. M. (2003). Multivariate Behavioral Research, 38(1); Reise, S. P. (2012). Annual Review of Clinical Psychology, 8 -- S-X2 sangat sensitif pada sampel besar. mirt::itemfit menyediakan argumen p.adjust; aplikasi memakai alpha nominal yang ditetapkan di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi) tanpa koreksi uji jamak.",
  sd   = "Embretson & Reise (2000); Bock, R. D., & Aitkin, M. (1981). Biometrika, 68(2) -- skala latent terstandar mean 0, SD 1. EAP/MAP menyusut ke arah prior sehingga SD estimasi secara sistematis di bawah 1; tidak ada konvensi numerik yang sah untuk menilai SD(theta) terhadap angka 1, jadi presisi dibaca lewat reliabilitas marjinal dan SEM.",
  uni  = "Hattie, J. (1985). Applied Psychological Measurement, 9(3) -- rasio atribusi 4:1 yang sering dikutip ternyata tidak konsisten; Reise, Moore & Havens (2010). Multivariate Behavioral Research, 45(4); Bolzen, Reckziegel & Primi (2012) -- tidak ada cutoff formal unidimensionalitas. Baca rasio eigenvalue bersama uji esensialitas (DIMTEST/ATBHI) dan konten konstruk.",
  ld   = "Christensen, P. J., Makransky, G., & Horton, C. B. (2016). Assessment for Effective Intervention (special issue on local dependence), 41(3), 178-194; Christensen (2017) -- tidak ada nilai kritis tunggal untuk Q3; |Q3| > 0.20 atau 0.30 hanyalah konvensi, dan uji permutasi memberi nilai kritis yang spesifik pada situasi data. X2 lokal tidak dianjurkan sebagai vonis.",
  n    = "Jiang, S., Wang, C., & Weiss, D. J. (2016); Reise, S. P., & Yu, J. (1990). Multivariate Behavioral Research, 25; Forero, Maydeu-Olivares & Anastasi (2009) -- untuk model 2 parameter, estimasi stabil umumnya membutuhkan ratusan respons; acuan aplikasi dipakai N >= 500. Rasio '10/20/30 responden per butir' yang populer berasal dari tradisi analisis faktor dan tidak boleh dikutip sebagai syarat IRT.",
  kat  = "Linacre, J. M. (2002). Rasch Measurement Transactions, 15(4) -- ambang berurutan idealnya terpisah 1-5 logit dan tiap kategori terisi cukup; Wind, A. W. (2022/2023). Measurement for Precision and Production. Springer -- penataan kategori dinilai pada model Rasch politomus (PCM/RSM). Pada model kumulatif (GRM/GPCM) 'category disorder' tidak terdiagnosis dalam struktur modelnya.",
  dif  = "Holland, P. W., & Wainer, H. (1993). Differential Item Functioning. Erlbaum; Dorans, N. J., & Holland, P. W. (1993) -- pita delta |D| < 1.0 / 1.0-1.5 / >= 1.5 berlaku khusus untuk prosedur MH/ETS standardized delta, TIDAK boleh dipakai untuk hasil LRT atau Wald. Untuk uji berbasis likelihood, laporkan signifikansi dan selisih parameter antar kelompok secara deskriptif (Dorans & Kulatunga, 2016)."
)

# Versi Inggris acuan yang sama: bagian bibliografis dibiarkan apa adanya,
# hanya prosa penjelasannya yang diterjemahkan.
IRT_AMBANG_ACUAN_EN <- list(
  a    = "Baker, F. B., & Kim, S.-H. (2004). Item Response Theory: Parameter Estimation Techniques (2nd ed.). Dekker -- the commonly cited very low/low/moderate/high/very high discrimination bands (summary: Zein & Akhtar, 2024). These bounds are a practical reference, not the outcome of an empirical test, and may be changed.",
  b    = "de Ayala, R. J. (2013). The Theory and Practice of Item Response Theory. Guilford; Embretson, S. E., & Reise, S. P. (2000). Item Response Theory for Psychologists. Erlbaum -- items located far outside the sample theta distribution contribute little information for most examinees. There is no absolute cutoff; the -3 to 3 range in mirt plots is only a visual convention. The application's built-in category bands on the logit scale are -1.5/-0.5/0.5/1.5 and their number and values can be changed on the Evaluation page (Instrument Context & Interpretation Thresholds section).",
  g    = "Baker & Kim (2004); Hulin, Barton & Schucco (1983), Educational and Psychological Measurement, 43 -- the g parameter is read relative to the 1/k guessing chance of multiple-choice options. There is no standard threshold for judging the quality of g, so this application's output is descriptive.",
  info = "Chalmers, R. P. (2012). Journal of Statistical Software, 48(6), 1-29; de Ayala (2013); Embretson & Reise (2000) -- the identity SEM(theta) = 1/sqrt(I(theta)) is asymptotic (Cramer-Rao basis). The precision bands are derived from the reliability tiers (Nunnally, 1978/1994; AERA/APA/NCME, 2014) through the identity SEM = 1/sqrt(I) on the standard scale (SD = 1): SEM <= 0.55 (I >= 3.33) is equivalent to reliability >= 0.70; SEM <= 0.45 (I >= 5) to >= 0.80; SEM <= 0.32 (I >= 10) to >= 0.90. IN MULTIDIMENSIONAL MODELS the figure also depends on the reading direction: test information is the quadratic function psi' I(theta) psi, so the scalar is only meaningful once a direction has been chosen (Reckase, 2009, chapter on information in a direction; de Ayala, 2013), and the 'degrees' vector in mirt::iteminfo/testinfo is the mechanism that selects it (Chalmers, 2012). Only directions given by unit cosine vectors give values comparable across models; mirt's default of 45 degrees per factor inflates them in proportion to half the number of factors, so the precision bands must be read together with the reported direction.",
  rel  = "Nunnally, J. C. (1978). Psychometric Theory (2nd ed.). McGraw-Hill; Nunnally & Bernstein (1994) -- 0.70 for research, 0.80-0.90 for individual decisions. AERA/APA/NCME (2014), Standards for Educational and Psychological Testing -- there is no single universal threshold; a threshold must be justified by the consequences of the decision. (Note: the quotation '0.70 is enough for research' often attributed to Lance, Butts & Michels, 2006 is a citation error that should be avoided.)",
  fit  = "Orlando, K. L., & Thum, Y. M. (2003). Multivariate Behavioral Research, 38(1); Reise, S. P. (2012). Annual Review of Clinical Psychology, 8 -- S-X2 is very sensitive to sample size. mirt::itemfit offers a p.adjust argument; the application uses the nominal alpha set on the Evaluation page (Instrument Context & Interpretation Thresholds section) without multiple-testing correction.",
  sd   = "Embretson & Reise (2000); Bock, R. D., & Aitkin, M. (1981). Biometrika, 68(2) -- the latent scale is standardised to mean 0 and SD 1. EAP/MAP shrink toward the prior, so the SD of the estimates lies systematically below 1; there is no valid numerical convention for judging SD(theta) against the value 1, so precision is read through marginal reliability and SEM.",
  uni  = "Hattie, J. (1985). Applied Psychological Measurement, 9(3) -- the frequently cited 4:1 attribution ratio proved inconsistent; Reise, Moore & Havens (2010). Multivariate Behavioral Research, 45(4); Bolzen, Reckziegel & Primi (2012) -- there is no formal unidimensionality cutoff. Read the eigenvalue ratio together with essentiality tests (DIMTEST/ATBHI) and construct content.",
  ld   = "Christensen, P. J., Makransky, G., & Horton, C. B. (2016). Assessment for Effective Intervention (special issue on local dependence), 41(3), 178-194; Christensen (2017) -- there is no single critical value for Q3; |Q3| > 0.20 or 0.30 are only conventions, and a permutation test yields a critical value specific to the data. The local X2 is not recommended as a verdict.",
  n    = "Jiang, S., Wang, C., & Weiss, D. J. (2016); Reise, S. P., & Yu, J. (1990). Multivariate Behavioral Research, 25; Forero, Maydeu-Olivares & Anastasi (2009) -- for two-parameter models, stable estimation generally requires hundreds of responses; this application uses N >= 500. The popular '10/20/30 respondents per item' ratio comes from the factor-analysis tradition and must not be quoted as an IRT requirement.",
  kat  = "Linacre, J. M. (2002). Rasch Measurement Transactions, 15(4) -- ideal ordering separates adjacent thresholds by 1-5 logits with every category adequately populated; Wind, A. W. (2022/2023). Measurement for Precision and Production. Springer -- category organisation is evaluated in the polytomous Rasch model (PCM/RSM). In cumulative models (GRM/GPCM) 'category disorder' is not diagnosed within the model structure.",
  dif  = "Holland, P. W., & Wainer, H. (1993). Differential Item Functioning. Erlbaum; Dorans, N. J., & Holland, P. W. (1993) -- the |D| < 1.0 / 1.0-1.5 / >= 1.5 bands apply specifically to the MH/ETS standardized delta procedure and must NOT be used for LRT or Wald results. For likelihood-based tests, report the significance and the between-group parameter difference descriptively (Dorans & Kulatunga, 2016)."
)

# Definisi input UI untuk tiap ambang (label + rentang valid).
IRT_AMBANG_META <- list(
  list(key = "g_perhatian",     group = "g", label_id = "Ambang penelaahan g (g >=)",
       min = 0,    max = 0.9,   step = 0.01),
  list(key = "info_tinggi",     group = "info", label_id = "Presisi tinggi (setara reliabilitas >= 0,90; I >=)",
       min = 1,    max = 30,    step = 0.5),
  list(key = "info_sedang",     group = "info", label_id = "Presisi menengah (setara reliabilitas >= 0,80; I >=)",
       min = 0.5,  max = 20,    step = 0.5),
  list(key = "info_rendah",     group = "info", label_id = "Presisi rendah (setara reliabilitas >= 0,70; I <)",
       min = 0.1,  max = 10,    step = 0.1),
  list(key = "rel_riset",       group = "rel", label_id = "Reliabilitas memadai untuk penelitian (>=)",
       min = 0.30, max = 0.99,  step = 0.01),
  list(key = "rel_individu",    group = "rel", label_id = "Reliabilitas untuk keputusan individual (>=)",
       min = 0.40, max = 0.99,  step = 0.01),
  list(key = "rel_tinggi",      group = "rel", label_id = "Reliabilitas untuk keputusan berakibat serius (>=)",
       min = 0.50, max = 0.999, step = 0.01),
  list(key = "alpha_fit",       group = "fit", label_id = "Alpha uji kecocokan butir",
       min = 0.001, max = 0.20, step = 0.005),
  list(key = "rasio_eigen",     group = "uni", label_id = "Rasio eigenvalue faktor pertama : kedua (indikator deskriptif)",
       min = 1.2,  max = 10,    step = 0.1),
  list(key = "n_total_min",     group = "n", label_id = "Jumlah respons minimum untuk estimasi stabil",
       min = 50,   max = 5000,  step = 50),
  list(key = "q3_flag",         group = "ld", label_id = "Q3 absolut minimum untuk menandai pasangan butir",
       min = 0.05, max = 0.60,  step = 0.05),
  list(key = "alpha_ld",        group = "ld", label_id = "Alpha uji chi-square independensi lokal",
       min = 0.001, max = 0.20, step = 0.005),
  list(key = "kat_min_obs",     group = "kat", label_id = "Minimum frekuensi tiap kategori butir",
       min = 1,    max = 100,   step = 1),
  list(key = "step_logit_min",  group = "kat", label_id = "Selisih ambang antar kategori minimum (logit)",
       min = 0.10, max = 3,     step = 0.10),
  list(key = "step_logit_max",  group = "kat", label_id = "Selisih ambang antar kategori maksimum (logit)",
       min = 1.00, max = 10,    step = 0.25)
)

# Terjemah dua arah untuk teks yang tersimpan saat hasil dihitung:
# sumber Indonesia memakai tr_text biasa; teks Inggris yang tersimpan di
# objek hasil (mis. label verdict) dicari balik di nilai glosarium agar
# tampil dalam bahasa aktif tanpa menghitung ulang hasil.
tr_text_any <- function(x, l) {
  x <- as.character(x)
  if (identical(l, "en")) return(tr_text(x, l))
  if (!length(x)) return(x)
  vals <- vapply(I18N_GLOSSARY, function(v)
    if (length(v) > 0L && !is.na(v[1])) as.character(v[1]) else NA_character_,
    character(1))
  i <- match(x, vals)
  ifelse(is.na(i), x, names(I18N_GLOSSARY)[i])
}

# ----------------------------------------------------------------
# 2. ACCESSOR & KONTEKS
# ----------------------------------------------------------------

#' Ambang aktif = default ditimpa nilai pengguna (shared$interp).
interp_cfg <- function(shared) {
  cfg <- IRT_AMBANG_DEFAULT
  user <- shared$interp
  if (is.list(user)) {
    for (nm in names(cfg)) {
      v <- suppressWarnings(as.numeric(user[[nm]]))
      if (length(v) == 1L && is.finite(v)) cfg[[nm]] <- v
    }
    # Batas kategori dinamis (vektor): nilai pengguna dipakai apa adanya
    # (dipotong ke panjang maksimum); bila absen dibangun dari kunci lama.
    maks_batas <- list(a_batas = 4L, b_batas = 4L, g_batas = 2L)
    for (nm in names(maks_batas)) {
      v <- suppressWarnings(as.numeric(user[[nm]]))
      v <- v[is.finite(v)]
      if (length(v) >= 1L) cfg[[nm]] <- v[seq_len(min(length(v), maks_batas[[nm]]))]
    }
    if (is.null(user$a_batas))
      cfg$a_batas <- c(cfg$a_sangat_rendah, cfg$a_rendah, cfg$a_tinggi, cfg$a_sangat_tinggi)
    if (is.null(user$g_batas)) {
      k_op <- suppressWarnings(as.numeric(cfg$n_opsi))[1]
      mg <- suppressWarnings(as.numeric(cfg$g_margin))[1]
      cfg$g_batas <- if (is.finite(k_op) && k_op >= 2 && is.finite(mg))
        c(max(0, 1 / k_op - mg), min(1, 1 / k_op + mg)) else IRT_AMBANG_DEFAULT$g_batas
    }
  }
  # Jaga keterurutan pita agar label tidak pernah salah urutan.
  urut <- function(keys) {
    for (i in seq_len(length(keys) - 1L)) {
      lo <- keys[i]; hi <- keys[i + 1L]
      if (isTRUE(th_val(cfg, lo) >= th_val(cfg, hi)))
        cfg[[hi]] <<- th_val(cfg, lo) + 0.01
    }
  }
  paksa_naik <- function(v) {
    v <- sort(unique(as.numeric(v)))
    v <- v[is.finite(v)]
    if (length(v) > 1L) for (i in 2:length(v)) if (v[i] <= v[i - 1L]) v[i] <- v[i - 1L] + 0.01
    v
  }
  cfg$a_batas <- paksa_naik(cfg$a_batas)
  cfg$b_batas <- paksa_naik(cfg$b_batas)
  cfg$g_batas <- paksa_naik(pmax(cfg$g_batas, 0))
  if (length(cfg$a_batas) && cfg$a_batas[length(cfg$a_batas)] >= th_val(cfg, "a_tidak_wajar"))
    cfg$a_tidak_wajar <- cfg$a_batas[length(cfg$a_batas)] + 0.01
  urut(c("info_rendah", "info_sedang", "info_tinggi"))
  urut(c("rel_riset", "rel_individu", "rel_tinggi"))
  urut(c("step_logit_min", "step_logit_max"))
  cfg
}

th_val <- function(cfg, key) {
  v <- suppressWarnings(as.numeric(cfg[[key]]))
  if (length(v) == 1L && is.finite(v)) v else IRT_AMBANG_DEFAULT[[key]]
}

#' Konteks instrumen: "tes" (hasil belajar) atau "non_tes" (angket/skala).
interp_konteks <- function(shared) {
  k <- shared$jenis_instrumen
  if (is.null(k) || !k %in% c("tes", "non_tes")) "tes" else k
}

#' Kosakata & klaim yang diizinkan menurut konteks. Untuk non-tes,
#' klaim benar/salah dan peluang tebakan dilepas karena tidak sah.
ik_terms <- function(konteks) {
  if (identical(konteks, "non_tes"))
    list(konteks = "non_tes", unit = "responden", theta = "tingkat konstruk yang diukur",
         a_label = "diskriminasi kategori", b_label = "letak butir pada kontinum",
         action = "memilih kategori yang lebih tinggi", tebakan = FALSE)
  else
    list(konteks = "tes", unit = "peserta", theta = "kemampuan latensial",
         a_label = "daya beda", b_label = "tingkat kesukaran",
         action = "menjawab benar", tebakan = TRUE)
}

#' Alpha uji kecocokan butir: selalu alpha nominal yang ditetapkan
#' (tanpa koreksi uji jamak). Argumen n_items dipertahankan hanya agar
#' pemanggilan lama tidak berubah.
interp_fit_alpha <- function(cfg, n_items) {
  th_val(cfg, "alpha_fit")
}

# ----------------------------------------------------------------
# 3. KLASIFIKASI
# ----------------------------------------------------------------

# Label kategori simetris per jumlah kategori (ncat = jumlah batas + 1).
# Untuk b pada konteks non-tes, label memakai posisi pada kontinum
# (rendah..tinggi), bukan mudah..sulit, karena tidak ada jawaban benar/salah.
kategori_labels <- function(ncat, param = "a", konteks = "tes") {
  ncat <- max(2L, min(5L, suppressWarnings(as.integer(ncat))))
  if (length(ncat) == 0L || is.na(ncat)) ncat <- 5L
  if (identical(param, "b") && identical(konteks, "non_tes")) {
    switch(as.character(ncat),
           "2" = c("rendah", "tinggi"),
           "3" = c("rendah", "sedang", "tinggi"),
           "4" = c("sangat rendah", "rendah", "sedang", "tinggi"),
           c("sangat rendah", "rendah", "sedang", "tinggi", "sangat tinggi"))
  } else if (identical(param, "b")) {
    switch(as.character(ncat),
           "2" = c("mudah", "sulit"),
           "3" = c("mudah", "sedang", "sulit"),
           "4" = c("sangat mudah", "mudah", "sedang", "sulit"),
           c("sangat mudah", "mudah", "sedang", "sulit", "sangat sulit"))
  } else if (identical(param, "g")) {
    switch(as.character(ncat),
           "2" = c("rendah", "tinggi"),
           c("rendah", "sedang", "tinggi"))
  } else {
    switch(as.character(ncat),
           "2" = c("rendah", "tinggi"),
           "3" = c("rendah", "sedang", "tinggi"),
           "4" = c("sangat rendah", "rendah", "sedang", "tinggi"),
           c("sangat rendah", "rendah", "sedang", "tinggi", "sangat tinggi"))
  }
}

# Indeks kategori (1-based) dari nilai terhadap vektor batas terurut:
# v < batas[1] -> 1; batas[i-1] <= v < batas[i] -> i; v >= batas[k] -> k+1.
kelas_tier <- function(v, batas) {
  if (!is.finite(v)) return(NA_integer_)
  sum(v >= batas) + 1L
}

kelas_a <- function(a, cfg) {
  if (!is.finite(a)) return("tidak_valid")
  if (a <= 0) return("negatif")
  if (a > th_val(cfg, "a_tidak_wajar")) return("ekstrem")
  paste0("kat", kelas_tier(a, cfg$a_batas %||% IRT_AMBANG_DEFAULT$a_batas))
}

# mirt memparameterisasi butir dengan intersep d, dengan d = -a * b,
# sehingga tingkat kesukaran/letak butir pulih sebagai b = -d / a.
b_dari_d <- function(d, a) {
  out <- rep(NA_real_, length(d))
  ok <- is.finite(d) & is.finite(a) & abs(a) > 1e-8
  out[ok] <- -d[ok] / a[ok]
  out
}

#' Sebaran theta sampel sebagai pembanding letak butir. Tanpa estimasi
#' theta, pakai rentang plot mirt (-3..3) dan tandai lewat atribut.
sebaran_theta <- function(vals) {
  v <- vals[is.finite(vals)]
  if (length(v) < 10L) {
    out <- c(-3, 3)
    attr(out, "dasar") <- "plot"
    return(out)
  }
  out <- as.numeric(stats::quantile(v, probs = c(0.025, 0.975), names = FALSE))
  attr(out, "dasar") <- "theta"
  out
}

#' Letak butir relatif terhadap sebaran theta, bukan terhadap cutoff absolut.
kelas_b <- function(b, cfg, rentang = NULL) {
  if (!is.finite(b)) return("tidak_valid")
  paste0("kat", kelas_tier(b, cfg$b_batas %||% IRT_AMBANG_DEFAULT$b_batas))
}

#' Peluang tebakan 1/k. Nilai k berasal dari argumen; bila tidak
#' tersedia dipakai ambang n_opsi (0 = tidak diketahui -> NA), sehingga
#' pembanding 1/k dilepas.
peluang_tebakan <- function(k_opsi = NULL, cfg = NULL) {
  k <- suppressWarnings(as.numeric(k_opsi))[1]
  if (is.null(k) || !is.finite(k)) k <- if (!is.null(cfg)) suppressWarnings(as.numeric(th_val(cfg, "n_opsi")))[1] else NA_real_
  if (!is.finite(k) || k < 2) NA_real_ else 1 / k
}

#' g hanya dibandingkan deskriptif dengan peluang tebakan 1/k.
kelas_g <- function(g, k_opsi = NULL, cfg) {
  if (!is.finite(g)) return("tidak_valid")
  paste0("kat", kelas_tier(g, cfg$g_batas %||% IRT_AMBANG_DEFAULT$g_batas))
}

kelas_info <- function(info, cfg) {
  if (!is.finite(info)) return("tidak_valid")
  if (info >= th_val(cfg, "info_tinggi")) return("tinggi")
  if (info >= th_val(cfg, "info_sedang")) return("sedang")
  if (info >= th_val(cfg, "info_rendah")) return("rendah")
  "sangat_rendah"
}

kelas_rel <- function(rxx, cfg) {
  if (!is.finite(rxx)) return("tidak_valid")
  if (rxx >= th_val(cfg, "rel_tinggi"))   return("consequensial")
  if (rxx >= th_val(cfg, "rel_individu")) return("individu")
  if (rxx >= th_val(cfg, "rel_riset"))    return("riset")
  "tidak_memadai"
}

# Label vonis seragam (dipakai badge UI dan kolom status PDF).
vonis_label <- function(status, l = "id") {
  lab <- switch(status %||% "",
    baik        = c(id = "Baik", en = "Good"),
    perhatian   = c(id = "Perhatian", en = "Caution"),
    belum       = c(id = "Belum terpenuhi", en = "Not yet met"),
    belum_diuji = c(id = "Belum diuji", en = "Not tested"),
    c(id = "Informasi", en = "Information"))
  unname(lab[if (identical(l, "en")) "en" else "id"])
}

# Badge status seragam di kartu interpretasi (gaya SEMCompass status_badge).
vonis_badge <- function(status, l = "id") {
  m <- switch(status %||% "",
    baik        = list(cls = "badge-fit",    icon = "fa-solid fa-circle-check"),
    perhatian   = list(cls = "badge-warning", icon = "fa-solid fa-triangle-exclamation"),
    belum       = list(cls = "badge-misfit", icon = "fa-solid fa-circle-xmark"),
    belum_diuji = list(cls = "badge-info",   icon = "fa-solid fa-circle-question"),
    list(cls = "badge-info", icon = "fa-solid fa-circle-info"))
  tags$span(class = paste0("status-badge ", m$cls),
            tags$i(class = m$icon), " ", vonis_label(status, l))
}

# Checklist asumsi & kualitas dari state shared saat ini (kartu Hasil + PDF).
# Status: "baik" | "perhatian" | "belum" | "belum_diuji".
asumsi_checklist <- function(shared, cfg = NULL, l = "id") {
  if (is.null(cfg)) cfg <- interp_cfg(shared)
  tr <- function(x) tr_text(x, l)
  rows <- list()
  add <- function(label, status, ket) {
    rows[[length(rows) + 1L]] <<- data.frame(
      Pemeriksaan = label, Status = status, Keterangan = ket,
      stringsAsFactors = FALSE)
  }
  # Unidimensionalitas
  uni <- shared$unidim_results
  if (is.null(uni)) {
    add(tr("Unidimensionalitas"), "belum_diuji", tr("Belum dijalankan pada sesi ini."))
  } else if (!is.null(uni$error)) {
    add(tr("Unidimensionalitas"), "belum", paste0(tr("Uji gagal"), ": ", uni$error))
  } else {
    rws <- uni$rows
    if (is.null(rws) || nrow(rws) == 0) {
      add(tr("Unidimensionalitas"), "belum_diuji", tr("Belum dijalankan pada sesi ini."))
    } else {
      n_ok <- sum(rws$Aman %in% TRUE, na.rm = TRUE)
      add(tr("Unidimensionalitas"),
          if (n_ok >= nrow(rws)) "baik" else "belum",
          paste0(n_ok, " ", tr("dari"), " ", nrow(rws), " ",
                 tr("dimensi memenuhi kriteria MAP/EVR/ECV/DETECT.")))
    }
  }
  # Independensi lokal
  ld <- shared$ld_results
  if (is.null(ld)) {
    add(tr("Independensi lokal"), "belum_diuji", tr("Belum dijalankan pada sesi ini."))
  } else if (!is.null(ld$error)) {
    add(tr("Independensi lokal"), "belum", paste0(tr("Uji gagal"), ": ", ld$error))
  } else {
    meth <- if (identical(ld$method %||% "", "LD")) "LD Chi-Square" else "Yen's Q3"
    add(tr("Independensi lokal"),
        if (isTRUE((ld$n_flag %||% 0) == 0)) "baik" else "perhatian",
        paste0(ld$n_flag %||% 0, " ", tr("dari"), " ", ld$n_pairs %||% "-",
               " ", tr("pasangan melampaui kriteria"), " (", meth, ")."))
  }
  # Kecocokan model butir
  fitdf <- shared$item_fit
  if (is.null(fitdf) || !"Status" %in% names(fitdf)) {
    add(tr("Kecocokan model butir"), "belum_diuji", tr("Belum dijalankan pada sesi ini."))
  } else {
    n_mis <- sum(grepl("Tidak FIT", as.character(fitdf$Status), fixed = TRUE), na.rm = TRUE)
    add(tr("Kecocokan model butir"),
        if (n_mis == 0) "baik" else "perhatian",
        paste0(n_mis, " ", tr("dari"), " ", nrow(fitdf), " ",
               tr("butir tidak FIT pada alpha"), " ", fp(th_val(cfg, "alpha_fit"), 3, l), "."))
  }
  # Reliabilitas marjinal
  rxx <- suppressWarnings(as.numeric(shared$marginal_rel))[1]
  if (length(rxx) == 0L || is.na(rxx) || !is.finite(rxx)) {
    add(tr("Reliabilitas marjinal"), "belum_diuji", tr("Belum dihitung pada sesi ini."))
  } else {
    k <- kelas_rel(rxx, cfg)
    st <- if (k %in% c("consequensial", "individu")) "baik"
      else if (identical(k, "riset")) "perhatian" else "belum"
    add(tr("Reliabilitas marjinal"), st,
        paste0(tr("Reliabilitas marjinal (empiris)"), " = ", fp(rxx, 3, l), "."))
  }
  do.call(rbind, rows)
}

sem_dari_info <- function(info)
  if (is.finite(info) && info > 0) 1 / sqrt(info) else NA_real_

skew_kurt <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3) return(c(skew = NA_real_, kurt = NA_real_))
  m <- mean(x); s <- sqrt(mean((x - m)^2))
  if (!is.finite(s) || s == 0) return(c(skew = NA_real_, kurt = NA_real_))
  c(skew = mean((x - m)^3) / s^3, kurt = mean((x - m)^4) / s^4 - 3)
}

# Kata yang boleh mengakhiri kalimat tanpa memulainya: titik di depannya
# bukan penanda akhir kalimat.
KAPKAL_SINGKATAN <- c("mis", "dll", "dst", "dkk", "hlm", "spt", "itd", "etc",
                      "eg", "ie", "vs", "no", "vol", "p", "ed", "ca")

#' Kapitalisasi awal kalimat pada teks yang dirakit dari fragmen ambang.
#' Fragmen registri sengaja ditulis huruf kecil supaya bisa ditempel di
#' tengah kalimat; begitu digabung jadi beberapa kalimat, huruf setelah
#' ". " perlu dinaikkan lagi. Titik desimal (0.56) tak pernah jadi trigger
#' karena karakter setelahnya angka, bukan spasi.
kapkal <- function(txt) {
  vapply(as.character(txt), function(x) {
    if (!nzchar(x)) return(x)
    ch <- strsplit(x, "", fixed = TRUE)[[1]]
    ubah <- function(i) {
      if (i <= length(ch) && grepl("[[:lower:]]", ch[i])) ch[i] <<- toupper(ch[i])
    }
    if (grepl("[[:lower:]]", ch[1])) ubah(1L)
    p <- which(ch == "." & seq_along(ch) < length(ch) &
                 c(ch[-1L], "") == " ")
    for (i in p) {
      toks <- strsplit(paste(ch[seq_len(i - 1L)], collapse = ""), "[^[:alnum:]]+")[[1]]
      if (length(toks) && tolower(toks[length(toks)]) %in% KAPKAL_SINGKATAN) next
      j <- i + 2L
      while (j <= length(ch) && !grepl("[[:alpha:]]", ch[j])) j <- j + 1L
      ubah(j)
    }
    paste(ch, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

#' Awalan label butir: kata "Butir"/"Item" tidak boleh menggandakan nama
#' kolom data yang sudah mengandung kata itu (mis. Item_01 di mode EN).
prefiks_butir <- function(item, l) {
  lab <- tr_text("Butir", l)
  if (grepl(paste0("^", lab), as.character(item), ignore.case = TRUE))
    paste0(item, ": ")
  else
    paste0(lab, " ", item, ": ")
}

#' Urai tabel parameter mirt (hasil coef(simplify=TRUE)) menjadi komponen
#' per butir. Menangani IRTpars=TRUE (kolom a/b) dan IRTpars=FALSE
#' (kolom a/d, dengan b dipulihkan sebagai -d/a).
interp_uraikan_params <- function(params, nfact = 1L) {
  if (is.null(params) || nrow(params) == 0) return(list())
  items <- if ("Item" %in% names(params)) as.character(params$Item) else rownames(params)
  cari <- function(pref) {
    cc <- grep(paste0("^", pref, "[0-9]*$"), names(params), value = TRUE)
    if (length(cc) == 0 && pref %in% names(params)) cc <- pref
    cc
  }
  a_cols <- cari("a"); b_cols <- cari("b"); d_cols <- cari("d")
  if (length(a_cols) == 0) return(list())
  lapply(seq_along(items), function(i) {
    av <- suppressWarnings(as.numeric(unlist(params[i, a_cols, drop = FALSE])))
    bv <- if (length(b_cols))
      suppressWarnings(as.numeric(unlist(params[i, b_cols, drop = FALSE])))
    else if (length(d_cols))
      b_dari_d(suppressWarnings(as.numeric(unlist(params[i, d_cols, drop = FALSE]))), av[1])
    else rep(NA_real_, max(1L, length(av)))
    list(
      item    = items[i],
      a       = av,
      b       = bv,
      g       = if ("g" %in% names(params)) suppressWarnings(as.numeric(params[[ "g"]][i])) else NA_real_,
      u       = if ("u" %in% names(params)) suppressWarnings(as.numeric(params[["u"]][i])) else NA_real_,
      n_dim   = length(av),
      n_ambang = length(bv),
      # Lebih dari satu b pada satu dimensi = ambang kategori (politomus).
      politomus = (length(av) <= 1L) && length(bv) > 1L
    )
  })
}

#' Pembangun teks interpretasi satu baris parameter (dikotomus/politomus,
#' unidimensional/multidimensional).
interp_baris_item <- function(row, cfg, l, t, rentang = NULL,
                              fit = NA_character_, alpha_eff = NA_real_,
                              k_opsi = NULL, model_kumulatif = TRUE,
                              frek = NULL, label_dim = NULL) {
  ambil <- function(obj, j) {
    if (is.list(obj)) obj[[min(j, length(obj))]] else obj
  }
  if (isTRUE(row$politomus)) {
    main <- interp_item_poly_text(row$item, row$a[1], row$b, cfg, l, t,
                                  fit = fit, alpha_eff = alpha_eff,
                                  frek = frek, model_kumulatif = model_kumulatif)
    catatan <- if (max(1L, row$n_dim) > 1L)
      paste0(" ", tr_text("Catatan: pada model multidimensi politomus, ambang kategori tidak dapat dipisahkan per dimensi; angka di atas memakai muatan dimensi pertama.", l))
    else ""
    lab <- if (!is.null(label_dim) && max(1L, row$n_dim) > 1L) paste0("(", paste(unlist(label_dim), collapse = "/"), ") ") else ""
    return(paste0(lab, main, catatan))
  }
  nd <- max(1L, row$n_dim)
  vapply(seq_len(nd), function(j) {
    a_j <- if (j <= length(row$a)) row$a[j] else NA_real_
    b_j <- if (length(row$b) == nd) row$b[j] else if (length(row$b) >= 1) row$b[1] else NA_real_
    lab <- if (nd > 1 && !is.null(label_dim)) paste0(row$item, " ", label_dim[j]) else row$item
    interp_item_text(lab, a_j, b_j, cfg, l, t,
                     g = if (j == 1) row$g else NA_real_,
                     k_opsi = k_opsi, fit = fit, alpha_eff = alpha_eff,
                     rentang = ambil(rentang, j))
  }, character(1))
}

#' Metadata butir dari objek model mirt: kelas model, jumlah kategori,
#' dan struktur kategori (kumulatif / non-kumulatif / nominal). Dipakai
#' untuk menentukan diagnosis apa yang sah ditampilkan.
interp_meta_butir <- function(mod) {
  it <- tryCatch(mod@ParObjects$par, error = function(e) NULL)
  if (is.null(it)) return(NULL)
  it <- it[!vapply(it, function(x) inherits(x, "GroupPars"), logical(1))]
  if (length(it) == 0) return(NULL)
  cls <- vapply(it, function(x) class(x)[1], character(1))
  ncat <- tryCatch(vapply(it, function(x) as.integer(x@ncat)[1], integer(1)),
                   error = function(e) rep(NA_integer_, length(it)))
  data.frame(
    class      = cls,
    ncat       = ncat,
    kumulatif  = tolower(cls) %in% c("graded", "gr", "gum", "linear", "shgrp", "shgr"),
    nominal    = tolower(cls) == "nominal",
    stringsAsFactors = FALSE
  )
}

#' Catatan untuk butir nominal (kategori tidak berordon): diagnosis
#' urutan ambang tidak berlaku.
interp_nominal_text <- function(item, l) {
  tr <- function(x) tr_text(x, l)
  kapkal(paste0(prefiks_butir(item, l),
         tr("termasuk dalam model nominal (kategori tidak berordon), sehingga penilaian urutan ambang dan jarak antar kategori tidak berlaku; yang dapat dibaca adalah posisi setiap kategori relatif terhadap kontinum.")))
}

#' Frekuensi tiap kategori respons per butir (untuk menilai dukungan
#' kategori pada model politomus).
interp_frek_kategori <- function(data) {
  if (is.null(data)) return(NULL)
  lapply(as.data.frame(data), function(col) {
    tbl <- table(col[!is.na(col)])
    as.integer(tbl)
  })
}

# ----------------------------------------------------------------
# 4. PEMBANGUN TEKS INTERPRETASI
# ----------------------------------------------------------------
fp <- function(x, digits = 2, l = NULL) {
  out <- rep("-", length(x))
  ok <- is.finite(x)
  if (any(ok)) {
    s <- format(round(x[ok], digits), nsmall = digits, trim = TRUE)
    if (identical(l, "id")) s <- gsub(".", ",", s, fixed = TRUE)
    out[ok] <- s
  }
  out
}

#' Interpretasi satu butir dikotomus (a, b, g bila ada, status fit).
#' cfg/l/t didahulukan agar pemanggilan positional tetap aman.
interp_item_text <- function(item, a, b, cfg, l, t,
                             g = NA_real_, k_opsi = NA_real_,
                             fit = NA_character_, alpha_eff = NA_real_,
                             rentang = NULL) {
  tr <- function(x) tr_text(x, l)
  ka <- kelas_a(a, cfg); kb <- kelas_b(b, cfg, rentang)
  if (ka == "tidak_valid")
    return(paste0(prefiks_butir(item, l), tr("parameter tidak dapat dibaca; interpretasi butiran dilewati.")))

  ncat_a <- length(cfg$a_batas %||% IRT_AMBANG_DEFAULT$a_batas) + 1L
  tier_a <- if (grepl("^kat", ka)) suppressWarnings(as.integer(sub("^kat", "", ka))) else NA_integer_
  a_lab <- if (identical(ka, "negatif")) tr("negatif atau nol: respons butir tidak searah dengan kontinum")
    else if (identical(ka, "ekstrem")) tr("sangat tinggi dan perlu dicurigai (indikasi estimasi tidak stabil)")
    else if (!is.na(tier_a)) tr(kategori_labels(ncat_a, "a")[tier_a])
    else tr("tidak dapat dibaca")
  tu <- tr(t$unit); tth <- tr(t$theta)
  a_makna <- if (identical(ka, "negatif")) {
    tr("arah respons butir berlawanan dengan arah kontinum model; daya beda butir dengan demikian tidak dapat dibaca sebagai bukti diskriminasi dan butir yang bersangkutan perlu ditelaah sebelum digunakan dalam penarikan kesimpulan")
  } else if (identical(ka, "ekstrem")) {
    tr("daya beda yang ekstrem mengindikasikan kemungkinan ketidakstabilan estimasi; prior parameter dan kecocokan model perlu diperiksa sebelum butir digunakan dalam penarikan kesimpulan")
  } else {
    frag_a <- if (tier_a == 1L) {
      if (ncat_a >= 4L) tr("butir memberikan informasi yang sangat terbatas untuk membedakan")
      else tr("butir memberikan informasi yang terbatas untuk membedakan")
    } else if (tier_a == ncat_a) {
      if (ncat_a == 5L) tr("butir memberikan informasi yang sangat baik untuk membedakan")
      else tr("butir memberikan informasi yang baik untuk membedakan")
    } else if (tier_a == 2L && ncat_a >= 4L) tr("butir memberikan informasi yang terbatas untuk membedakan")
    else if (tier_a == ncat_a - 1L && ncat_a >= 4L) tr("butir memberikan informasi yang baik untuk membedakan")
    else tr("butir memberikan informasi yang memadai untuk membedakan")
    suf_a <- if (ncat_a == 5L && tier_a == 5L)
      tr("di sekitar letaknya; letak butir yang sangat sempit tersebut perlu ditelaah lebih lanjut")
    else tr("di sekitar letaknya")
    if (tier_a == 1L) paste0(frag_a, " ", tu, " ", tr("pada kontinum"), " ", tth)
    else paste0(frag_a, " ", tu, " ", suf_a)
  }
  bagian <- paste0(tr(t$a_label), " a = ", fp(a, 2, l), " (", a_lab, "). ", a_makna, ".")

  ncat_b <- length(cfg$b_batas %||% IRT_AMBANG_DEFAULT$b_batas) + 1L
  tier_b <- if (grepl("^kat", kb)) suppressWarnings(as.integer(sub("^kat", "", kb))) else NA_integer_
  b_lab <- if (!is.na(tier_b)) paste0(tr("termasuk kategori"), " ", tr(kategori_labels(ncat_b, "b", t$konteks)[tier_b]))
    else tr("tidak dapat dibaca")
  dasar_b <- if (!is.null(rentang) && identical(attr(rentang, "dasar"), "theta"))
    tr("relatif terhadap sebaran theta sampel") else tr("relatif terhadap rentang plot -3..3 (konvensi visual, bukan cutoff)")
  bagian <- paste0(bagian, " ", tr(t$b_label), " b = ", fp(b, 2, l), " ", tr("pada skala logit"),
                   " (", b_lab, "; ", dasar_b, ").")

  # g hanya dibahas bila model benar-benar menaksirnya (atau jumlah opsi diketahui);
  # pada 1PL/2PL kolom g selalu 0 fix sehingga kalimatnya jadi kebisingan.
  k_diketahui <- !is.null(k_opsi) && length(k_opsi) == 1L && is.finite(k_opsi) && k_opsi > 0
  if (t$tebakan && is.finite(g) && (k_diketahui || g > 0)) {
    kg <- kelas_g(g, k_opsi, cfg)
    chance <- peluang_tebakan(k_opsi, cfg)
    ncat_g <- length(cfg$g_batas %||% IRT_AMBANG_DEFAULT$g_batas) + 1L
    tier_g <- if (grepl("^kat", kg)) suppressWarnings(as.integer(sub("^kat", "", kg))) else NA_integer_
    g_lab <- if (!is.na(tier_g)) paste0(tr("termasuk kategori"), " ", tr(kategori_labels(ncat_g, "g")[tier_g]))
      else tr("tidak dapat dibaca")
    chance_txt <- if (is.finite(chance))
      paste0(" (", tr("peluang tebakan 1/k"), " = ", fp(chance, 2, l), ")") else ""
    bagian <- paste0(bagian, " ", tr("Tebakan semu"), " g = ", fp(g, 2, l), " ",
                     g_lab, chance_txt, ". ",
                     tr("Perbandingan terhadap peluang tebakan bersifat deskriptif karena tidak terdapat ambang baku untuk menilai mutu parameter tebakan."))
  }

  if (!is.na(fit) && is.finite(alpha_eff)) {
    bagian <- paste0(bagian, " ", if (identical(fit, "FIT"))
      tr("Kecocokan butir memenuhi kriteria berdasarkan uji S-X2 pada alpha efektif yang digunakan") else
      paste0(tr("Kecocokan butir tidak memenuhi kriteria berdasarkan uji S-X2 pada alpha efektif"), " = ", fp(alpha_eff, 4, l)), ".")
  }
  kapkal(paste0(prefiks_butir(item, l), bagian))
}

#' Interpretasi butir politomus: ketajaman kategori + penataan ambang.
#' model_kumulatif = TRUE (GRM/GPCM) berarti category disorder tidak
#' terdiagnosis dalam struktur model, jadi tidak divonis.
interp_item_poly_text <- function(item, a, b_vec, cfg, l, t,
                                  fit = NA_character_, alpha_eff = NA_real_,
                                  frek = NULL, model_kumulatif = TRUE) {
  tr <- function(x) tr_text(x, l)
  b_vec <- b_vec[is.finite(b_vec)]
  ka <- kelas_a(a, cfg)
  ncat_a <- length(cfg$a_batas %||% IRT_AMBANG_DEFAULT$a_batas) + 1L
  tier_a <- if (grepl("^kat", ka)) suppressWarnings(as.integer(sub("^kat", "", ka))) else NA_integer_
  a_lab <- if (identical(ka, "negatif")) tr("negatif atau tidak wajar")
    else if (identical(ka, "ekstrem")) tr("ekstrem")
    else if (!is.na(tier_a)) tr(kategori_labels(ncat_a, "a")[tier_a])
    else "-"
  bagian <- paste0(tr(t$a_label), " a = ", fp(a, 2, l), " (", a_lab, ").")
  if (length(b_vec)) {
    bagian <- paste0(bagian, " ", tr("ambang kategori pada kontinum"), " b = ",
                     paste(fp(b_vec, 2, l), collapse = ", "), ".")
    # Generalized difficulty: rerata ambang sebagai ringkasan letak keseluruhan butir.
    mb <- suppressWarnings(mean(b_vec[is.finite(b_vec)]))
    if (is.finite(mb)) {
      ncat_b <- length(cfg$b_batas %||% IRT_AMBANG_DEFAULT$b_batas) + 1L
      tier_b <- kelas_tier(mb, cfg$b_batas %||% IRT_AMBANG_DEFAULT$b_batas)
      lab_b <- tr(kategori_labels(ncat_b, "b", t$konteks)[tier_b])
      bagian <- paste0(bagian, " ",
        paste0(if (identical(t$konteks, "non_tes")) tr("Letak keseluruhan butir (rerata ambang b = ")
               else tr("Kesulitan keseluruhan butir (rerata ambang b = "),
               fp(mb, 2, l), tr(") termasuk kategori"), " ", lab_b, "."))
    }
  }

  terurut <- if (length(b_vec) > 1) all(diff(b_vec) > 0) else NA
  if (isTRUE(terurut)) {
    bagian <- paste0(bagian, " ", tr("Ambang kategori tersusun menaik, yang menunjukkan bahwa setiap kategori tambahan menuntut posisi yang lebih tinggi pada kontinum"),
                     " ", tr(t$theta), ".")
  } else if (isFALSE(terurut)) {
    bagian <- paste0(bagian, " ", if (model_kumulatif)
      paste0(tr("Ambang yang terestimasi tidak menaik terdeteksi. Pada model kumulatif (GRM/GPCM), temuan ini tidak dapat divonis sebagai kategori yang tidak berfungsi karena struktur model mengasumsikan probabilitas kategori yang monoton; penelaahan dilakukan melalui tabel frekuensi kategori atau melalui perbandingan terhadap model non-kumulatif (PCM/RSM) apabila konstruknya memang ordinal tanpa syarat monoton")
      , ".")
      else paste0(tr("Ambang kategori tidak tersusun menaik, yang mengindikasikan adanya kategori yang jarang berfungsi sebagai tingkat antara. Penggabungan atau penataan ulang kategori yang bersangkutan patut dipertimbangkan"), "."))
  } else {
    bagian <- paste0(bagian, " ", tr("Jumlah kategori terlalu sedikit untuk menilai penataan ambang."))
  }

  # Diagnosis kualitas kategori: hanya sah pada model Rasch politomus.
  # frek = frekuensi observasi tiap kategori (panjang = jumlah kategori).
  if (!model_kumulatif && length(b_vec) > 1) {
    jarak <- diff(b_vec)
    lo <- th_val(cfg, "step_logit_min"); hi <- th_val(cfg, "step_logit_max")
    jejak <- vapply(seq_along(jarak), function(i) {
      keterangan <- if (jarak[i] < lo) tr("yang mengindikasikan kategori yang kemungkinan perlu digabungkan")
        else if (jarak[i] > hi) tr("yang mengindikasikan kemungkinan adanya kategori yang kosong atau jarang teramati")
        else ""
      paste0(tr("kategori"), " ", i, " ", tr("ke"), " ", i + 1L, ": ", fp(jarak[i], 2, l), " ", tr("logit"), " (",
             tr("acuan aplikasi"), " ", fp(lo, 2, l), " ", tr("sampai"), " ", fp(hi, 2, l), ")",
             if (nzchar(keterangan)) paste0(" ", keterangan) else "")
    }, character(1))
    bagian <- paste0(bagian, " ",
      tr("Jarak antar ambang (hanya berlaku pada model Rasch politomus non-kumulatif):"), " ",
      paste(jejak, collapse = "; "), ".")
    if (!is.null(frek)) {
      f <- as.numeric(frek)
      jarang <- which(is.finite(f) & f < th_val(cfg, "kat_min_obs"))
      if (length(jarang))
        bagian <- paste0(bagian, " ", tr("Frekuensi kategori berada di bawah minimum yang ditetapkan"), " (",
          fp(th_val(cfg, "kat_min_obs"), 0, l), "): ",
          tr("kategori"), " ", paste(jarang, collapse = ", "),
          " (n = ", paste(fp(f[jarang], 0, l), collapse = ", "), "). ",
          tr("Kategori dengan dukungan observasi yang sangat kecil menghasilkan ambang yang tidak stabil."))
    }
  }

  if (!is.na(fit) && is.finite(alpha_eff)) bagian <- paste0(bagian, " ",
    if (identical(fit, "FIT")) tr("Kecocokan butir memenuhi kriteria berdasarkan uji S-X2 pada alpha efektif yang digunakan")
    else paste0(tr("Kecocokan butir tidak memenuhi kriteria berdasarkan uji S-X2 pada alpha efektif"), " = ", fp(alpha_eff, 4, l)), ".")
  kapkal(paste0(prefiks_butir(item, l), bagian))
}

#' Ringkasan sebaran klasifikasi daya beda.
interp_item_counts_text <- function(vec, cfg, l, label) {
  tr <- function(x) tr_text(x, l)
  batas_a <- cfg$a_batas %||% IRT_AMBANG_DEFAULT$a_batas
  ncat_a <- length(batas_a) + 1L
  labs_a <- kategori_labels(ncat_a, "a")
  tiers <- c("negatif", paste0("kat", seq_len(ncat_a)), "ekstrem")
  hits <- c(tr("negatif/nol"), vapply(labs_a, tr, character(1)), tr("dicurigai tidak wajar"))
  parte <- vapply(seq_along(tiers), function(i) {
    k <- sum(vec == tiers[i], na.rm = TRUE)
    if (k == 0) "" else paste0(k, " ", hits[i])
  }, character(1))
  parte <- parte[nzchar(parte)]
  seg_batas <- c(paste0("a < ", fp(batas_a[1], 2, l), " ", tr(labs_a[1])),
                 if (ncat_a > 2L) vapply(2:(ncat_a - 1L), function(i)
                   paste0(fp(batas_a[i - 1L], 2, l), " \u2264 a < ", fp(batas_a[i], 2, l), " ", tr(labs_a[i])), character(1))
                 else character(0),
                 paste0("a \u2265 ", fp(batas_a[ncat_a - 1L], 2, l), " ", tr(labs_a[ncat_a])))
  paste0(tr("Distribusi"), " ", tr(label), " ", tr("menunjukkan"), ": ",
         if (length(parte)) paste(parte, collapse = ", ") else tr("tidak ada butir yang terbaca"),
         ". (", tr("Batas aktif"), ": ", paste(seg_batas, collapse = "; "),
         "; a > ", fp(th_val(cfg, "a_tidak_wajar"), 2, l), " ", tr("dicurigai tidak wajar"), ")")
}

#' Ringkasan letak butir terhadap sebaran theta.
interp_b_counts_text <- function(vec, rentang, cfg, l, konteks = "tes") {
  tr <- function(x) tr_text(x, l)
  dasar <- if (!is.null(rentang) && identical(attr(rentang, "dasar"), "theta"))
    paste0(tr("sebaran theta sampel 2,5-97,5 persentil"), " [", fp(rentang[1], 2, l), ", ", fp(rentang[2], 2, l), "]")
    else tr("rentang plot -3..3 (tidak ada estimasi theta untuk pembanding)")
  batas_b <- cfg$b_batas %||% IRT_AMBANG_DEFAULT$b_batas
  ncat_b <- length(batas_b) + 1L
  labs_b <- kategori_labels(ncat_b, "b", konteks)
  parte_b <- vapply(seq_len(ncat_b), function(i) {
    k <- sum(vec == paste0("kat", i), na.rm = TRUE)
    if (k == 0) "" else paste0(k, " ", tr(labs_b[i]))
  }, character(1))
  parte_b <- parte_b[nzchar(parte_b)]
  seg_batas_b <- c(paste0("b < ", fp(batas_b[1], 2, l), " ", tr(labs_b[1])),
                   if (ncat_b > 2L) vapply(2:(ncat_b - 1L), function(i)
                     paste0(fp(batas_b[i - 1L], 2, l), " \u2264 b < ", fp(batas_b[i], 2, l), " ", tr(labs_b[i])), character(1))
                   else character(0),
                   paste0("b \u2265 ", fp(batas_b[ncat_b - 1L], 2, l), " ", tr(labs_b[ncat_b])))
  paste0(tr("Distribusi letak butir terhadap"), " ", dasar, " ", tr("menunjukkan"), ": ",
         if (length(parte_b)) paste(parte_b, collapse = ", ") else tr("tidak ada butir yang terbaca"),
         " (", tr("Batas aktif"), ": ", paste(seg_batas_b, collapse = "; "), ").")
}

#' Sebaran estimasi theta. Tidak ada vonis numerik SD terhadap 1:
#' menyusutnya SD adalah sifat estimator Bayesian, bukan bukti mutu.
interp_theta_sebaran_text <- function(vals, cfg, l, t, method = NULL) {
  tr <- function(x) tr_text(x, l)
  v <- vals[is.finite(vals)]
  if (length(v) < 2L) return(tr("Estimasi theta tidak cukup untuk disimpulkan."))
  m <- mean(v); s <- stats::sd(v); sk <- skew_kurt(v)
  out <- paste0(tr("Sebaran estimasi theta dibaca untuk menilai apakah instrumen membedakan individu pada konstruk yang diukur."), " ",
    tr("Rata-rata"), " theta = ", fp(m, 2, l), ", ", tr("simpangan baku"), " = ", fp(s, 2, l), ", ",
                tr("rentang"), " [", fp(min(v), 2, l), ", ", fp(max(v), 2, l), "].")
  if (s < th_val(cfg, "sd_konstan")) {
    out <- c(out, tr("Seluruh estimasi theta nyaris identik, yang menunjukkan bahwa instrumen tidak membedakan individu pada konstruk yang diukur pada sebaran ini."))
  } else {
    mk <- toupper(substr(method %||% "EAP", 1, 3))
    out <- c(out, paste0(tr("Simpangan baku estimasi tidak dinilai terhadap angka 1 secara otomatis karena tidak ada konvensi baku untuk itu."),
                         " ", if (mk %in% c("EAP", "MAP"))
                           paste0(tr("Pada metode estimasi Bayesian seperti"), " ", mk, " ",
                                  tr("estimasi ekstrem menyusut ke arah mean prior, jadi SD estimasi umumnya lebih kecil dari SD kemampuan populasi; untuk presisi gunakan reliabilitas marjinal dan SEM, bukan SD estimasi."))
                         else tr("Pada metode likelihood (ML/WLE), sebaran estimasi tidak menyusut; presisi tetap dibaca melalui SEM dan reliabilitas marjinal."),
                         " ", tr("Varians yang dipakai sebagai ukuran sebaran konstruk adalah varians latent hasil estimasi populasi, bukan varians skor estimasi individual.")))
  }
  out <- c(out, paste0(tr("Skewness"), " = ", fp(sk[["skew"]], 2, l), ", ", tr("excess kurtosis"), " = ",
    fp(sk[["kurt"]], 2, l), ". ",
    if (!is.finite(sk[["skew"]])) tr("Bentuk sebaran tidak dapat dinilai.")
    else if (abs(sk[["skew"]]) < 0.5) tr("Sebaran estimasi relatif simetris terhadap rata-rata.")
    else if (sk[["skew"]] > 0) tr("Sebaran condong ke kanan, yang menunjukkan bahwa mayoritas peserta berada di bawah rata-rata.")
    else tr("Sebaran condong ke kiri, yang menunjukkan bahwa mayoritas peserta berada di atas rata-rata.")))
  if (!t$tebakan)
    out <- c(out, tr("Pada instrumen non-tes, posisi pada kontinum dibaca sebagai tingkat konstruk yang diungkap responden, bukan sebagai benar atau salah menjawab."))
  out
}

#' Interpretasi yang menyesuaikan metode estimasi theta.
interp_metode_theta_text <- function(method, l) {
  tr <- function(x) tr_text(x, l)
  key <- toupper(substr(method %||% "EAP", 1, 3))
  body <- switch(key,
    "ML"  = paste0(
      tr("Metode ML memaksimalkan fungsi likelihood tanpa prior sehingga estimasi tidak mengalami penyusutan; dengan demikian, simpangan baku sebaran estimasi dapat dibaca secara langsung sebagai sebaran kemampuan."),
      " ", tr("Keterbatasan metode ini adalah estimasi tidak terdefinisi untuk pola respons sempurna (seluruh benar atau seluruh salah) karena estimator divergen; untuk individu berpola semacam itu, metode WLE atau EAP patut digunakan."),
      " ", tr("Interval kredibel tidak tersedia secara otomatis karena tidak adanya prior; perbandingan antar-individu dilakukan melalui SEM yang dilaporkan.")),
    "WLE" = paste0(
      tr("WLE memboboti fungsi likelihood sehingga estimasi tetap hingga untuk pola respons ekstrem, dengan bias pada ekor sebaran yang lebih kecil daripada EAP."),
      " ", tr("Karena metode ini bukan posterior penuh, SE yang dilaporkan merupakan aproksimasi dari informasi terboboti; interval yang dibentuk darinya dibaca dengan kehati-hatian."),
      " ", tr("Tidak terdapat penyusutan oleh prior, sehingga sebaran estimasi cenderung lebih lebar dibandingkan EAP pada data yang sama.")),
    "MAP" = paste0(
      tr("MAP mengambil modus posterior dengan penegakan prior secara penuh, sehingga penyusutan ke arah mean prior lebih kuat daripada EAP."),
      " ", tr("Estimasi ekstrem dengan demikian tertarik lebih jauh ke tengah; ekor sebaran tidak dibaca sebagai konstruk aktual tanpa pemeriksaan terhadap prior yang digunakan."),
      " ", tr("SE dihitung dari kelengkungan posterior pada modus, dengan asumsi bentuk posterior mendekati normal di sekitar modus.")),
    paste0( # EAP dan lainnya
      tr("EAP merupakan mean posterior theta bersyarat pada pola respons, yang dihitung melalui integrasi numerik."),
      " ", tr("EAP menyusut estimasi ekstrem ke arah mean prior; konsekuensinya, sebaran estimasi menyempit dan selisih kecil antar-individu tidak dibaca sebagai perbedaan substantif."),
      " ", tr("SE posterior tersedia sehingga interval kredibel theta +/- 1,96*SE dapat dibentuk secara sah dan digunakan untuk membandingkan antar-individu.")))
  paste0(tr("Metode estimasi"), ": ", key, ". ", body)
}

#' Interval kredibel individual + uji beda terhadap pembanding.
interp_individu_text <- function(theta, se, theta_ref = NA_real_, se_ref = NA_real_, l) {
  tr <- function(x) tr_text(x, l)
  if (!is.finite(se)) return(tr("Standar error tidak tersedia pada metode estimasi ini; interval kredibel dan uji beda individu tidak dapat dibentuk."))
  out <- paste0(tr("Theta"), " = ", fp(theta, 2, l), ", ", tr("SE"), " = ", fp(se, 2, l), "; ",
    tr("interval kredibel 95% berada pada"), " [", fp(theta - 1.96 * se, 2, l), ", ", fp(theta + 1.96 * se, 2, l), "].")
  if (is.finite(theta_ref) && is.finite(se_ref)) {
    d <- theta - theta_ref; se_d <- sqrt(se^2 + se_ref^2)
    out <- c(out, paste0(tr("Selisih dengan individu pembanding"), " = ", fp(d, 2, l), ", ",
      tr("SE selisih"), " = ", fp(se_d, 2, l), ". ",
      if (abs(d) > 1.96 * se_d) tr("Selisih tersebut melampaui ketidakpastian gabungan kedua estimasi pada taraf 5%, sehingga perbedaan dinilai nyata secara statistik.")
      else tr("Selisih tersebut tidak melampaui ketidakpastian gabungan kedua estimasi, sehingga perbedaan dinilai belum nyata secara statistik.")))
  }
  out
}

#' Interpretasi fungsi informasi tes dengan pita presisi.
interp_tif_text <- function(theta_grid, info_grid, cfg, l, t,
                            arah_label = NULL, nf = 1L) {
  tr <- function(x) tr_text(x, l)
  ok <- is.finite(info_grid)
  if (!any(ok)) return(tr("Informasi tes tidak dapat dihitung pada rentang ini."))
  tg <- theta_grid[ok]; ig <- info_grid[ok]
  hi <- which(ig >= th_val(cfg, "info_tinggi"))
  mid <- which(ig >= th_val(cfg, "info_sedang") & ig < th_val(cfg, "info_tinggi"))
  lo <- which(ig <  th_val(cfg, "info_rendah"))
  out <- tr("Fungsi informasi tes menunjukkan presisi pengukuran pada setiap titik kemampuan; semakin tinggi informasi, semakin kecil galat pengukuran (SEM = 1/sqrt(I)).")
  out <- c(out, paste0(tr("Puncak fungsi informasi tes dicapai pada theta"), " = ", fp(tg[which.max(ig)], 2, l), ", ",
    tr("dengan informasi sebesar"), " ", fp(max(ig), 2, l), " ", tr("dan SEM pengukuran minimum sebesar"), " ",
    fp(sem_dari_info(max(ig)), 2, l), " ", tr("(SEM = 1/sqrt(I), yang bersifat asimptotik).")))
  # Pita presisi diturunkan dari tier reliabilitas berujukan melalui
  # identitas SEM = 1/sqrt(I): ekuivalensi reliabilitas r = 1 - 1/I.
  band_txt <- function(I_thr, below = FALSE) {
    I_thr <- suppressWarnings(as.numeric(I_thr))
    if (!is.finite(I_thr) || I_thr <= 0) return("")
    r_eq <- 1 - 1 / I_thr
    s_eq <- sqrt(1 - r_eq)
    if (below)
      paste0(tr("setara reliabilitas"), " < ", fp(r_eq, 2, l), tr("; SEM > "), fp(s_eq, 2, l))
    else
      paste0(tr("setara reliabilitas"), " >= ", fp(r_eq, 2, l), tr("; SEM <= "), fp(s_eq, 2, l))
  }
  out <- c(out, paste0(tr("Wilayah presisi tinggi"), " (I >= ", fp(th_val(cfg, "info_tinggi"), 2, l),
    if (nzchar(band_txt(th_val(cfg, "info_tinggi")))) paste0("; ", band_txt(th_val(cfg, "info_tinggi"))) else "", ") ",
    if (length(hi)) paste0(tr("berada pada theta"), " [", fp(min(tg[hi]), 2, l), ", ", fp(max(tg[hi]), 2, l), "].")
    else tr("tidak tercapai pada rentang ini; penyempitan fokus pengukuran atau penambahan butir yang relevan patut dipertimbangkan.")))
  out <- c(out, paste0(tr("Wilayah presisi menengah"), " (I >= ", fp(th_val(cfg, "info_sedang"), 2, l),
    if (nzchar(band_txt(th_val(cfg, "info_sedang")))) paste0("; ", band_txt(th_val(cfg, "info_sedang"))) else "", ") ",
    if (length(mid)) paste0(tr("berada pada theta"), " [", fp(min(tg[mid]), 2, l), ", ", fp(max(tg[mid]), 2, l), "].")
    else tr("tidak muncul pada rentang yang ditampilkan.")))
  out <- c(out, paste0(tr("Wilayah presisi rendah"), " (I < ", fp(th_val(cfg, "info_rendah"), 2, l),
    if (nzchar(band_txt(th_val(cfg, "info_rendah"), below = TRUE))) paste0("; ", band_txt(th_val(cfg, "info_rendah"), below = TRUE)) else "", ") ",
    if (length(lo)) paste0(tr("berada pada theta"), " [", fp(min(tg[lo]), 2, l), ", ", fp(max(tg[lo]), 2, l), "]; ",
      tr("skor pada wilayah tersebut tidak memadai untuk keputusan pada tataran individual."))
    else tr("tidak muncul pada rentang yang ditampilkan.")))
  out <- c(out, tr("Pemetaan pita presisi mengikuti identitas SEM = 1/sqrt(I) pada skala standar dan tier reliabilitas yang dirujuk aplikasi (Nunnally, 1978/1994; AERA/APA/NCME, 2014); ambang dapat diubah di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi)."))
  if (!t$tebakan)
    out <- c(out, tr("Untuk instrumen non-tes, pita presisi ini berlaku pada kontinum konstruk yang diukur, bukan pada kebenaran respons."))
  if (isTRUE(nf >= 2L) && length(arah_label) == 1L &&
      !is.na(arah_label) && nzchar(arah_label)) {
    out <- c(out, paste0(
      tr("Informasi ini dihitung pada arah baca: "), arah_label, ". ",
      tr("TIF MIRT bersifat direksional; angka hanya bermakna dan dapat dibandingkan pada arah baca yang sama.")
    ))
  }
  out
}

#' Narasi otomatis peta informasi tes multidimensi (grid ThetaX x ThetaY).
interp_mirt_map_text <- function(df, cfg, l) {
  tr <- function(x) tr_text(x, l)
  if (is.null(df) || !all(c("ThetaX", "ThetaY", "Information") %in% names(df)))
    return(character(0))
  ok <- is.finite(df$Information)
  if (!any(ok)) return(tr("Peta informasi tidak dapat dihitung pada bidang ini."))
  pk <- df[which.max(ifelse(ok, df$Information, -Inf)), ]
  share_ge <- function(thr) mean(df$Information[ok] >= thr, na.rm = TRUE)
  share_lt <- function(thr) mean(df$Information[ok] < thr, na.rm = TRUE)
  c(
    tr("Peta informasi tes menunjukkan presisi pengukuran pada bidang dua dimensi yang dipetakan."),
    paste0(tr("Puncak informasi dicapai pada ThetaX = "), fp(pk$ThetaX, 2, l),
           tr(" dan ThetaY = "), fp(pk$ThetaY, 2, l),
           tr(", dengan informasi sebesar "), fp(pk$Information, 2, l),
           tr(" (SEM = "), fp(sem_dari_info(pk$Information), 2, l), ")."),
    paste0(tr("Proporsi bidang pada presisi tinggi (I >= "), fp(th_val(cfg, "info_tinggi"), 2, l),
           tr(") adalah "), fp(100 * share_ge(th_val(cfg, "info_tinggi")), 1, l), "%; ",
           tr("proporsi pada presisi rendah (I < "), fp(th_val(cfg, "info_rendah"), 2, l),
           tr(") adalah "), fp(100 * share_lt(th_val(cfg, "info_rendah")), 1, l), "%.")
  )
}

#' Letak butir (b) per dimensi dominan dari objek model (untuk Wright map).
wright_item_locations <- function(mod_obj) {
  ep <- tryCatch(extract_item_params(mod_obj), error = function(e) NULL)
  if (is.null(ep)) return(NULL)
  ok <- is.finite(ep$b1)
  if (!any(ok)) return(NULL)
  data.frame(Item = ep$items[ok], Dimensi = paste0("F", ep$dom[ok]),
             b = ep$b1[ok], stringsAsFactors = FALSE)
}

#' Narasi otomatis Wright map: cakupan peserta dalam rentang letak butir dan
#' celah antarbutir terbesar per dimensi.
interp_wright_text <- function(theta_by_dim, loc_df, cfg, l) {
  tr <- function(x) tr_text(x, l)
  if (is.null(theta_by_dim) || !length(theta_by_dim) ||
      is.null(loc_df) || !nrow(loc_df) || !"b" %in% names(loc_df))
    return(character(0))
  out <- tr("Wright map menempatkan sebaran peserta dan letak butir pada satu sumbu yang sama sehingga keselarasan pengukuran dengan kemampuan peserta dapat dibaca secara langsung.")
  for (j in seq_along(theta_by_dim)) {
    th <- suppressWarnings(as.numeric(theta_by_dim[[j]]))
    th <- th[is.finite(th)]
    bb <- sort(unique(suppressWarnings(as.numeric(
      loc_df$b[loc_df$Dimensi == paste0("F", j)]))))
    bb <- bb[is.finite(bb)]
    if (!length(th) || !length(bb)) next
    inside <- mean(th >= min(bb) & th <= max(bb))
    gap_txt <- ""
    if (length(bb) >= 2L) {
      gaps <- diff(bb); gi <- which.max(gaps)
      gap_txt <- paste0(tr("celah terbesar antara butir berurutan berada pada rentang "),
                        fp(bb[gi], 1, l), tr(" sampai "), fp(bb[gi + 1L], 1, l),
                        tr(" (lebar "), fp(gaps[gi], 1, l),
                        tr(" logit), wilayah dengan informasi butir paling jarang."))
    }
    lab_j <- if (length(theta_by_dim) == 1L) tr("Dimensi")
      else paste0(tr("Dimensi"), " F", j)
    out <- c(out, paste0(lab_j, ": ", fp(100 * inside, 1, l), "% ",
                         tr("peserta berada dalam rentang letak butir ["),
                         fp(min(bb), 1, l), ", ", fp(max(bb), 1, l), "]; ", gap_txt))
  }
  out
}

#' Interpretasi reliabilitas menurut tier tujuan keputusan.
interp_rel_text <- function(rxx, cfg, l) {
  tr <- function(x) tr_text(x, l)
  if (!is.finite(rxx)) return(tr("Reliabilitas marjinal tidak dapat dihitung untuk model ini (mis. sebagian kasus MIRT)."))
  k <- kelas_rel(rxx, cfg)
  verdict <- switch(k,
    consequensial = tr("Tier tertinggi terpenuhi; dengan demikian, estimasi individual dapat digunakan untuk keputusan berakibat serius dengan justifikasi psikometrik yang memadai."),
    individu      = tr("Reliabilitas memenuhi tier untuk keputusan individual, tetapi belum memenuhi tier untuk keputusan yang berakibat serius."),
    riset         = tr("Reliabilitas memenuhi tier untuk analisis kelompok dan penelitian; klaim pada tataran individual belum seharusnya ditarik karena selisih kecil antar-individu masih rawan oleh galat acak."),
    tr("Reliabilitas berada di bawah acuan bahkan untuk keperluan penelitian; jumlah butir, kecocokan model, dan mutu parameter butir perlu ditelaah sebelum kesimpulan ditarik."))
  paste0(tr("Reliabilitas marjinal merangkum presisi relatif estimasi kemampuan laten yang dihasilkan model."), " ",
    tr("Reliabilitas marjinal (empiris)"), " = ", fp(rxx, 3, l), ". ", verdict, " ",
    tr("Acuan bertingkat yang digunakan (Nunnally, 1978/1994) adalah"), " \u2265 ", fp(th_val(cfg, "rel_riset"), 2, l), " ",
    tr("untuk penelitian/pemetaan kelompok"), "; \u2265 ", fp(th_val(cfg, "rel_individu"), 2, l), " ",
    tr("untuk keputusan individual"), "; ", tr("dan"), " \u2265 ", fp(th_val(cfg, "rel_tinggi"), 2, l), " ",
    tr("untuk keputusan berakibat serius"), ". ",
    tr("Standards for Educational and Psychological Testing (AERA/APA/NCME, 2014) menegaskan bahwa tidak terdapat ambang universal, sehingga ambang yang digunakan perlu dibenarkan menurut konsekuensi keputusan yang diambil."))
}

#' Label alpha yang berlaku untuk dipakai dalam kalimat ("p > 0.050").
interp_alfa_label <- function(cfg, n_items, l) {
  paste0("p > ", fp(th_val(cfg, "alpha_fit"), 3, l))
}

#' Kalimat status FIT dengan alpha nominal.
interp_fit_text <- function(n_total, n_misfit, alpha_base, alpha_eff, cfg, l) {
  tr <- function(x) tr_text(x, l)
  alpha <- th_val(cfg, "alpha_fit")
  paste0(tr("Uji kecocokan butir menilai kesesuaian pola respons tiap butir dengan model yang diestimasi."), " ",
    tr("Suatu butir dinyatakan FIT apabila nilai-p uji kecocokannya melampaui alpha yang digunakan."), " ",
    tr("Alpha uji kecocokan"), " = ", fp(alpha, 3, l), ". ",
    tr("Pada sampel besar, S-X2 cenderung signifikan meskipun deviasi kurva butir secara praktis kecil; dengan demikian, misfit tidak merupakan perintah otomatis untuk menghapus butir."))
}

#' Kelayakan sampel untuk estimasi parameter.
interp_n_text <- function(n_resp, n_items, cfg, l) {
  tr <- function(x) tr_text(x, l)
  lo <- th_val(cfg, "n_total_min")
  rasio <- if (is.finite(n_items) && n_items > 0) n_resp / n_items else NA_real_
  out <- paste0(tr("Jumlah respons"), " N = ", fp(n_resp, 0, l), ", ", tr("butir"), " = ", fp(n_items, 0, l),
    if (is.finite(rasio)) paste0(", ", tr("rasio responden per butir"), " = ", fp(rasio, 1, l), ".") else ".",
    " ", if (is.finite(n_resp) && n_resp < lo)
      paste0(tr("Berada di bawah acuan aplikasi"), " N >= ", fp(lo, 0, l), " ",
             tr("untuk estimasi parameter 2 parameter yang stabil; interpretasi parameter butir perlu dibaca sebagai indikasi, bukan estimasi presisi"), ".")
    else paste0(tr("Memenuhi acuan aplikasi"), " N >= ", fp(lo, 0, l), " ",
                tr("yang mengacu pada studi simulasi estimasi 2PL/MIRT (Jiang, Wang & Weiss, 2016; Reise & Yu, 1990; Forero et al., 2009)"), "."))
  c(out, tr("Rasio populer \"10/20/30 responden per butir\" berasal dari tradisi analisis faktor dan bukan merupakan syarat dalam IRT, sehingga rasio tersebut tidak digunakan sebagai dasar vonis dalam aplikasi ini."))
}

#' Interpretasi unidimensionalitas: deskriptif kumulatif, tanpa cutoff formal.
interp_uni_text <- function(eigen_vec, cfg, l) {
  tr <- function(x) tr_text(x, l)
  e <- eigen_vec[is.finite(eigen_vec)]
  if (length(e) < 2) return(tr("Ekstraksi faktor tidak menghasilkan cukup eigenvalue untuk dinilai."))
  r <- e[1] / max(e[2], 1e-8)
  paste0(tr("Unidimensionalitas ditelaah melalui dominasi faktor pertama pada matriks korelasi antarbutir."), " ",
    tr("Rasio eigenvalue faktor pertama terhadap kedua"), " = ", fp(r, 2, l), " (",
    tr("indikator deskriptif"), "; ", tr("patokan aplikasi"), " = ", fp(th_val(cfg, "rasio_eigen"), 2, l), "). ",
    tr("Tidak terdapat cutoff formal untuk unidimensionalitas: rasio atribusi 4:1 yang sering dikutip (Hattie, 1985) terbukti tidak konsisten, sehingga angka ini dibaca bersama uji esensialitas (DIMTEST/ATBHI), magnitudo korelasi antar-faktor, dan makna konten konstruk sebelum menyimpulkan bahwa data bersifat unidimensional atau multidimensional."))
}

#' Interpretasi DIF: jujur soal magnitudo, tanpa pita MH delta untuk LRT/Wald.
#' `effect_df` (opsional) berisi effect size per butir untuk konteks sampel besar.
interp_dif_text <- function(n_items, n_sig, alpha, metode = "lrt", l,
                            effect_df = NULL, sd_ref = NA_real_, dif_df = NULL) {
  tr <- function(x) tr_text(x, l)
  out <- if (n_sig == 0)
    paste0(tr("Seluruh butir yang diuji tidak menunjukkan perbedaan fungsi butir secara statistik"), " ",
           tr("pada alpha"), " = ", fp(alpha, 3, l), ". ",
           tr("Kesimpulan ini terbatas pada uji yang dijalankan: ketiadaan hasil signifikan berarti uji tidak mendeteksi perbedaan, dan bukan merupakan bukti keadilan absolut."))
  else paste0(tr("Terdapat"), " ", n_sig, " ", tr("dari"), " ", n_items, " ", tr("butir yang menunjukkan perbedaan fungsi butir secara statistik"),
              " (", tr("alpha"), " = ", fp(alpha, 3, l), ").")
  out <- c(tr("Analisis DIF bertujuan untuk memeriksa apakah sebuah butir bekerja berbeda antar kelompok pada tingkat kemampuan yang sama."), out)
  metode_txt <- switch(tolower(substr(metode %||% "lrt", 1, 3)),
    wal = tr("Metode Wald menguji selisih koefisien antar kelompok; hasilnya sensitif terhadap besar sampel dan terhadap ketidaksetaraan presisi estimasi antar kelompok."),
    tr("Metode perbandingan model (likelihood ratio) menguji perbedaan parameter butir antar kelompok; pada sampel besar, perbedaan yang kecil secara praktis pun dapat mencapai signifikansi."))
  # Magnitudo per butir terindikasi: statistik uji, p tersesuaikan, dan Δb bila tersedia
  mag_txt <- NULL
  if (!is.null(dif_df) && is.data.frame(dif_df) && "Status" %in% names(dif_df) && "Item" %in% names(dif_df) && n_sig > 0) {
    st_chr <- as.character(dif_df$Status)
    sel <- dif_df[grepl("DIF", st_chr, fixed = TRUE) & !grepl("Tidak", st_chr, fixed = TRUE), , drop = FALSE]
    if (nrow(sel)) {
      parte <- vapply(seq_len(nrow(sel)), function(i) {
        ps <- if ("Parameter" %in% names(sel)) as.character(sel$Parameter[i])[1] %||% "-" else "-"
        stx <- if ("Statistic" %in% names(sel)) fp(sel$Statistic[i], 2, l) else "-"
        adj <- if ("adj_p" %in% names(sel)) fp(sel$adj_p[i], 3, l) else "-"
        db <- ""
        if ("Delta_b" %in% names(sel)) {
          dv <- suppressWarnings(as.numeric(sel$Delta_b[i]))[1]
          if (is.finite(dv)) db <- paste0("; \u0394b = ", fp(dv, 2, l))
        }
        paste0(sel$Item[i], " (", ps, "; ", tr("statistik"), " = ", stx, "; ",
               tr("p tersesuaikan"), " = ", adj, db, ")")
      }, character(1))
      mag_txt <- paste0(tr("Besar pengaruh terindikasi"), ": ", paste(parte, collapse = ", "), ".")
    }
  }
  out <- c(out, metode_txt, mag_txt,
    tr("Pita magnitudo |delta| < 1,0 / 1,0-1,5 / \u2265 1,5 hanya berlaku untuk prosedur standardized delta Holland-Wainer (MH/ETS) dan dengan sengaja tidak digunakan untuk hasil LRT/Wald pada bagian ini."),
    tr("Yang dilaporkan meliputi selisih parameter (misalnya tingkat kesukaran antar kelompok) beserta arah perbedaannya, yang selanjutnya ditelaah berdasarkan konten butir untuk menentukan apakah perbedaan tersebut bersifat substantif."))
  # Effect size: pemberat bila sampel besar membuat selisih kecil tetap signifikan.
  if (is.finite(sd_ref) && sd_ref > 0) {
    out <- c(out, paste0(
      tr("Acuan magnitudo praktis"), ": ",
      tr("setengah SD theta sampel"), " ~ ", fp(sd_ref / 2, 3),
      ". ",
      tr("Selisih parameter yang jauh lebih kecil dari acuan tersebut umumnya tidak substantif secara praktis, meskipun nilai-p mencapai signifikansi pada sampel besar."),
      " ",
      theory_note_dif_effect(l)
    ))
  }
  out
}

theory_note_dif_effect <- function(l) {
  txt <- if (identical(l, "en")) {
    "Effect sizes for IRT DIF are context-dependent: compare the group difference in item parameters against the practical purpose of the test."
  } else {
    "Effect size DIF IRT bergantung konteks: bandingkan selisih parameter butir antar kelompok dengan tujuan praktis penggunaan tes."
  }
  tags$span(style = "font-size:0.88em; color:var(--text-muted); font-style:italic;", paste0(" (", txt, " Chalmers, 2012)"))
}

#' Besar penyimpangan butir misfit (S-X2 dan nilai-p per butir), atau NULL
#' bila tidak ada butir misfit. Dipakai kartu item-fit dan PDF.
interp_misfit_magnitudes <- function(fit_df, l) {
  tr <- function(x) tr_text(x, l)
  if (is.null(fit_df) || !is.data.frame(fit_df) ||
      !"Status" %in% names(fit_df) || !"Item" %in% names(fit_df)) return(NULL)
  mis <- fit_df[grepl("Tidak FIT", as.character(fit_df$Status), fixed = TRUE), , drop = FALSE]
  if (!nrow(mis)) return(NULL)
  stat_col <- intersect(c("ChiSquare", "S_X2", "X2", "stat"), names(mis))[1]
  p_col <- intersect(c("p_value", "p.S_X2", "p.X2", "p"), names(mis))[1]
  parte <- vapply(seq_len(nrow(mis)), function(i) {
    stx <- if (!is.na(stat_col)) fp(mis[[stat_col]][i], 2, l) else "-"
    pv <- "-"
    if (!is.na(p_col)) {
      p <- suppressWarnings(as.numeric(mis[[p_col]][i]))[1]
      pv <- if (is.finite(p) && p < 0.001) tr("< 0,001") else fp(p, 3, l)
    }
    paste0(mis$Item[i], " (S-X2 = ", stx, "; p = ", pv, ")")
  }, character(1))
  paste0(tr("Besar penyimpangan butir misfit (S-X2; nilai-p):"), " ", paste(parte, collapse = ", "), ".")
}

#' Kualifikasi kekuatan bukti unidimensionalitas dari jarak indeks ke ambang.
unidim_strength <- function(evr, ecv, batas_evr, aman, l) {
  tr <- function(x) tr_text(x, l)
  if (!is.finite(evr) || !is.finite(ecv)) return("")
  evr_ok <- evr >= batas_evr; ecv_ok <- ecv >= 0.70
  if (isTRUE(aman)) {
    if (evr >= 1.5 * batas_evr && ecv >= 0.85)
      tr("Bukti dinilai kuat karena nilai indeks melampaui acuan dengan margin yang besar.")
    else
      tr("Bukti dinilai memadai namun dekat dengan ambang; interpretasi dilakukan dengan kualifikasi.")
  } else {
    near <- (!evr_ok && evr >= 0.8 * batas_evr) || (!ecv_ok && ecv >= 0.60)
    if (near) tr("Hasil berada dekat ambang; penelaahan lanjutan diperlukan sebelum menyimpulkan.")
    else tr("Bukti dinilai lemah karena indeks berada jauh di bawah acuan.")
  }
}

#' Narasi dua paragraf uji unidimensi dari satu hasil check_dimensionality:
#' (1) sintesis bukti empiris dengan kata hubung selaras/kontras, lalu
#' (2) implikasi praktis dan rekomendasi model. Dipakai kartu Evaluasi dan
#' PDF agar bunyinya identik. Ambang inti sama dengan mesin vonis:
#' EVR >= 3 dan ECV >= 0,70; klasifikasi DETECT mengikuti Jang & Roussos
#' (2007) dan Zhang (2007) sebagaimana didokumentasikan sirt.
interp_unidim_narrative <- function(detail, l = "id") {
  tt2 <- function(id_txt, en_txt) if (identical(l, "en")) en_txt else id_txt
  vacio <- list(synthesis = "", implication = "", recommendation = "", per_index = list())
  if (is.null(detail)) return(vacio)
  m <- suppressWarnings(as.numeric(detail$step_1_map$m_min))
  evr <- suppressWarnings(as.numeric(detail$step_2_evr$evr))
  ecv <- suppressWarnings(as.numeric(detail$step_3_ecv$ecv_value))
  det <- suppressWarnings(as.numeric(detail$step_4_detect$detect))
  n_pa <- suppressWarnings(as.numeric(detail$step_0_parallel$n_factors_pa))
  fv <- detail$final_verdict
  evr_ok <- is.finite(evr) && evr >= 3.0
  ecv_ok <- is.finite(ecv) && ecv >= 0.70
  pct_ecv <- if (is.finite(ecv)) fp(ecv * 100, 1, l) else "-"
  pct_sisa <- if (is.finite(ecv)) fp((1 - ecv) * 100, 1, l) else "-"

  if (!is.finite(m)) {
    sint <- tt2("Nilai MAP tidak tersedia, sehingga sintesis bukti bertumpu pada EVR, ECV, analisis paralel, dan DETECT.",
                "The MAP value is unavailable, so the evidence synthesis rests on EVR, ECV, parallel analysis, and DETECT.")
  } else if (m == 1 && evr_ok && ecv_ok) {
    sint <- paste0(
      tt2("Sejalan dengan hasil Velicer's MAP yang merekomendasikan satu faktor (MAP = ",
          "In line with Velicer's MAP recommending a single factor (MAP = "), fp(m, 0, l),
      tt2("), faktor pertama terbukti dominan: EVR = ", "), the first factor is demonstrably dominant: EVR = "),
      fp(evr, 2, l), tt2(" dan ECV = ", " and ECV = "), pct_ecv, "%",
      tt2(", sehingga hanya sekitar ", ", leaving only about "), pct_sisa, "%",
      tt2(" varians bersama yang tersisa pada faktor-faktor spesifik.",
          " of the common variance on specific factors."))
  } else if (m == 1) {
    sint <- paste0(
      tt2("Meskipun uji Velicer's MAP mengindikasikan kecukupan satu faktor utama (MAP = ",
          "Although Velicer's MAP indicates that a single main factor suffices (MAP = "), fp(m, 0, l),
      tt2("), evaluasi terhadap dominansi varians menunjukkan bahwa faktor pertama belum cukup kuat (EVR = ",
          "), the variance-dominance evidence shows that the first factor is not yet strong enough (EVR = "),
      fp(evr, 2, l), tt2("; ECV = ", "; ECV = "), pct_ecv, "%",
      tt2("), dengan sekitar ", "), with about "), pct_sisa, "%",
      tt2(" varians bersama masih berada pada dimensi spesifik.",
          " of the common variance still residing in specific dimensions."))
  } else {
    sint <- paste0(
      tt2("Velicer's MAP mencapai minimum pada faktor ke-", "Velicer's MAP attains its minimum at factor "),
      fp(m, 0, l),
      tt2(", yang mengindikasikan dimensi tambahan di samping faktor utama; pola ini ditelaah bersama dominansi faktor pertama (EVR = ",
          "), indicating additional dimensions beyond the main factor; this pattern is read together with first-factor dominance (EVR = "),
      fp(evr, 2, l), tt2("; ECV = ", "; ECV = "), pct_ecv, "%",
      tt2(", dengan sekitar ", "), with about "), pct_sisa, "%",
      tt2(" varians bersama pada dimensi spesifik.",
          " of the common variance in specific dimensions."))
  }

  if (is.finite(det)) {
    kelas <- if (det < 0.20)
      tt2("unidimensionalitas esensial", "essential unidimensionality")
    else if (det <= 0.40)
      tt2("multidimensionalitas lemah", "weak multidimensionality")
    else if (det <= 1.00)
      tt2("multidimensionalitas moderat", "moderate multidimensionality")
    else
      tt2("multidimensionalitas kuat", "strong multidimensionality")
    batas <- if (det < 0.20) paste0(" (< ", if (identical(l, "en")) "0.20" else "0,20", ")")
      else if (det <= 0.40) paste0(" (", if (identical(l, "en")) "0.20\u20130.40" else "0,20\u20130,40", ")")
      else if (det <= 1.00) paste0(" (", if (identical(l, "en")) "0.40\u20131.00" else "0,40\u20131,00", ")")
      else paste0(" (> ", if (identical(l, "en")) "1.00" else "1,00", ")")
    sint <- paste0(sint, " ",
      tt2("Konfirmasi dari indeks DETECT sebesar ", "Confirmation from the DETECT index of "),
      fp(det, 3, l), batas,
      tt2(" mengarah pada klasifikasi ", " points to a classification of "), kelas, ".")
  } else {
    sint <- paste0(sint, " ",
      tt2("Indeks DETECT tidak tersedia pada pengujian ini, sehingga kesimpulan bertumpu pada MAP, EVR, dan ECV.",
          "The DETECT index is unavailable in this run, so the conclusion rests on MAP, EVR, and ECV."))
  }
  if (is.finite(n_pa)) {
    sint <- paste0(sint, " ",
      tt2("Analisis paralel Horn menyarankan ", "Horn's parallel analysis suggests "),
      fp(n_pa, 0, l),
      tt2(" faktor berdasarkan eigenvalue empiris yang melampaui persentil ke-95 simulasi acak.",
          " factor(s) based on empirical eigenvalues exceeding the 95th percentile of the random simulations."))
  }

  # Interpretasi per indeks (masing-masing berdiri sendiri, sebelum
  # sintesis gabungan): dipakai kartu Evaluasi dan PDF dengan urutan sama.
  map_min_v <- suppressWarnings(as.numeric(detail$step_1_map$map_min_value))
  ev1 <- suppressWarnings(as.numeric(detail$step_2_evr$eigenvalue_1))
  ev2 <- suppressWarnings(as.numeric(detail$step_2_evr$eigenvalue_2))
  txt_map <- if (!is.finite(m)) {
    tt2("nilai MAP tidak tersedia pada pengujian ini.",
        "the MAP value is unavailable in this run.")
  } else if (m == 1) {
    paste0(tt2("mencapai minimum pada faktor ke-1 (nilai minimum ",
               "attains its minimum at factor 1 (minimum value "),
           fp(map_min_v, 3, l),
           tt2("); titik minimum pada faktor ke-1 mendukung kecukupan satu faktor utama.",
               "); a minimum at factor 1 supports a single main factor."))
  } else {
    paste0(tt2("mencapai minimum pada faktor ke-", "attains its minimum at factor "),
           fp(m, 0, l),
           tt2(" (nilai minimum ", " (minimum value "),
           fp(map_min_v, 3, l),
           tt2("); minimum di luar faktor ke-1 mengindikasikan dimensi tambahan di samping faktor utama.",
               "); a minimum beyond factor 1 indicates additional dimensions beyond the main factor."))
  }
  txt_evr <- paste0(
    tt2("rasio eigenvalue pertama terhadap kedua = ", "first-to-second eigenvalue ratio = "),
    fp(evr, 2, l),
    tt2(" (\u03BB1 = ", " (\u03BB1 = "), fp(ev1, 2, l),
    tt2(", \u03BB2 = ", ", \u03BB2 = "), fp(ev2, 2, l), ") ",
    if (evr_ok)
      tt2("memenuhi acuan 3,0 sehingga dominasi faktor pertama dinilai kuat.",
          "meets the 3.0 benchmark, so first-factor dominance is judged strong.")
    else
      tt2("belum memenuhi acuan 3,0 sehingga dimensi sekunder masih bersaing dengan faktor pertama.",
          "does not yet meet the 3.0 benchmark, so a secondary dimension still competes with the first factor."))
  txt_ecv <- paste0(
    tt2("proporsi varians bersama yang dijelaskan faktor pertama = ",
        "proportion of common variance explained by the first factor = "),
    pct_ecv, "% ",
    if (is.finite(ecv) && ecv >= 0.80)
      tt2("melampaui acuan 0,70 dengan margin besar, sehingga dominasi faktor pertama sangat kuat.",
          "exceeds the 0.70 benchmark by a wide margin, so first-factor dominance is very strong.")
    else if (ecv_ok)
      tt2("memenuhi acuan 0,70 sehingga varians bersama didominasi oleh faktor pertama.",
          "meets the 0.70 benchmark, so common variance is dominated by the first factor.")
    else
      tt2("belum memenuhi acuan 0,70 sehingga varians bersama masih tersebar antar dimensi.",
          "does not yet meet the 0.70 benchmark, so common variance remains spread across dimensions."))
  txt_det <- if (is.finite(det)) {
    paste0(fp(det, 3, l), batas,
           tt2(" tergolong ", " is classified as "), kelas, ".")
  } else {
    tt2("tidak tersedia pada pengujian ini (paket sirt tidak terpasang atau kasus lengkap tidak mencukupi).",
        "unavailable in this run (sirt not installed or too few complete cases).")
  }
  txt_pa <- if (is.finite(n_pa)) {
    paste0(fp(n_pa, 0, l),
           tt2(" faktor melampaui ambang persentil ke-95 simulasi acak (eigenvalue empiris terbesar = ",
               " factor(s) exceed the 95th-percentile random-simulation threshold (largest empirical eigenvalue = "),
           fp(ev1, 2, l), ").")
  } else {
    tt2("tidak tersedia pada pengujian ini.",
        "unavailable in this run.")
  }
  per_index <- list(
    MAP = txt_map, EVR = txt_evr, ECV = txt_ecv, DETECT = txt_det
  )
  per_index[[tt2("Analisis paralel", "Parallel analysis")]] <- txt_pa

  status_en <- fv$status %||% ""
  status_lab <- tr_text_any(status_en, l)
  rec <- if (identical(l, "en")) {
    fv$recommendation_en %||% fv$recommendation %||% switch(status_en,
      "Strictly Unidimensional" = "Use 1D-IRT",
      "Essentially Unidimensional" = "Use 1D-IRT",
      "Essential with Minor Residual" = "Use 1D-IRT; check local independence (e.g., Q3)",
      "Borderline / Bifactor Indicated" = "Test a bifactor model or split subscales before unidimensional scoring",
      "Weak Dominance" = "Examine low-discrimination items; confirm the structure before unidimensional scoring",
      "Multidimensional Tendency" = "Confirm the dimensional structure (e.g., CFA) before applying a unidimensional model",
      "Inconclusive" = "Repeat the exploratory analysis with more adequate data or specifications",
      "Strictly Multidimensional" = "Use a multidimensional model or score subscales separately",
      "")
  } else fv$recommendation %||% ""
  rec_txt <- if (nzchar(rec))
    paste0(tt2("Rekomendasi pemodelan: ", "Modeling recommendation: "), rec, ".") else ""

  if (isTRUE(fv$irt_safe)) {
    impl <- paste0(
      tt2("Status akhir: ", "Final status: "), status_lab, ". ",
      tt2("Secara praktis, struktur ini memenuhi prasyarat unidimensionalitas esensial untuk kalibrasi IRT unidimensi pada dimensi yang diuji; risiko distorsi parameter butir, terutama daya beda, akibat dimensi sekunder dinilai kecil, dengan catatan independensi lokal tetap diperiksa (misalnya melalui Q3).",
          "In practical terms, this structure meets the essential-unidimensionality prerequisite for unidimensional IRT calibration within the dimension tested; the risk of item-parameter distortion, particularly discrimination, from secondary dimensions is judged small, provided local independence is still checked (e.g., via Q3)."))
  } else if (grepl("Bifactor|Ambiguous|Tending Unidimensional|Borderline|Weak Dominance|Inconclusive", status_en)) {
    impl <- paste0(
      tt2("Status akhir: ", "Final status: "), status_lab, ". ",
      tt2("Memaksakan model unidimensi penuh pada kondisi ini berisiko mendistorsi parameter butir karena respons masih memuat varians dimensi spesifik yang substantif; model bifaktor patut diuji untuk menilai apakah skor umum tetap dapat dipertahankan, atau penskoran dipisahkan per subskala.",
          "Forcing a fully unidimensional model under this pattern risks distorting item parameters because responses still carry substantive specific-dimension variance; a bifactor model should be tested to judge whether a general score remains defensible, or scoring should be separated by subscale."))
  } else {
    impl <- paste0(
      tt2("Status akhir: ", "Final status: "), status_lab, ". ",
      tt2("Pada kondisi ini model unidimensi tidak dianjurkan: parameter butir dan skor total berisiko bias oleh dimensi sekunder, sehingga struktur multidimensi perlu dimodelkan secara eksplisit (MIRT korelasi atau bifaktor sesuai teori konstruk) atau skor dilaporkan terpisah per dimensi.",
          "Under this pattern a unidimensional model is not recommended: item parameters and total scores risk being biased by secondary dimensions, so the multidimensional structure should be modeled explicitly (correlated MIRT or bifactor, as theory dictates) or scores reported separately by dimension."))
  }
  list(synthesis = sint, implication = impl, recommendation = rec_txt,
       per_index = per_index)
}

#' Kualifikasi kekuatan bukti independensi lokal dari jarak statistik ke ambang.
ld_strength <- function(res, cfg, l) {
  tr <- function(x) tr_text(x, l)
  if (is.null(res) || !is.null(res$error)) return("")
  thr <- if (identical(res$method %||% "", "LD"))
    stats::qchisq(1 - th_val(cfg, "alpha_ld"), df = 1) else th_val(cfg, "q3_flag")
  n_flag <- suppressWarnings(as.numeric(res$n_flag))[1] %||% 0
  n_pairs <- suppressWarnings(as.numeric(res$n_pairs))[1]
  if (isTRUE(n_flag == 0)) {
    ratio <- suppressWarnings(as.numeric(res$max_val))[1] / thr
    if (is.finite(ratio) && ratio <= 0.7)
      tr("Tidak ada pasangan yang mendekati ambang; bukti independensi lokal dinilai kuat.")
    else
      tr("Tidak ada pasangan yang melampaui ambang, tetapi nilai terbesar berada dekat ambang; bukti dinilai memadai dengan catatan.")
  } else {
    prop <- if (is.finite(n_pairs) && n_pairs > 0) n_flag / n_pairs else NA_real_
    if (is.finite(prop) && prop <= 0.05)
      tr("Pelanggaran terbatas pada sebagian kecil pasangan; penelaahan konten pada pasangan tersebut diprioritaskan.")
    else
      tr("Pelanggaran meluas pada banyak pasangan; penelaahan struktural (testlet atau parceling) diprioritaskan.")
  }
}

#' Acuan dalam bahasa aktif (sitasi tetap, hanya prosa penjelasan yang berbeda).
interp_acuan <- function(groups, l = "id") {
  src <- if (identical(l, "en")) IRT_AMBANG_ACUAN_EN else IRT_AMBANG_ACUAN
  txt <- unname(src[groups])
  txt[!is.na(txt)]
}

#' Catatan acuan di bawah blok interpretasi.
catatan_acuan_ui <- function(groups, l = "id") {
  txt <- interp_acuan(groups, l)
  if (length(txt) == 0) return(NULL)
  tagList(
    tags$hr(),
    tags$p(style = "font-size:0.79em; color:var(--text-muted); margin:8px 0 0; line-height:1.5;",
           tags$strong(tr_text("Acuan interpretasi: ", l)),
           tags$ul(style = "margin:4px 0 0 18px; padding-left:10px;",
                   lapply(txt, function(x) tags$li(tr_text(x, l))))))
}
