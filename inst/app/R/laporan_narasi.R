# ================================================================
# NARASI PENGANTAR LAPORAN - IRTcompass
# ================================================================
# Paragraf pengantar tiap sub-bagian laporan (gaya irtawsi):
# menjelaskan makna bagian sebelum hasilnya, agar laporan bisa
# dibaca pembaca awam. Satu sumber teks untuk mesin PDF
# (R/mod_hasil.R).
#
# Pemakaian:
#   laporan_narasi("asumsi", l)   -> string pengantar
#   lap_narasi_para("asumsi", l)  -> HTML <p> untuk Rmd/asis
#
# Teks selalu ditulis versi Indonesia; tr_text() menerjemahkan
# ke Inggris lewat glosarium i18n.

LAPORAN_NARASI <- list(
  kualitas = paste0(
    "Sebelum membaca hasil model, mutu data diperiksa lebih dahulu. ",
    "Indeks kesulitan menggambarkan proporsi peserta yang menjawab benar (atau memilih kategori tertinggi), ",
    "dan indeks daya beda mengukur sejauh mana butir memisahkan peserta berkemampuan tinggi dan rendah. ",
    "Butir dengan daya beda rendah atau negatif memberi sedikit informasi dan perlu ditelaah isinya."),

  konfigurasi = paste0(
    "Bagian ini merekam seluruh pengaturan yang dipakai pada analisis: jenis data, model, metode estimasi, ",
    "prior, iterasi, seed, dan ambang interpretasi aktif. ",
    "Rekam ini penting untuk reprodusibilitas: angka yang sama hanya dihasilkan kembali bila pengaturan yang sama diulang."),

  kecocokan = paste0(
    "Beberapa model dapat diestimasi pada data yang sama; yang membedakan adalah keseimbangan antara kecocokan ",
    "dan kesederhanaan. AIC dan BIC memberi penalti atas banyaknya parameter sehingga nilai terkecil menandai ",
    "model yang paling seimbang. Uji chi-square likelihood-ratio hanya sah untuk dua model bersarang (nested)."),

  asumsi = paste0(
    "Analisis IRT berdiri di atas tiga asumsi. Unidimensionalitas (atau struktur dimensi yang dinyatakan) ",
    "menyatakan konstruk yang diukur; independensi lokal menyatakan respons antar butir bebas setelah kemampuan ",
    "dipertimbangkan; invariansi parameter menyatakan nilai parameter tidak bergantung kelompok peserta. ",
    "Pelanggaran asumsi mengubah cara hasil sebaiknya dibaca."),

  parameter = paste0(
    "Setiap butir dipisahkan dua (atau lebih) parameter. Daya beda (a) menunjukkan seberapa tajam butir ",
    "memisahkan peserta; lokasi butir (b) menunjukkan letak butir pada kontinum kemampuan; bila ada, ",
    "parameter tebakan (g) dan peluang tanpa salah (u) mengatur batas bawah dan atas peluang menjawab. ",
    "Status kecocokan dibandingkan terhadap ambang yang dipakai aplikasi."),

  icc = paste0(
    "Kurva karakteristik butir menggambarkan peluang menjawab (atau memilih kategori) sebagai fungsi kemampuan ",
    "theta. Kurva yang semakin landak menandakan daya beda kecil; kurva yang bergeser ke kanan menandakan butir ",
    "lebih sukar. Perhatikan juga bentuk kurva: pada model politomus, kurva kategori sebaiknya berurutan rapi."),

  iif = paste0(
    "Fungsi informasi butir menunjukkan di rentang kemampuan mana sebuah butir paling berkontribusi. ",
    "Puncak informasi umumnya terjadi di sekitar lokasi butir (b); butir sukar memberi informasi pada peserta ",
    "berkemampuan tinggi, dan sebaliknya."),

  tif = paste0(
    "Fungsi informasi tes menjumlahkan kontribusi seluruh butir pada tiap titik kemampuan. ",
    "Semakin tinggi kurva, semakin presisi pengukuran pada rentang itu, dan SEM (galat baku pengukuran, ",
    "1/sqrt(I)) semakin kecil. Rentang dengan informasi rendah berarti pengukuran paling tidak presisi di sana."),

  theta = paste0(
    "Skor peserta dilaporkan sebagai theta (skala logit) beserta galat baku estimasinya. ",
    "Theta bukan persen atau jumlah benar; ia dibaca relatif terhadap sebaran sampel. ",
    "Pada model multidimensi, skor adalah profil per dimensi dan tidak dijumlahkan menjadi skor total."),

  wright = paste0(
    "Wright map menempatkan sebaran peserta dan letak butir pada satu sumbu yang sama, sehingga mudah terlihat ",
    "butir mana yang mengukur kelompok peserta mana. Butir yang letaknya di antara dua kelompok peserta ",
    "memberi informasi maksimum untuk membedakan keduanya; rentang theta tanpa butir menandakan area yang ",
    "tidak terukur instrumen."),

  dif = paste0(
    "DIF (differential item functioning) menguji apakah sebuah butir bekerja berbeda untuk kelompok peserta ",
    "yang setara kemampuan. Karena perbandingan dilakukan pada kemampuan yang disejajarkan, butir anchor yang ",
    "diduga bebas DIF dipakai sebagai acuan. Butir yang terindikasi DIF tidak serta-merta dihapus: telaah isi ",
    "(apakah butir memuat bias atau sekadar perbedaan konstruk) selalu mendahului keputusan."),

  ambang = paste0(
    "Tabel berikut merinci semua ambang yang dipakai aplikasi saat menyusun vonis FIT/tidak FIT dan seluruh ",
    "kalimat interpretasi. Sebagian pita adalah konvensi pelaporan aplikasi dan dapat diubah di halaman ",
    "Konfigurasi sesuai kebutuhan pengguna.")
)

LAPORAN_NARASI_EN <- list(
  kualitas = paste0(
    "Before reading the model results, data quality is checked first. The difficulty index captures the ",
    "proportion of examinees answering correctly (or choosing the top category), and the discrimination index ",
    "measures how well an item separates high- and low-ability examinees. Items with low or negative ",
    "discrimination provide little information and deserve a content review."),

  konfigurasi = paste0(
    "This section records every setting used in the analysis: data type, model, estimation method, priors, ",
    "iterations, seed, and the active interpretation thresholds. This record matters for reproducibility: ",
    "the same numbers are reproduced only when the same settings are repeated."),

  kecocokan = paste0(
    "Several models can be fitted to the same data; what differs is the balance between fit and parsimony. ",
    "AIC and BIC penalize the number of parameters, so the smallest value marks the most balanced model. ",
    "The chi-square likelihood-ratio test is only valid for two nested models."),

  asumsi = paste0(
    "IRT rests on three assumptions. Unidimensionality (or the stated dimension structure) defines the ",
    "construct being measured; local independence states that responses are independent given ability; ",
    "parameter invariance states that parameter values do not depend on the examinee group. Violating an ",
    "assumption changes how the results should be read."),

  parameter = paste0(
    "Each item is described by two (or more) parameters. Discrimination (a) shows how sharply the item ",
    "separates examinees; location (b) shows where the item sits on the ability continuum; where present, ",
    "the guessing (g) and upper-asymptote (u) parameters set the lower and upper response bounds. ",
    "Fit status is judged against the thresholds used by the application."),

  icc = paste0(
    "The item characteristic curve plots the probability of responding (or choosing a category) as a ",
    "function of ability theta. Flatter curves indicate low discrimination; curves shifted to the right ",
    "indicate harder items. For polytomous models, category curves should also be neatly ordered."),

  iif = paste0(
    "The item information function shows the ability range where an item contributes most. Information ",
    "usually peaks near the item location (b); hard items inform high-ability examinees, and vice versa."),

  tif = paste0(
    "The test information function aggregates the contribution of all items at each ability point. ",
    "The higher the curve, the more precise the measurement in that range, and the smaller the SEM ",
    "(standard error of measurement, 1/sqrt(I)). Ranges with low information are where measurement is least precise."),

  theta = paste0(
    "Examinee scores are reported as theta (logit scale) with its standard error of estimation. ",
    "Theta is not a percentage or a number-correct score; it is read relative to the sample distribution. ",
    "In multidimensional models, the score is a per-dimension profile and is never summed into a total."),

  wright = paste0(
    "The Wright map places the examinee distribution and item locations on one common scale, making it easy ",
    "to see which items measure which group of examinees. Items located between two examinee groups provide ",
    "maximum information for distinguishing them; theta ranges without items mark areas the instrument cannot measure."),

  dif = paste0(
    "Differential item functioning (DIF) tests whether an item behaves differently for examinee groups of ",
    "equal ability. Because the comparison is made on an aligned ability scale, anchor items presumed ",
    "DIF-free serve as the reference. Flagged items are not automatically removed: content review ",
    "(bias versus genuine construct difference) always precedes the decision."),

  ambang = paste0(
    "The table below lists every threshold the application uses when issuing FIT/misfit verdicts and all ",
    "interpretation statements. Some bands are application reporting conventions and can be changed on the ",
    "Configuration page as needed.")
)

#' Pengantar satu bagian laporan.
#' key: nama bagian; l: bahasa aktif ("id"/"en").
laporan_narasi <- function(key, l = "id") {
  if (identical(l, "en") && !is.null(LAPORAN_NARASI_EN[[key]]))
    return(LAPORAN_NARASI_EN[[key]])
  LAPORAN_NARASI[[key]]
}

#' Versi HTML (paragraf) untuk Rmd \u2014 kembalikan string agar bisa
#' dipakai inline `r lap_narasi_para(...)` maupun cat() di chunk asis.
lap_narasi_para <- function(key, l = "id") {
  txt <- laporan_narasi(key, l)
  if (is.null(txt)) return("")
  paste0('<p style="font-size:0.92em; color:#4b5563; margin:4px 0 10px 0;">', txt, '</p>\n')
}
