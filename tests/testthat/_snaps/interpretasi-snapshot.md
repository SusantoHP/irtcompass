# reliabilitas: verdict per tier (ID/EN)

    Code
      irtcompass:::interp_rel_text(0.85, cfg, "id")
    Output
      [1] "Reliabilitas marjinal merangkum presisi relatif estimasi kemampuan laten yang dihasilkan model. Reliabilitas marjinal (empiris) = 0,850. Reliabilitas memenuhi tier untuk keputusan individual, tetapi belum memenuhi tier untuk keputusan yang berakibat serius. Acuan bertingkat yang digunakan (Nunnally, 1978/1994) adalah ≥ 0,70 untuk penelitian/pemetaan kelompok; ≥ 0,80 untuk keputusan individual; dan ≥ 0,90 untuk keputusan berakibat serius. Standards for Educational and Psychological Testing (AERA/APA/NCME, 2014) menegaskan bahwa tidak terdapat ambang universal, sehingga ambang yang digunakan perlu dibenarkan menurut konsekuensi keputusan yang diambil."

---

    Code
      irtcompass:::interp_rel_text(0.85, cfg, "en")
    Output
      [1] "Marginal reliability summarizes the relative precision of the latent ability estimates produced by the model. Marginal (empirical) reliability = 0.850. Reliability meets the tier for individual decisions, but not yet the tier for high-stakes decisions. The tiered benchmarks applied (Nunnally, 1978/1994) are ≥ 0.70 for research/group mapping; ≥ 0.80 for individual decisions; and ≥ 0.90 for high-stakes decisions. The Standards for Educational and Psychological Testing (AERA/APA/NCME, 2014) state that no universal cutoff exists, so the benchmarks applied must be justified by the consequences of the decisions taken."

---

    Code
      irtcompass:::interp_rel_text(0.55, cfg, "id")
    Output
      [1] "Reliabilitas marjinal merangkum presisi relatif estimasi kemampuan laten yang dihasilkan model. Reliabilitas marjinal (empiris) = 0,550. Reliabilitas berada di bawah acuan bahkan untuk keperluan penelitian; jumlah butir, kecocokan model, dan mutu parameter butir perlu ditelaah sebelum kesimpulan ditarik. Acuan bertingkat yang digunakan (Nunnally, 1978/1994) adalah ≥ 0,70 untuk penelitian/pemetaan kelompok; ≥ 0,80 untuk keputusan individual; dan ≥ 0,90 untuk keputusan berakibat serius. Standards for Educational and Psychological Testing (AERA/APA/NCME, 2014) menegaskan bahwa tidak terdapat ambang universal, sehingga ambang yang digunakan perlu dibenarkan menurut konsekuensi keputusan yang diambil."

# kecocokan butir: alpha nominal tanpa koreksi

    Code
      irtcompass:::interp_fit_text(20, 2, 0.05, 0.05, cfg, "id")
    Output
      [1] "Uji kecocokan butir menilai kesesuaian pola respons tiap butir dengan model yang diestimasi. Suatu butir dinyatakan FIT apabila nilai-p uji kecocokannya melampaui alpha yang digunakan. Alpha uji kecocokan = 0,050. Pada sampel besar, S-X2 cenderung signifikan meskipun deviasi kurva butir secara praktis kecil; dengan demikian, misfit tidak merupakan perintah otomatis untuk menghapus butir."

---

    Code
      irtcompass:::interp_alfa_label(cfg, 20, "en")
    Output
      [1] "p > 0.050"

# TIF: pita presisi berbasis reliabilitas

    Code
      irtcompass:::interp_tif_text(seq(-2, 2, by = 0.5), c(0.5, 2, 5, 9, 11, 9, 5, 2,
        0.5), cfg, "id", t_tes)
    Output
      [1] "Fungsi informasi tes menunjukkan presisi pengukuran pada setiap titik kemampuan; semakin tinggi informasi, semakin kecil galat pengukuran (SEM = 1/sqrt(I))."                                                    
      [2] "Puncak fungsi informasi tes dicapai pada theta = 0,00, dengan informasi sebesar 11,00 dan SEM pengukuran minimum sebesar 0,30 (SEM = 1/sqrt(I), yang bersifat asimptotik)."                                      
      [3] "Wilayah presisi tinggi (I >= 10,00; setara reliabilitas >= 0,90; SEM <= 0,32) berada pada theta [0,00, 0,00]."                                                                                                   
      [4] "Wilayah presisi menengah (I >= 5,00; setara reliabilitas >= 0,80; SEM <= 0,45) berada pada theta [-1,00, 1,00]."                                                                                                 
      [5] "Wilayah presisi rendah (I < 3,33; setara reliabilitas < 0,70; SEM > 0,55) berada pada theta [-2,00, 2,00]; skor pada wilayah tersebut tidak memadai untuk keputusan pada tataran individual."                    
      [6] "Pemetaan pita presisi mengikuti identitas SEM = 1/sqrt(I) pada skala standar dan tier reliabilitas yang dirujuk aplikasi (Nunnally, 1978/1994; AERA/APA/NCME, 2014); ambang dapat diubah di halaman Konfigurasi."

# butir dikotomus: teks per butir

    Code
      irtcompass:::interp_item_text("I1", 1.2, 0.3, cfg, "id", t_tes, fit = "FIT",
        alpha_eff = 0.05)
    Output
      [1] "Butir I1: daya beda a = 1,20 (sedang). Butir memberikan informasi yang memadai untuk membedakan peserta di sekitar letaknya. Tingkat kesukaran b = 0,30 pada skala logit (termasuk kategori sedang; relatif terhadap rentang plot -3..3 (konvensi visual, bukan cutoff)). Kecocokan butir memenuhi kriteria berdasarkan uji S-X2 pada alpha efektif yang digunakan."

---

    Code
      irtcompass:::interp_item_text("I2", 0.2, -2, cfg, "en", t_tes, fit = "Tidak FIT",
        alpha_eff = 0.05)
    Output
      [1] "Item I2: discrimination a = 0.20 (very low). The item provides very limited information for distinguishing participants on the latent ability. Difficulty level b = -2.00 on the logit scale (falls in the category very easy; relative to the -3..3 plot range (a visual convention, not a cutoff)). Item fit does not meet the criterion on the S-X2 test at the effective alpha = 0.0500."

# sebaran theta dan metode estimasi

    Code
      irtcompass:::interp_theta_sebaran_text(c(-1.2, -0.4, 0.1, 0.3, 0.8, 1.4, -0.2,
        0.6), cfg, "id", t_tes, "EAP")
    Output
      [1] "Sebaran estimasi theta dibaca untuk menilai apakah instrumen membedakan individu pada konstruk yang diukur. Rata-rata theta = 0,17, simpangan baku = 0,80, rentang [-1,20, 1,40]."                                                                                                                                                                                                                                                                                                            
      [2] "Simpangan baku estimasi tidak dinilai terhadap angka 1 secara otomatis karena tidak ada konvensi baku untuk itu. Pada metode estimasi Bayesian seperti EAP estimasi ekstrem menyusut ke arah mean prior, jadi SD estimasi umumnya lebih kecil dari SD kemampuan populasi; untuk presisi gunakan reliabilitas marjinal dan SEM, bukan SD estimasi. Varians yang dipakai sebagai ukuran sebaran konstruk adalah varians latent hasil estimasi populasi, bukan varians skor estimasi individual."
      [3] "Skewness = -0,21, excess kurtosis = -0,52. Sebaran estimasi relatif simetris terhadap rata-rata."                                                                                                                                                                                                                                                                                                                                                                                             

---

    Code
      irtcompass:::interp_metode_theta_text("EAP", "en")
    Output
      [1] "Estimation method: EAP. EAP is the posterior mean of theta conditional on the response pattern, computed by numerical integration. EAP shrinks extreme estimates toward the prior mean; consequently, the estimate distribution narrows and small between-individual differences are not read as substantive differences. Posterior SEs are available, so credible intervals of theta +/- 1.96*SE can legitimately be formed and used to compare individuals."

# DIF: vonis dan magnitudo per butir

    Code
      irtcompass:::interp_dif_text(n_items = 8, n_sig = 1, alpha = 0.05, metode = "lrt",
        l = "id", dif_df = fake_dif)
    Output
      [1] "Analisis DIF bertujuan untuk memeriksa apakah sebuah butir bekerja berbeda antar kelompok pada tingkat kemampuan yang sama."                                                                                                         
      [2] "Terdapat 1 dari 8 butir yang menunjukkan perbedaan fungsi butir secara statistik (alpha = 0,050)."                                                                                                                                   
      [3] "Metode perbandingan model (likelihood ratio) menguji perbedaan parameter butir antar kelompok; pada sampel besar, perbedaan yang kecil secara praktis pun dapat mencapai signifikansi."                                              
      [4] "Besar pengaruh terindikasi: I3 (d1; statistik = 12,34; p tersesuaikan = 0,004; Δb = 0,42)."                                                                                                                                          
      [5] "Pita magnitudo |delta| < 1,0 / 1,0-1,5 / ≥ 1,5 hanya berlaku untuk prosedur standardized delta Holland-Wainer (MH/ETS) dan dengan sengaja tidak digunakan untuk hasil LRT/Wald pada bagian ini."                                     
      [6] "Yang dilaporkan meliputi selisih parameter (misalnya tingkat kesukaran antar kelompok) beserta arah perbedaannya, yang selanjutnya ditelaah berdasarkan konten butir untuk menentukan apakah perbedaan tersebut bersifat substantif."

# unidimensionalitas deskriptif

    Code
      irtcompass:::interp_uni_text(c(10, 2, 1), cfg, "id")
    Output
      [1] "Unidimensionalitas ditelaah melalui dominasi faktor pertama pada matriks korelasi antarbutir. Rasio eigenvalue faktor pertama terhadap kedua = 5,00 (indikator deskriptif; patokan aplikasi = 3,00). Tidak terdapat cutoff formal untuk unidimensionalitas: rasio atribusi 4:1 yang sering dikutip (Hattie, 1985) terbukti tidak konsisten, sehingga angka ini dibaca bersama uji esensialitas (DIMTEST/ATBHI), magnitudo korelasi antar-faktor, dan makna konten konstruk sebelum menyimpulkan bahwa data bersifat unidimensional atau multidimensional."

# magnitudo misfit per butir

    Code
      irtcompass:::interp_misfit_magnitudes(fake_fit, "id")
    Output
      [1] "Besar penyimpangan butir misfit (S-X2; nilai-p): I1 (S-X2 = 23,46; p = < 0,001)."

# peta TIF multidimensi: narasi grid

    Code
      irtcompass:::interp_mirt_map_text(df_grid, cfg, "id")
    Output
      [1] "Peta informasi tes menunjukkan presisi pengukuran pada bidang dua dimensi yang dipetakan."                           
      [2] "Puncak informasi dicapai pada ThetaX = 0,00 dan ThetaY = 1,00, dengan informasi sebesar 11,00 (SEM = 0,30)."         
      [3] "Proporsi bidang pada presisi tinggi (I >= 10,00) adalah 16,7%; proporsi pada presisi rendah (I < 3,33) adalah 50,0%."

# Wright map: cakupan dan celah butir

    Code
      irtcompass:::interp_wright_text(list(c(-2, -1, 0, 1, 2, 2.5)), locs, cfg, "id")
    Output
      [1] "Wright map menempatkan sebaran peserta dan letak butir pada satu sumbu yang sama sehingga keselarasan pengukuran dengan kemampuan peserta dapat dibaca secara langsung."                                        
      [2] "Dimensi: 50,0% peserta berada dalam rentang letak butir [-1,5, 1,8]; celah terbesar antara butir berurutan berada pada rentang -0,2 sampai 1,8 (lebar 2,0 logit), wilayah dengan informasi butir paling jarang."

