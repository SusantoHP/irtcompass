# ================================================================
# IRTcompass - mod_referensi.R
# Halaman Referensi khusus: seluruh rujukan yang dipakai aplikasi,
# dikelompokkan per topik. Tombolnya ada di dasar sidebar (dekat
# tombol Mode gelap/terang).
# ================================================================

mod_referensi_ui <- function(id) {
  ns <- NS(id)

  # --- teks sitasi (APA) yang dipakai seluruh modul ---
  ref <- list(
    list(
      lord_novick = tagList("Lord, F. M., & Novick, M. R. (1968). ", tags$em("Statistical Theories of Mental Test Scores"), ". Addison-Wesley."),
      lord1980    = tagList("Lord, F. M. (1980). ", tags$em("Applications of Item Response Theory to Practical Testing Problems"), ". Lawrence Erlbaum."),
      embretson   = tagList("Embretson, S. E., & Reise, S. P. (2000). ", tags$em("Item Response Theory for Psychologists"), ". Lawrence Erlbaum."),
      deayala     = tagList("de Ayala, R. J. (2013). ", tags$em("The Theory and Practice of Item Response Theory"), ". Guilford Press."),
      baker_kim   = tagList("Baker, F. B., & Kim, S.-H. (2004). ", tags$em("Item Response Theory: Parameter Estimation Techniques"), " (2nd ed.). Marcel Dekker."),
      nunnally    = tagList("Nunnally, J. C. (1978). ", tags$em("Psychometric Theory"), " (2nd ed.). McGraw-Hill; ",
                            "Nunnally, J. C., & Bernstein, I. H. (1994). ", tags$em("Psychometric Theory"), " (3rd ed.). McGraw-Hill.")
    ),
    list(
      bock    = tagList("Bock, R. D., & Aitkin, M. (1981). Marginal maximum likelihood estimation of item parameters: Application of an EM algorithm. ", tags$em("Psychometrika, 46"), "(4), 443-459. ", tags$a(href = "https://doi.org/10.1007/BF02293801", target = "_blank", "https://doi.org/10.1007/BF02293801")),
      samejima = tagList("Samejima, F. (1969). Estimation of latent ability using a response pattern of graded scores. ", tags$em("Psychometrika Monograph Supplement, 34"), "(4), 1-100."),
      muraki  = tagList("Muraki, E. (1992). A generalized partial credit model: Application of an EM algorithm. ", tags$em("Applied Psychological Measurement, 16"), "(2), 159-176."),
      cai     = tagList("Cai, L. (2010). Metropolis-Hastings Robbins-Monro algorithm for confirmatory item factor analysis. ", tags$em("Journal of Educational and Behavioral Statistics, 35"), "(3), 307-335."),
      fox     = tagList("Fox, J.-P. (2010). ", tags$em("Bayesian Item Response Modeling: Theory and Applications"), ". Springer."),
      chalmers = tagList("Chalmers, R. P. (2012). mirt: A multidimensional item response theory package for the R environment. ", tags$em("Journal of Statistical Software, 48"), "(6), 1-29. ", tags$a(href = "https://doi.org/10.18637/jss.v048.i06", target = "_blank", "https://doi.org/10.18637/jss.v048.i06"))
    ),
    list(
      reckase  = tagList("Reckase, M. D. (2009). ", tags$em("Multidimensional Item Response Theory"), ". Springer. ", tags$a(href = "https://doi.org/10.1007/978-0-387-89976-3", target = "_blank", "https://doi.org/10.1007/978-0-387-89976-3")),
      ackerman = tagList("Ackerman, T. A. (1994). Using multidimensional item response theory to understand what items and tests are measuring. ", tags$em("Applied Measurement in Education, 7"), "(4), 255-278. ", tags$a(href = "https://doi.org/10.1207/s15324818ame0704_1", target = "_blank", "https://doi.org/10.1207/s15324818ame0704_1")),
      reise    = tagList("Reise, S. P. (2012). The rediscovery of bifactor measurement models. ", tags$em("Multivariate Behavioral Research, 47"), "(5), 667-696. ", tags$a(href = "https://doi.org/10.1080/00273171.2012.715555", target = "_blank", "https://doi.org/10.1080/00273171.2012.715555")),
      chen     = tagList("Chen, F. F., West, S. G., & Sousa, K. H. (2006). A comparison of bifactor and second-order models of quality of life. ", tags$em("Multivariate Behavioral Research, 41"), "(2), 189-225. ", tags$a(href = "https://doi.org/10.1207/s15327906mbr4102_5", target = "_blank", "https://doi.org/10.1207/s15327906mbr4102_5"))
    ),
    list(
      maydeu2013  = tagList("Maydeu-Olivares, A. (2013). Goodness-of-fit assessment of item response theory models. ", tags$em("Measurement: Interdisciplinary Research and Perspectives, 11"), "(3), 71-101. ", tags$a(href = "https://doi.org/10.1080/15366367.2013.831680", target = "_blank", "https://doi.org/10.1080/15366367.2013.831680")),
      maydeu_joe  = tagList("Maydeu-Olivares, A., & Joe, H. (2006). Limited- and full-information estimation and goodness-of-fit testing in 2^n contingency tables. ", tags$em("Journal of the American Statistical Association, 101"), "(475), 1009-1020."),
      hu_bentler  = tagList("Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis. ", tags$em("Structural Equation Modeling, 6"), "(1), 1-55."),
      orlando     = tagList("Orlando, K. L., & Thum, Y. M. (2003). An assessment of item fit statistics for partial credit (polytomous) item response models. ", tags$em("Multivariate Behavioral Research, 38"), "(1), 65-88."),
      linacre     = tagList("Linacre, J. M. (2002). On the order of partial credit model difficulty parameters. ", tags$em("Rasch Measurement Transactions, 15"), "(4), 854-855."),
      velicer     = tagList("Velicer, W. F. (1976). Determining the number of components from the matrix of partial correlations. ", tags$em("Psychometrika, 41"), "(3), 321-327."),
      horn        = tagList("Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. ", tags$em("Psychometrika, 30"), "(2), 179-185."),
      reckase1979 = tagList("Reckase, M. D. (1979). Unifactor latent trait models applied to multifactor tests: Results and implications. ", tags$em("Journal of Educational Statistics, 4"), "(3), 207-230."),
      reise_moore_havens = tagList("Reise, S. P., Moore, T. M., & Havens, J. F. (2010). Bifactor models and rotations: Exploiting the potential of hierarchical item factor analysis. ", tags$em("Multivariate Behavioral Research, 45"), "(4), 544-570."),
      stout1996   = tagList("Stout, W., Habing, B., Douglas, J., & Kim, H. R. (1996). Conditional covariance-based nonparametric multidimensionality assessment. ", tags$em("Applied Psychological Measurement, 20"), "(4), 331-354. ", tags$a(href = "https://doi.org/10.1177/014662169602000403", target = "_blank", "https://doi.org/10.1177/014662169602000403")),
      zhang_stout1999 = tagList("Zhang, J., & Stout, W. (1999). The theoretical DETECT index of dimensionality and its application to approximate simple structure. ", tags$em("Psychometrika, 64"), "(2), 213-249. ", tags$a(href = "https://doi.org/10.1007/BF02294536", target = "_blank", "https://doi.org/10.1007/BF02294536")),
      zhang2007   = tagList("Zhang, J. (2007). Conditional covariance theory and DETECT for polytomous items. ", tags$em("Psychometrika, 72"), "(1), 69-91. ", tags$a(href = "https://doi.org/10.1007/s11336-004-1257-7", target = "_blank", "https://doi.org/10.1007/s11336-004-1257-7")),
      jang_roussos = tagList("Jang, E. E., & Roussos, L. (2007). An investigation into the dimensionality of TOEFL using conditional covariance-based nonparametric approach. ", tags$em("Journal of Educational Measurement, 44"), "(1), 1-21."),
      bonifay2015 = tagList("Bonifay, W. E., Reise, S. P., Scheines, R., & Meijer, R. R. (2015). When are multidimensional data unidimensional enough for structural equation modeling? An evaluation of the DETECT multidimensionality index. ", tags$em("Structural Equation Modeling, 22"), "(4), 504-516. ", tags$a(href = "https://doi.org/10.1080/10705511.2014.938596", target = "_blank", "https://doi.org/10.1080/10705511.2014.938596")),
      yen         = tagList("Yen, W. M. (1984). Effects of local item dependence on the fit and equating performance of the three-parameter logistic model. ", tags$em("Applied Psychological Measurement, 8"), "(2), 125-145."),
      chenthissen = tagList("Chen, W.-H., & Thissen, D. (1997). Local dependence indexes for item pairs using item response theory. ", tags$em("Journal of Educational and Behavioral Statistics, 22"), "(3), 265-289. ", tags$a(href = "https://doi.org/10.3102/10769986022003265", target = "_blank", "https://doi.org/10.3102/10769986022003265")),
      christensen = tagList("Christensen, P. J., Makransky, G., & Horton, C. B. (2016). Local dependence in item response theory models [Special issue]. ", tags$em("Assessment for Effective Intervention, 41"), "(3), 178-194."),
      holland     = tagList("Holland, P. W., & Wainer, H. (Eds.). (1993). ", tags$em("Differential Item Functioning"), ". Lawrence Erlbaum."),
      bh          = tagList("Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. ", tags$em("Journal of the Royal Statistical Society: Series B, 57"), "(1), 289-300.")
    ),
    list(
      kolen      = tagList("Kolen, M. J., & Brennan, R. L. (2014). ", tags$em("Test Equating, Scaling, and Linking: Methods and Practices"), " (3rd ed.). Springer. ", tags$a(href = "https://doi.org/10.1007/978-1-4939-0317-7", target = "_blank", "https://doi.org/10.1007/978-1-4939-0317-7")),
      susanto_sc = tagList("Susanto, H. P., & Retnawati, H. (2023). Kalibrasi instrumen literasi matematika siswa menggunakan IRT dan aplikasinya untuk estimasi skor. ", tags$em("Edumatica: Jurnal Pendidikan Matematika, 13"), "(1), 23-36. ", tags$a(href = "https://doi.org/10.22437/edumatica.v13i01.23135", target = "_blank", "https://doi.org/10.22437/edumatica.v13i01.23135"))
    ),
    list(
      peng    = tagList("Peng, R. D. (2011). Reproducible research in computational science. ", tags$em("Science, 334"), "(6060), 1226-1227. ", tags$a(href = "https://doi.org/10.1126/science.1213847", target = "_blank", "https://doi.org/10.1126/science.1213847")),
      sirt    = tagList("Robitzsch, A. (2025). ", tags$em("sirt: Supplementary Item Response Theory Models"), " (R package version 4.2-133). Comprehensive R Archive Network. ", tags$a(href = "https://CRAN.R-project.org/package=sirt", target = "_blank", "https://CRAN.R-project.org/package=sirt")),
      irtawsi = tagList("Susanto, H. P., Retnawati, H., Abadi, A. M., Haryanto, H., & Ali, R. M. (2023). ", tags$em("irtawsi: Items Response Theory Analysis with Steps and Interpretation"), " (R package version 0.3.4). Comprehensive R Archive Network. ", tags$a(href = "https://CRAN.R-project.org/package=irtawsi", target = "_blank", "CRAN"), ". Pengembang utama: Hari Purnomo Susanto.")
    )
  )

  ref_li <- function(x) tags$li(style = "font-size:0.92em; line-height:1.65; margin-bottom:8px; color:var(--text-primary);", x)
  ref_group <- function(judul, ikon, refs) card(
    card_header(tags$span(tags$i(class = paste0("fa ", ikon), style = "margin-right: 8px;"), judul)),
    card_body(tags$ul(style = "margin:0; padding-left:20px;", lapply(refs, ref_li)))
  )

  tagList(
    tags$style(HTML("
      /* Warna teks & link halaman Referensi: ikut tema gelap/terang */
      .referensi-page .card-body { color: var(--text-primary); }
      .referensi-page .card-body li { color: var(--text-primary); }
      .referensi-page .card-body a { color: #6ea8fe; }
      .referensi-page .card-body a:hover { color: #9ec5ff; }
      .dark-mode .referensi-page .card-header { color: var(--text-primary); background: var(--bg-section); }
    ")),
    div(
      class = "referensi-page",
      style = "max-width: 1000px; margin: 0 auto; padding: 20px;",

      # HEADER
      div(
        style = "text-align: center; padding: 36px 20px 10px 20px;",
        tags$div(class = "welcome-title", style = "font-size: 2.2em;",
                 tags$i(class = "fa-solid fa-book-open", style = "margin-right:10px;"), "Referensi"),
        tags$div(class = "welcome-subtitle",
                 "Rujukan yang dipakai dan dikutip di seluruh halaman IRTcompass"),
        div(style = "font-size:0.9em; color: var(--text-muted); margin-top:8px;",
            "Sumber data & hasil yang dirujuk oleh setiap tombol panduan, modal interpretasi, dan laporan.")
      ),

      # 1. TEORIA & BUKU IRT
      ref_group("Teori Dasar & Buku IRT", "fa-solid fa-book",
                list(ref[[1]]$lord_novick, ref[[1]]$lord1980, ref[[1]]$embretson, ref[[1]]$deayala, ref[[1]]$baker_kim, ref[[1]]$nunnally)),

      # 2. MODEL & ESTIMASI
      ref_group("Model & Estimasi Parameter", "fa-solid fa-gears",
                list(ref[[2]]$bock, ref[[2]]$samejima, ref[[2]]$muraki, ref[[2]]$cai, ref[[2]]$fox, ref[[2]]$chalmers)),

      # 3. MULTIDIMENSI
      ref_group("Model Multidimensi & Bifaktor", "fa-solid fa-project-diagram",
                list(ref[[3]]$reckase, ref[[3]]$ackerman, ref[[3]]$reise, ref[[3]]$chen)),

      # 4. ASUMSI, KECOCOKAN & DIF
      ref_group("Asumsi, Kecocokan Model & DIF", "fa-solid fa-clipboard-check",
                list(ref[[4]]$maydeu2013, ref[[4]]$maydeu_joe, ref[[4]]$hu_bentler, ref[[4]]$orlando,
                     ref[[4]]$linacre, ref[[4]]$velicer, ref[[4]]$horn, ref[[4]]$reckase1979,
                     ref[[4]]$reise_moore_havens, ref[[4]]$stout1996, ref[[4]]$zhang_stout1999,
                     ref[[4]]$zhang2007, ref[[4]]$jang_roussos, ref[[4]]$bonifay2015,
                     ref[[4]]$yen, ref[[4]]$chenthissen,
                     ref[[4]]$christensen, ref[[4]]$holland, ref[[4]]$bh)),

      # 5. SKOR & PENYETARAAN
      ref_group("Estimasi Skor & Penyetaraan", "fa-solid fa-bullseye",
                list(ref[[5]]$kolen, ref[[5]]$susanto_sc)),

      # 6. APLIKASI & REPRODUSIBILITAS
      ref_group("Aplikasi & Reprodusibilitas", "fa-solid fa-flask",
                list(ref[[6]]$peng, ref[[6]]$sirt, ref[[6]]$irtawsi)),

      div(style = "text-align:center; padding: 10px 0 30px 0; font-size:0.85em; color: var(--text-muted);",
          "Sitasi lengkap untuk tiap bagian analisis juga tersedia pada modal panduan di halaman terkait dan pada laporan ekspor.")
    )
  )
}

mod_referensi_server <- function(id, shared = NULL, parent_session = NULL) {
  moduleServer(id, function(input, output, session) { NULL })
}
