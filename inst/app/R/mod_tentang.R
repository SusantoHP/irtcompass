# ================================================================
# 3S IRT - mod_tentang.R
# Halaman Tentang
# ================================================================

# ================================================================
# UI
# ================================================================
mod_tentang_ui <- function(id) {
  ns <- NS(id)
  
  irt_version <- tryCatch(as.character(packageVersion("irtcompass")),
                          error = function(e) "0.1.0")
  
  tagList(
    div(
      style = "max-width: 1000px; margin: 0 auto; padding: 20px;",
      
      # --------------------------------------------------
      # HEADER
      # --------------------------------------------------
      div(
        style = "text-align: center; padding: 40px 20px 20px 20px;",
        
        tags$div(
          class = "welcome-title",
          style = "font-size: 2.5em;",
          "IRTcompass"
        ),
        
        tags$div(
          class = "welcome-subtitle",
          "Interactive Item Response Theory Analysis with Decision Support"
        ),
        
        div(
          class = "welcome-slogan",
          style = "max-width: 600px; margin: 0 auto 30px auto;",
          tags$em("Comprehensive, Practical, and Intelligent Item Response Theory Analysis")
        )
      ),
      
      # --------------------------------------------------
      # TENTANG APLIKASI
      # --------------------------------------------------
      card(
        card_header(
          tags$span(
            tags$i(class = "fa fa-info-circle", style = "margin-right: 8px;"),
            "Tentang Aplikasi"
          )
        ),
        card_body(
          p(
            style = "font-size: 1.05em; line-height: 1.8; color: var(--text-primary); text-align: justify;",
            tags$strong("IRTcompass"), " merupakan aplikasi analisis ",
            tags$strong("Item Response Theory (IRT)"),
            " yang dikembangkan sebagai ", tags$strong("paket R (R package)"),
            " dengan antarmuka interaktif berbasis Shiny. Paket ini mengikuti struktur dan konvensi paket R, ",
            "meliputi berkas DESCRIPTION, NAMESPACE, dokumentasi fungsi, deklarasi dependensi, serta lisensi GPL-3."
          ),
          p(
            style = "font-size: 1.05em; line-height: 1.8; color: var(--text-primary); text-align: justify;",
            "Aplikasi ini mengintegrasikan proses analisis mulai dari pemeriksaan data, kalibrasi parameter, ",
            "perbandingan model, estimasi kemampuan, hingga analisis ",
            tags$em("Differential Item Functioning (DIF)"),
            " dalam satu lingkungan kerja yang mudah digunakan."
          ),
          p(
            style = "font-size: 1.05em; line-height: 1.8; color: var(--text-primary); text-align: justify;",
            "Mesin komputasi utama yang digunakan adalah paket ", tags$strong("mirt"),
            ", yang menyediakan estimasi model IRT unidimensi dan multidimensi untuk data dikotomus, politomus, ",
            "dan campuran. Salah satu keunggulan utama ", tags$strong("IRTcompass"),
            " adalah pendekatannya sebagai ", tags$strong("Decision Support System (DSS)"),
            " yang membantu pengguna memilih model IRT secara sistematis, transparan, ",
            "dan berbasis bukti ilmiah tanpa menggantikan pertimbangan ilmiah pengguna."
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # PENGEMBANG
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-user", style = "margin-right: 8px;"),
        "Pengembang"
      ),
      
      div(
        style = "max-width: 480px; margin: 0 auto;",
        card(
          card_body(
            div(
              style = "text-align: center; padding: 25px 20px;",
              div(
                style = paste0(
                  "width: 100px; height: 100px; border-radius: 50%; ",
                  "background: linear-gradient(135deg, #3498DB, #2C3E50); ",
                  "display: flex; align-items: center; justify-content: center; ",
                  "margin: 0 auto 15px auto; box-shadow: 0 4px 12px rgba(52, 152, 219, 0.25);"
                ),
                tags$i(
                  class = "fa fa-laptop-code",
                  style = "font-size: 2.5em; color: white;"
                )
              ),
              div(
                class = "dev-name",
                style = "font-size: 1.2em; font-weight: 700; color: var(--text-primary); margin-bottom: 5px;",
                "Hari Purnomo Susanto"
              ),
              div(
                style = "color: #3498DB; font-weight: 600; font-size: 0.9em; margin-bottom: 10px;",
                "Pengembang Software"
              ),
              div(
                style = "color: #7f8c8d; font-size: 0.85em; line-height: 1.6;",
                "STKIP PGRI Pacitan",
                tags$br(),
                "Jawa Timur, Indonesia"
              ),
              div(
                style = "margin-top: 16px; padding-top: 14px; border-top: 1px solid var(--border-light);",
                div(
                  style = "font-size: 1em; font-weight: 700; color: var(--text-primary); margin-bottom: 3px;",
                  "Ari Setiawan"
                ),
                div(
                  style = "color: #3498DB; font-weight: 600; font-size: 0.85em; margin-bottom: 6px;",
                  "Pengembang Software"
                )
              ),
              div(
                style = "margin-top: 16px; padding-top: 14px; border-top: 1px solid var(--border-light);",
                div(
                  style = "font-size: 1em; font-weight: 700; color: var(--text-primary); margin-bottom: 3px;",
                  "Syarief Fajaruddin"
                ),
                div(
                  style = "color: #3498DB; font-weight: 600; font-size: 0.85em; margin-bottom: 6px;",
                  "Pengembang Software"
                )
              ),
              div(
                style = "margin-top: 16px; padding-top: 14px; border-top: 1px solid var(--border-light);",
                div(
                  style = "font-size: 1em; font-weight: 700; color: var(--text-primary); margin-bottom: 3px;",
                  "Mega Isvandiana Purnamasari"
                ),
                div(
                  style = "color: #3498DB; font-weight: 600; font-size: 0.85em; margin-bottom: 6px;",
                  "Pengembang Software"
                )
              ),
              div(
                style = "margin-top: 16px; padding-top: 14px; border-top: 1px solid var(--border-light);",
                div(
                  style = "font-size: 1em; font-weight: 700; color: var(--text-primary); margin-bottom: 3px;",
                  "Faturahman"
                ),
                div(
                  style = "color: #3498DB; font-weight: 600; font-size: 0.85em; margin-bottom: 6px;",
                  "Pengembang Software"
                )
              ),
              div(
                style = "margin-top: 16px; padding-top: 14px; border-top: 1px solid var(--border-light);",
                div(
                  style = "font-size: 1em; font-weight: 700; color: var(--text-primary); margin-bottom: 3px;",
                  "Mobinta Kusuma"
                ),
                div(
                  style = "color: #3498DB; font-weight: 600; font-size: 0.85em; margin-bottom: 6px;",
                  "Pengembang Software"
                )
              ),
              div(
                style = "margin-top: 16px; padding-top: 14px; border-top: 1px solid var(--border-light);",
                div(
                  style = "font-size: 1em; font-weight: 700; color: var(--text-primary); margin-bottom: 3px;",
                  "Johri Sabaryati"
                ),
                div(
                  style = "color: #3498DB; font-weight: 600; font-size: 0.85em; margin-bottom: 6px;",
                  "Pengembang Software"
                )
              )
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # FITUR UTAMA
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-star", style = "margin-right: 8px;"),
        "Fitur Utama"
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        
        card(
          card_body(
            div(
              style = "padding: 15px;",
              tags$h5(
                style = "font-weight: 700; color: var(--text-primary); margin-bottom: 15px;",
                tags$i(class = "fa fa-cubes", style = "margin-right: 8px; color: #3498DB;"),
                "Analisis IRT"
              ),
              tags$ul(
                style = "color: var(--text-primary); line-height: 2;",
                tags$li("Unidimensional Dichotomous IRT (1PL, 2PL, 3PL, 4PL)"),
                tags$li("Unidimensional Polytomous IRT (GRM, GPCM, PCM)"),
                tags$li("Unidimensional Mixed-format IRT"),
                tags$li("Multidimensional Dichotomous IRT"),
                tags$li("Multidimensional Polytomous IRT"),
                tags$li("Multidimensional Mixed-format IRT"),
                tags$li("Confirmatory IRT (Simple, Cross-loading, Bifactor, Higher-order)"),
                tags$li("Exploratory IRT")
              )
            )
          )
        ),
        
        card(
          card_body(
            div(
              style = "padding: 15px;",
              tags$h5(
                style = "font-weight: 700; color: var(--text-primary); margin-bottom: 15px;",
                tags$i(class = "fa fa-tools", style = "margin-right: 8px; color: #18BC9C;"),
                "Fitur Pendukung"
              ),
              tags$ul(
                style = "color: var(--text-primary); line-height: 2;",
                tags$li("Model Comparison & Selection (DSS)"),
                tags$li("Model Fit Evaluation (AIC, BIC, Log-Likelihood)"),
                tags$li("Unidimensionality Assessment (AVE, MAP, Scree Plot)"),
                tags$li("Local Independence Assessment (Q3, LD \U000003C7\U000000B2)"),
                tags$li("Item Parameter Calibration dengan Prior"),
                tags$li("Ability Estimation (ML, WLE, EAP, MAP)"),
                tags$li("Score Conversion (rentang bebas)"),
                tags$li("Differential Item Functioning (DIF) \u2014 Standalone"),
                tags$li("Visualisasi ICC, IIF, TIF, SEM"),
                tags$li("Interpretasi Otomatis"),
                tags$li("Ekspor Excel, PDF, dan Grafik")
              )
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # TEKNOLOGI
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-code", style = "margin-right: 8px;"),
        "Teknologi"
      ),
      
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        
        div(
          class = "feature-card",
          style = "padding: 20px;",
          div(style = "font-size: 2em; margin-bottom: 10px;", "\U0001F4CA"),
          div(class = "feature-title", "R Language"),
          div(class = "feature-desc", "Bahasa pemrograman statistik")
        ),
        
        div(
          class = "feature-card",
          style = "padding: 20px;",
          div(style = "font-size: 2em; margin-bottom: 10px;", "\U0001F310"),
          div(class = "feature-title", "Shiny"),
          div(class = "feature-desc", "Framework web interaktif")
        ),
        
        div(
          class = "feature-card",
          style = "padding: 20px;",
          div(style = "font-size: 2em; margin-bottom: 10px;", "\U0001F3A8"),
          div(class = "feature-title", "bslib"),
          div(class = "feature-desc", "Bootstrap 5 UI modern")
        ),
        
        div(
          class = "feature-card",
          style = "padding: 20px;",
          div(style = "font-size: 2em; margin-bottom: 10px;", "\U0001F9E0"),
          div(class = "feature-title", "mirt"),
          div(class = "feature-desc", "Engine IRT utama")
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # PUSTAKA UTAMA
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-book", style = "margin-right: 8px;"),
        "Pustaka Utama"
      ),
      
      card(
        card_body(
          div(
            style = "padding: 10px; line-height: 2; color: var(--text-primary);",
            
            tags$p(
              style = "margin-bottom: 8px;",
              tags$strong("Chalmers, R. P."), " (2012). mirt: A Multidimensional Item Response Theory ",
              "Package for the R Environment. ",
              tags$em("Journal of Statistical Software, 48"), "(6), 1\u201329. ",
              tags$a(
                href = "https://doi.org/10.18637/jss.v048.i06",
                target = "_blank", rel = "noopener noreferrer",
                "DOI: 10.18637/jss.v048.i06"
              )
            ),
            
            tags$p(
              style = "margin-bottom: 8px;",
              tags$strong("de Ayala, R. J."), " (2022). ",
              tags$em("The Theory and Practice of Item Response Theory"), " (2nd ed.). ",
              "Guilford Press."
            ),
            
            tags$p(
              style = "margin-bottom: 8px;",
              tags$strong("Embretson, S. E., & Reise, S. P."), " (2000). ",
              tags$em("Item Response Theory for Psychologists"), ". ",
              "Lawrence Erlbaum Associates."
            ),
            
            tags$p(
              style = "margin-bottom: 8px;",
              tags$strong("Hambleton, R. K., Swaminathan, H., & Rogers, H. J."), " (1991). ",
              tags$em("Fundamentals of Item Response Theory"), ". ",
              "Sage Publications."
            ),
            
            tags$p(
              style = "margin-bottom: 8px;",
              tags$strong("Reckase, M. D."), " (2009). ",
              tags$em("Multidimensional Item Response Theory"), ". ",
              "Springer."
            ),
            
            tags$p(
              style = "margin-bottom: 8px;",
              tags$strong("Chang, W., Cheng, J., Allaire, J., et al."), " (2023). ",
              tags$em("shiny: Web Application Framework for R"), ". ",
              "R package."
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # CARA MENGUTIP
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-quote-right", style = "margin-right: 8px;"),
        "Cara Mengutip / How to Cite"
      ),
      
      card(
        card_body(
          div(
            style = "padding: 10px; line-height: 1.9; color: var(--text-primary);",
            p(
              style = "font-size: 1.02em;",
              "Jika ", tags$strong("IRTcompass"), " digunakan dalam penelitian atau publikasi ilmiah, ",
              "mohon kutip paket ini beserta mesin komputasi yang digunakan:"
            ),
            pre(
              style = "background: var(--bg-section); border: 1px solid var(--border-light); border-radius: var(--radius); padding: 14px 16px; font-size: 0.9em; white-space: pre-wrap; color: var(--text-primary); margin-bottom: 10px;",
              paste0(
                "Susanto, H. P., Setiawan, A., Fajaruddin, S., Purnamasari, M. I., ",
                "Faturahman, Kusuma, M., & Sabaryati, J. (", format(Sys.Date(), "%Y"),
                "). irtcompass: Interactive Item Response Theory Analysis with ",
                "Decision Support (Version ", irt_version, ") [R package]. ",
                "STKIP PGRI Pacitan. https://github.com/haripurnomosusanto/irtcompass"
              )
            ),
            pre(
              style = "background: var(--bg-section); border: 1px solid var(--border-light); border-radius: var(--radius); padding: 14px 16px; font-size: 0.9em; white-space: pre-wrap; color: var(--text-primary); margin-bottom: 0;",
              "Chalmers, R. P. (2012). mirt: A Multidimensional Item Response Theory Package for the R Environment. Journal of Statistical Software, 48(6), 1-29. doi:10.18637/jss.v048.i06"
            ),
            p(
              style = "margin-top: 10px; margin-bottom: 0; font-size: 0.88em; color: var(--text-muted); font-style: italic;",
              "Teks sitasi akan disesuaikan otomatis dengan versi paket yang terpasang."
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # VIDEO TUTORIAL
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-play-circle", style = "margin-right: 8px;"),
        "Video Tutorial"
      ),
      
      card(
        card_body(
          div(
            style = "text-align: center; padding: 25px;",
            div(style = "font-size: 3em; margin-bottom: 15px;", "\U0001F3AC"),
            p(
              style = "font-size: 1.05em; color: var(--text-primary);",
              "Untuk mempelajari penggunaan aplikasi secara lebih rinci,",
              tags$br(),
              "silakan melihat video tutorial yang tersedia melalui kanal YouTube."
            ),
            tags$br(),
            actionButton(
              ns("btn_youtube"),
              label = tagList(
                tags$i(class = "fa fa-youtube", style = "margin-right: 8px;"),
                "Buka Kanal YouTube"
              ),
              class = "btn btn-danger btn-lg",
              style = "padding: 12px 30px;",
              onclick = "window.open('https://www.youtube.com', '_blank')"
            ),
            tags$br(), tags$br(),
            p(
              style = "color: #95a5a6; font-style: italic; font-size: 0.9em;",
              "(Tautan YouTube akan diperbarui pada versi final aplikasi.)"
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # KONTAK
      # --------------------------------------------------
      tags$div(
        class = "section-title",
        tags$i(class = "fa fa-envelope", style = "margin-right: 8px;"),
        "Kontak"
      ),
      
      card(
        card_body(
          div(
            style = "text-align: center; padding: 20px;",
            
            layout_columns(
              col_widths = c(4, 4, 4),
              
              div(
                style = "padding: 15px;",
                tags$i(
                  class = "fa fa-envelope",
                  style = "font-size: 2em; color: #3498DB; margin-bottom: 10px;"
                ),
                tags$br(),
                tags$strong("Email"),
                tags$br(),
                tags$span(style = "color: #7f8c8d; font-size: 0.9em;", "haripurnomosusanto@gmail.com")
              ),
              
              div(
                style = "padding: 15px;",
                tags$i(
                  class = "fa fa-university",
                  style = "font-size: 2em; color: #18BC9C; margin-bottom: 10px;"
                ),
                tags$br(),
                tags$strong("Institusi"),
                tags$br(),
                tags$span(style = "color: #7f8c8d;", "STKIP PGRI Pacitan")
              ),
              
              div(
                style = "padding: 15px;",
                tags$i(
                  class = "fa fa-map-marker-alt",
                  style = "font-size: 2em; color: #F39C12; margin-bottom: 10px;"
                ),
                tags$br(),
                tags$strong("Lokasi"),
                tags$br(),
                tags$span(style = "color: #7f8c8d;", "Pacitan, Jawa Timur, Indonesia")
              )
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # SEPARATOR
      # --------------------------------------------------
      div(class = "separator"),
      
      # --------------------------------------------------
      # LISENSI
      # --------------------------------------------------
      card(
        card_body(
          div(
            style = "text-align: center; padding: 20px; color: #7f8c8d;",
            tags$i(
              class = "fa fa-shield-alt",
              style = "font-size: 2em; color: #95a5a6; margin-bottom: 15px;"
            ),
            tags$br(),
            tags$strong(style = "color: var(--text-primary);", "Lisensi"),
            tags$br(), tags$br(),
            "Aplikasi ini dikembangkan untuk keperluan ",
            tags$strong("penelitian disertasi"), " dan ",
            tags$strong("pengembangan ilmu pengetahuan"), ".",
            tags$br(),
            "Didistribusikan sebagai paket R di bawah lisensi ", tags$strong("GPL-3"),
            " (mencakup hak penggunaan, modifikasi, dan redistribusi sesuai ketentuan GPL-3).",
            tags$br(), tags$br(),
            tags$span(
              style = "font-size: 0.85em;",
              paste0("\U000000A9 ", format(Sys.Date(), "%Y"),
                     " Hari Purnomo Susanto, Ari Setiawan, Syarief Fajaruddin, Mega Isvandiana Purnamasari, Faturahman, Mobinta Kusuma, Johri Sabaryati \u2014 All Rights Reserved")
            )
          )
        )
      ),
      
      # --------------------------------------------------
      # TOMBOL NAVIGASI
      # --------------------------------------------------
      div(
        style = "text-align: center; padding: 20px;",
        layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,
          
          actionButton(
            ns("btn_ke_beranda"),
            label = tagList(
              tags$i(class = "fa fa-home", style = "margin-right: 8px;"),
              "Kembali ke Halaman Awal"
            ),
            class = "btn btn-primary btn-lg",
            style = "width: 100%; padding: 12px;"
          ),
          
          actionButton(
            ns("btn_mulai"),
            label = tagList(
              tags$i(class = "fa fa-play", style = "margin-right: 8px;"),
              "Mulai Analisis"
            ),
            class = "btn btn-success btn-lg",
            style = "width: 100%; padding: 12px;"
          )
        )
      ),
      
      # --------------------------------------------------
      # FOOTER
      # --------------------------------------------------
      div(
        class = "app-footer",
        tags$strong(paste0("Version ", irt_version)),
        tags$br(),
        "IRTcompass - Interactive Item Response Theory Analysis with Decision Support",
        tags$br(),
        paste0("\U000000A9 ", format(Sys.Date(), "%Y"),
               " Hari Purnomo Susanto, Ari Setiawan, Syarief Fajaruddin, Mega Isvandiana Purnamasari, Faturahman, Mobinta Kusuma, Johri Sabaryati \u2014 All Rights Reserved")
      )
    )
  )
}

# ================================================================
# SERVER
# ================================================================
mod_tentang_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    
    # Kembali ke Halaman Awal: reload aplikasi agar sesi Shiny baru
    # (seluruh data input & hasil analisis sebelumnya dibersihkan).
    observeEvent(input$btn_ke_beranda, {
      session$reload()
    })
    
    # Navigasi: Mulai Analisis
    observeEvent(input$btn_mulai, {
      updateTabsetPanel(
        session = parent_session,
        inputId = "main_nav",
        selected = "tab_input"
      )
    })
    
  })
}