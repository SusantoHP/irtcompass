# ================================================================
# IRTcompass - mod_penskoran.R
# Halaman Penskoran (Estimasi Kemampuan) - Layout Sidebar + Main
# ================================================================

# ================================================================
# UI
# ================================================================
mod_penskoran_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "sci-layout",

      # ===========================================
      # SIDEBAR KIRI: KONTROL
      # ===========================================
      div(
        class = "sci-sidebar",

        # --- 1. Sumber Parameter Butir ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
            tags$span("SUMBER PARAMETER BUTIR"),
            actionButton(ns("help_sumber_param"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          radioButtons(
            ns("sumber_param"),
            label = NULL,
            choices = c(
              "Model Internal (Hasil Kalibrasi)" = "internal",
              "Parameter Eksternal (Upload File)" = "eksternal"
            ),
            selected = "internal",
            width = "100%"
          ),

          # --- Panel Mode 1: Internal ---
          conditionalPanel(
            condition = sprintf("input['%s'] == 'internal'", ns("sumber_param")),
            div(
              style = "margin-top:12px; padding:10px 12px; background:var(--bg-section); border-radius:var(--radius); border:1px solid var(--border-light);",
              tags$label(
                style = "font-weight:600; color:var(--text-label); margin-bottom:6px; display:block; font-size:0.85em;",
                "Data Peserta yang Dikalkulasi:"
              ),
              radioButtons(
                ns("internal_data_mode"),
                label = NULL,
                choices = c(
                  "Data Kalibrasi (Saat Ini)" = "kalibrasi",
                  "Peserta Baru (.xlsx)"       = "peserta_baru"
                ),
                selected = "kalibrasi"
              ),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'peserta_baru'", ns("internal_data_mode")),
                fileInput(
                  ns("file_internal_new_resp"),
                  label = NULL,
                  accept = c(".xlsx"),
                  placeholder = "Respons peserta baru",
                  width = "100%"
                ),
                div(
                  style = "font-size:0.75em; color:var(--text-muted); font-style:italic;",
                  "Jumlah dan urutan kolom butir harus sama persis dengan data kalibrasi."
                )
              )
            )
          ),

          # --- Panel Mode 2: Eksternal ---
          conditionalPanel(
            condition = sprintf("input['%s'] == 'eksternal'", ns("sumber_param")),
            div(
              style = "margin-top:12px; padding:10px 12px; background:var(--bg-section); border-radius:var(--radius); border:1px solid var(--border-light);",
              actionButton(
                ns("btn_contoh_param"),
                label = tagList(
                  tags$i(class = "fa-solid fa-book-open", style = "margin-right:5px;"),
                  "Contoh Format & Template"
                ),
                class = "btn btn-outline-warning btn-sm btn-block",
                style = "margin-bottom:10px; font-weight:600;"
              ),
              fileInput(ns("file_param"), label = "1. File Parameter (.xlsx)",
                        accept = c(".xlsx"), placeholder = "Pilih file parameter", width = "100%"),
              fileInput(ns("file_response"), label = "2. File Respons (.xlsx)",
                        accept = c(".xlsx"), placeholder = "Pilih file respons", width = "100%"),
              selectInput(
                ns("ext_model"), label = "Model IRT Parameter",
                choices = c(
                  "Rasch / 1PL" = "Rasch",
                  "2PL" = "2PL",
                  "3PL" = "3PL",
                  "4PL" = "4PL",
                  "GRM (Graded Response)" = "graded",
                  "GPCM" = "gpcm",
                  "PCM" = "PCM",
                  "Multidimensional MIRT" = "mirt"
                ),
                selected = "2PL", width = "100%"
              ),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'mirt'", ns("ext_model")),
                uiOutput(ns("ui_ext_mirt_syntax_guide")),
                radioButtons(
                  ns("ext_mirt_type"),
                  label = "Pendekatan MIRT Eksternal",
                  choices = c(
                    "Exploratory (Jumlah Dimensi)" = "exploratory",
                    "Confirmatory (Syntax)" = "confirmatory"
                  ),
                  selected = "exploratory"
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'exploratory'", ns("ext_mirt_type")),
                  numericInput(ns("ext_ndim"), "Jumlah Dimensi", value = 2, min = 2, max = 10, step = 1, width = "100%")
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'confirmatory'", ns("ext_mirt_type")),
                  textAreaInput(
                    ns("ext_mirt_syntax"), label = "Syntax Confirmatory MIRT",
                    value = "", rows = 5, width = "100%",
                    placeholder = "F1 = 1-5\nF2 = 6-10\nCOV = F1*F2"
                  ),
                  actionButton(
                    ns("btn_auto_ext_syntax"),
                    label = tagList(
                      tags$i(class = "fa-solid fa-wand-magic-sparkles", style = "margin-right:4px;"),
                      "Auto-Generate Syntax"
                    ),
                    class = "btn btn-outline-primary btn-sm btn-block"
                  )
                )
              ),
              actionButton(
                ns("btn_load_ext"),
                label = tagList(
                  tags$i(class = "fa fa-upload", style = "margin-right:5px;"),
                  "Muat Parameter Eksternal"
                ),
                class = "btn btn-primary btn-block",
                style = "margin-top:8px; padding:8px;"
              ),
              uiOutput(ns("ui_ext_status"))
            )
          ),

          uiOutput(ns("ui_model_info"))
        ),

        # --- 2. Metode Estimasi Kemampuan ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
            tags$span("METODE ESTIMASI KEMAMPUAN"),
            actionButton(ns("help_metode_theta"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          selectInput(
            ns("metode_theta"), label = NULL,
            choices = c(
              "Maximum Likelihood (ML)"     = "ML",
              "Weighted Likelihood (WL)"    = "WLE",
              "Expected A Posteriori (EAP)" = "EAP",
              "Maximum A Posteriori (MAP)"  = "MAP"
            ),
            selected = "EAP", width = "100%"
          ),
          actionButton(
            ns("btn_estimate"),
            label = tagList(
              tags$i(class = "fa fa-play-circle", style = "margin-right:6px;"),
              "Jalankan Estimasi"
            ),
            class = "btn btn-primary btn-block",
            style = "margin-top:10px; padding:10px; font-weight:700;"
          )
        ),

        # --- 3. Transformasi Skor IRT ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
            tags$span("TRANSFORMASI SKOR IRT"),
            actionButton(ns("help_transformasi"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          div(style = "font-size:0.76em; color:var(--text-muted); margin-bottom:8px; line-height:1.45;",
              "Untuk model MIRT, theta dibaca sebagai profil per dimensi. Konversi dilakukan terpisah untuk setiap dimensi; tidak ada penjumlahan menjadi skor total."),
          div(
            style = "font-size:0.78em; font-weight:700; color:var(--text-label); margin-bottom:2px;",
            "Domain: Rentang Theta"
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput(ns("theta_min"), "Theta Min", value = -3.0, step = 0.5, width = "100%"),
            numericInput(ns("theta_max"), "Theta Max", value = 3.0, step = 0.5, width = "100%")
          ),
          div(
            style = "font-size:0.78em; font-weight:700; color:var(--text-label); margin-bottom:2px; margin-top:6px;",
            "Range: Rentang Skor"
          ),
          layout_columns(
            col_widths = c(6, 6),
            numericInput(ns("skor_min"), "Skor Min", value = 0, step = 1, width = "100%"),
            numericInput(ns("skor_max"), "Skor Max", value = 100, step = 1, width = "100%")
          ),
          actionButton(
            ns("btn_konversi"),
            label = tagList(
              tags$i(class = "fa fa-sync", style = "margin-right:5px;"),
              "Konversi Skor"
            ),
            class = "btn btn-primary btn-block",
            style = "margin-top:10px; padding:8px;"
          ),
          actionButton(
            ns("btn_simpan_formula"),
            label = tagList(
              tags$i(class = "fa fa-save", style = "margin-right:5px;"),
              "Simpan Formula"
            ),
            class = "btn btn-outline-success btn-block btn-sm",
            style = "margin-top:6px;"
          )
        )
      ),

      # ===========================================
      # PANEL KANAN: HASIL
      # ===========================================
      div(
        class = "sci-main",

        tags$div(
          class = "section-title",
          tags$i(class = "fa fa-bullseye"),
          "Hasil Penskoran (Estimasi Kemampuan)"
        ),
        div(style = "font-size:0.84em; color:var(--text-muted); margin:-6px 0 12px; line-height:1.5;",
            "Untuk model MIRT, theta dibaca sebagai vektor profil: setiap dimensi memiliki theta dan SE sendiri. ",
            "Tidak ada penjumlahan theta antar dimensi menjadi skor total."),

        conditionalPanel(
          condition = paste0("!", "output['", ns("theta_ready"), "']"),
          div(
            style = "text-align:center; padding:80px 40px; color:var(--text-muted);",
            tags$i(class = "fa-solid fa-user-pen", style = "font-size:4em; margin-bottom:20px; color:#d1d5db;"),
            tags$br(),
            tags$span(style = "font-size:1.1em; font-weight:500;", "Belum ada hasil estimasi"),
            tags$br(),
            tags$span(
              style = "display:inline-block; margin-top:10px; padding:8px 16px; border-radius:8px; background:var(--accent-light); border:1.5px solid var(--accent); font-size:0.95em; font-weight:700; color:var(--accent);",
              tags$i(class = "fa-solid fa-arrow-left", style = "margin-right:6px;"),
              "Atur sumber parameter, metode, lalu klik 'Jalankan Estimasi' pada panel kiri."
            )
          )
        ),

        conditionalPanel(
          condition = paste0("output['", ns("theta_ready"), "']"),
          tagList(

            # --- Ringkasan ---
            div(
              class = "output-card",
              div(class = "output-card-header",
                  tags$i(class = "fa fa-chart-pie"), "Ringkasan Hasil Penskoran"),
              div(class = "output-card-body", uiOutput(ns("ui_ringkasan")))
            ),

            # --- Tabel Hasil Estimasi ---
            div(
              class = "output-card",
              div(class = "output-card-header",
                  tags$i(class = "fa fa-table"), "Hasil Estimasi Kemampuan"),
              div(
                class = "output-card-body",
                div(style = "overflow-x:auto;", DTOutput(ns("tbl_theta"))),
                tags$br(),
                div(
                  style = "text-align:right;",
                  downloadButton(ns("dl_theta"), tagList(
                    tags$i(class = "fa fa-download", style = "margin-right:5px;"), "Ekspor ke Excel"),
                    class = "btn btn-success")
                )
              )
            ),

            # --- Distribusi Theta ---
            div(
              class = "output-card",
              div(class = "output-card-header",
                  tags$i(class = "fa fa-chart-bar"), "Distribusi Kemampuan (theta)"),
              div(class = "output-card-body",
                  plotOutput(ns("plot_theta_dist"), height = "400px"))
            ),

            # --- Wright Map (peserta vs letak butir, satu sumbu logit) ---
            conditionalPanel(
              condition = paste0("output['", ns("theta_ready"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-map"), "Wright Map (Peserta vs Butir)"),
                div(class = "output-card-body",
                    plotOutput(ns("plot_wright"), height = "480px"),
                    tags$div(style = "font-size:0.78em; color:#6b7280; margin-top:6px;",
                             "Histogram = sebaran peserta pada sumbu theta; titik berlabel = letak butir (b) pada dimensi dominannya. Butir di antara dua kelompok peserta paling menawarkan informasi maksimum."),
                    uiOutput(ns("ui_wright_interp"))
                )
              )
            ),

            # --- Ekspor Laporan PDF (mesin grid) ---
            conditionalPanel(
              condition = paste0("output['", ns("theta_ready"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-file-export"), "Ekspor Laporan (Skor)"),
                div(class = "output-card-body",
                    div(style = "display:flex; gap:10px; flex-wrap:wrap;",
                        downloadButton(ns("dl_laporan_pdf"), tagList(
                          tags$i(class = "fa-solid fa-file-pdf", style = "margin-right:5px;"),
                          "Laporan Skor (PDF)"), class = "btn btn-primary")),
                    tags$div(style = "font-size:0.78em; color:#6b7280; margin-top:6px;",
                             "Isi laporan: bagian Hasil (jika sudah dijalankan di sesi ini) + skor + Wright map + interpretasi & saran."))
              )
            ),

            # --- Hasil Konversi (muncul setelah tombol Konversi) ---
            conditionalPanel(
              condition = paste0("output['", ns("konversi_ready"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-exchange-alt"), "Hasil Konversi Skor"),
                div(
                  class = "output-card-body",
                  div(style = "overflow-x:auto;", DTOutput(ns("tbl_konversi"))),
                  tags$br(),
                  div(
                    style = "text-align:right;",
                    downloadButton(ns("dl_konversi"), tagList(
                      tags$i(class = "fa fa-download", style = "margin-right:5px;"),
                      "Ekspor Hasil Konversi"),
                      class = "btn btn-success")
                  ),
                  tags$br(), tags$br(),
                  plotOutput(ns("plot_konversi"), height = "350px")
                )
              )
            ),

            # --- Interpretasi ---
            div(
              class = "output-card",
              div(class = "output-card-header",
                  tags$i(class = "fa fa-lightbulb"), "Interpretasi Distribusi Kemampuan"),
              div(class = "output-card-body", uiOutput(ns("ui_interpretasi")))
            ),

            # --- Navigasi ---
            div(
              style = "text-align:center; padding:10px 0 20px;",
              layout_columns(
                col_widths = c(4, 4, 4),
                fill = FALSE,
                actionButton(ns("btn_kembali"),
                             label = tagList(tags$i(class = "fa fa-arrow-left", style = "margin-right:6px;"), "Hasil Analisis"),
                             class = "btn btn-secondary"),
                downloadButton(ns("dl_theta_xl"),
                               tagList(tags$i(class = "fa fa-file-excel", style = "margin-right:6px;"), "Ekspor Excel"),
                               class = "btn btn-success"),
                actionButton(ns("btn_lanjut"),
                             label = tagList("Analisis DIF", tags$i(class = "fa fa-arrow-right", style = "margin-left:6px;")),
                             class = "btn btn-primary")
              )
            )
          )
        ),

        div(
          class = "app-footer",
          "IRTcompass - Interactive Item Response Theory Analysis with Decision Support"
        )
      )
    )
  )
}
# ================================================================
# SERVER
# ================================================================
mod_penskoran_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ------------------------------------------------
    # Reactive values
    # ------------------------------------------------
    rv <- reactiveValues(
      theta_ready     = FALSE,
      konversi_ready  = FALSE,
      theta_df        = NULL,
      konversi_df     = NULL,
      ext_params      = NULL,
      ext_response    = NULL,
      ext_model       = NULL,
      ext_mirt_type   = NULL,
      ext_mirt_syntax = NULL,
      ext_ndim        = NULL,
      ext_loaded      = FALSE,
      use_source      = "internal",
      model_obj       = NULL
    )
    
    # ------------------------------------------------
    # Flags
    # ------------------------------------------------
    output$theta_ready <- reactive({ rv$theta_ready })
    outputOptions(output, "theta_ready", suspendWhenHidden = FALSE)
    
    output$konversi_ready <- reactive({ rv$konversi_ready })
    outputOptions(output, "konversi_ready", suspendWhenHidden = FALSE)

    # ------------------------------------------------
    # WORKSPACE hook: simpan/muat status modul Skor
    # ------------------------------------------------
    ws_reg_save("penskoran", function() list(
      theta_df       = rv$theta_df,
      konversi_df    = rv$konversi_df,
      model_obj      = rv$model_obj,
      theta_ready    = rv$theta_ready,
      konversi_ready = rv$konversi_ready,
      ext_params     = rv$ext_params,
      ext_response   = rv$ext_response,
      ext_model      = rv$ext_model,
      ext_mirt_type  = rv$ext_mirt_type,
      ext_mirt_syntax= rv$ext_mirt_syntax,
      ext_ndim       = rv$ext_ndim,
      ext_loaded     = rv$ext_loaded
    ))
    ws_reg_load("penskoran", function(st) {
      rv$theta_df       <- st$theta_df
      rv$konversi_df    <- st$konversi_df
      rv$model_obj      <- st$model_obj
      rv$theta_ready    <- isTRUE(st$theta_ready)
      rv$konversi_ready <- isTRUE(st$konversi_ready)
      rv$ext_params     <- st$ext_params
      rv$ext_response   <- st$ext_response
      rv$ext_model      <- st$ext_model
      rv$ext_mirt_type  <- st$ext_mirt_type
      rv$ext_mirt_syntax<- st$ext_mirt_syntax
      rv$ext_ndim       <- st$ext_ndim
      rv$ext_loaded     <- isTRUE(st$ext_loaded)
    })
    
    # ------------------------------------------------
    # BLOK 1: Info sumber internal
    # ------------------------------------------------
    output$ui_info_internal <- renderUI(NULL)
    
    # ------------------------------------------------
    # Load parameter eksternal
    # ------------------------------------------------
    observeEvent(input$btn_load_ext, {
      req(input$file_param, input$file_response)
      
      tryCatch({
        rv$ext_params <- as.data.frame(readxl::read_excel(input$file_param$datapath))
        rv$ext_response <- as.data.frame(readxl::read_excel(input$file_response$datapath))
        rv$ext_model <- input$ext_model
        rv$ext_mirt_type <- input$ext_mirt_type
        rv$ext_mirt_syntax <- input$ext_mirt_syntax
        rv$ext_ndim <- input$ext_ndim
        rv$ext_loaded <- TRUE
        
        showNotification("Parameter dan respons eksternal berhasil dimuat!",
                         type = "message", duration = 3)
      }, error = function(e) {
        showNotification(paste0("Error: ", e$message), type = "error", duration = 5)
      })
    })
    
    output$ui_ext_status <- renderUI({
      if (rv$ext_loaded) {
        model_desc <- if (rv$ext_model == "mirt") {
          if (!is.null(rv$ext_mirt_type) && rv$ext_mirt_type == "confirmatory") {
            "Multidimensional MIRT (Confirmatory Syntax)"
          } else {
            paste0("Multidimensional MIRT (Exploratory ", rv$ext_ndim, " Dimensi)")
          }
        } else {
          rv$ext_model
        }
        div(
          class = "alert alert-success",
          style = "margin-top: 15px;",
          tags$i(class = "fa fa-check-circle", style = "margin-right: 8px;"),
          "Parameter eksternal berhasil dimuat.",
          tags$br(),
          paste0("Jumlah butir: ", nrow(rv$ext_params),
                 " | Jumlah peserta: ", nrow(rv$ext_response),
                 " | Model: ", model_desc)
        )
      }
    })
    
    output$ui_ext_mirt_syntax_guide <- renderUI({
      div(
        class = "alert alert-info",
        style = "font-size:0.85em; padding: 10px 14px; margin-bottom: 10px;",
        tags$i(class = "fa-solid fa-lightbulb", style = "margin-right: 6px; color: #f59e0b;"),
        tags$strong("Petunjuk Sintaks Confirmatory MIRT Eksternal:"), tags$br(),
        "\u2022 Masukkan struktur muatan faktor untuk menghubungkan butir ke masing-masing dimensi.", tags$br(),
        "\u2022 Anda dapat menggunakan indeks urutan butir (contoh: ", tags$code("F1 = 1-5"), ") atau nama kolom/item (contoh: ", tags$code("F1 = d1,d2,d3"), ").", tags$br(),
        "\u2022 Gunakan ", tags$code("COV = F1*F2"), " untuk mengestimasikan korelasi antar-faktor laten.", tags$br(),
        "\u2022 Klik tombol ", tags$strong("Auto-Generate Sintaks dari Data"), " untuk membuat sintaks awal secara otomatis."
      )
    })
    
    # Auto-generate MIRT syntax for external data
    generate_ext_mirt_syntax <- function() {
      item_names <- NULL
      if (!is.null(input$file_response)) {
        try({
          df_r <- readxl::read_excel(input$file_response$datapath, n_max = 2)
          item_names <- colnames(df_r)
        }, silent = TRUE)
      }
      if (is.null(item_names) && !is.null(input$file_param)) {
        try({
          df_p <- readxl::read_excel(input$file_param$datapath)
          if ("item" %in% tolower(names(df_p))) {
            col_idx <- which(tolower(names(df_p)) == "item")
            item_names <- as.character(df_p[[col_idx]])
          }
        }, silent = TRUE)
      }
      
      if (is.null(item_names) || length(item_names) == 0) {
        return("F1 = 1-5\nF2 = 6-10\nCOV = F1*F2")
      }
      
      prefixes <- sub("^[\\.\\_]*([A-Za-z]+).*", "\\1", item_names)
      prefixes[prefixes == item_names] <- "Item"
      groups <- split(item_names, prefixes)
      
      if (length(groups) >= 2) {
        syntax_lines <- c()
        f_names <- c()
        idx <- 1
        for (grp_name in names(groups)) {
          f_name <- paste0("F", idx)
          f_names <- c(f_names, f_name)
          items_str <- paste(groups[[grp_name]], collapse = ",")
          syntax_lines <- c(syntax_lines, paste0(f_name, " = ", items_str))
          idx <- idx + 1
        }
        cov_pairs <- c()
        for (i in 1:(length(f_names)-1)) {
          for (j in (i+1):length(f_names)) {
            cov_pairs <- c(cov_pairs, paste0(f_names[i], "*", f_names[j]))
          }
        }
        syntax_lines <- c(syntax_lines, paste0("COV = ", paste(cov_pairs, collapse = ", ")))
        return(paste(syntax_lines, collapse = "\n"))
      } else {
        n_fact <- if (!is.null(input$ext_ndim)) input$ext_ndim else 2
        n_items <- length(item_names)
        items_per_f <- ceiling(n_items / n_fact)
        syntax_lines <- c()
        f_names <- c()
        for (k in 1:n_fact) {
          start_i <- (k - 1) * items_per_f + 1
          end_i <- min(k * items_per_f, n_items)
          if (start_i <= n_items) {
            f_name <- paste0("F", k)
            f_names <- c(f_names, f_name)
            syntax_lines <- c(syntax_lines, paste0(f_name, " = ", start_i, "-", end_i))
          }
        }
        cov_pairs <- c()
        if (length(f_names) >= 2) {
          for (i in 1:(length(f_names)-1)) {
            for (j in (i+1):length(f_names)) {
              cov_pairs <- c(cov_pairs, paste0(f_names[i], "*", f_names[j]))
            }
          }
          syntax_lines <- c(syntax_lines, paste0("COV = ", paste(cov_pairs, collapse = ", ")))
        }
        return(paste(syntax_lines, collapse = "\n"))
      }
    }
    
    observeEvent(input$btn_auto_ext_syntax, {
      syn <- generate_ext_mirt_syntax()
      updateTextAreaInput(session, "ext_mirt_syntax", value = syn)
      showNotification("Sintaks model MIRT berhasil dibuat otomatis!", type = "message", duration = 3)
    })
    
    # ------------------------------------------------
    # BLOK 2: Model info
    # ------------------------------------------------
    output$ui_model_info <- renderUI({
      if (input$sumber_param == "internal") {
        return(NULL)
      }
      if (input$sumber_param == "eksternal" && rv$ext_loaded) {
        model_title <- if (rv$ext_model == "mirt") {
          if (!is.null(rv$ext_mirt_type) && rv$ext_mirt_type == "confirmatory") {
            "Confirmatory MIRT"
          } else {
            paste0("Exploratory MIRT (", rv$ext_ndim, " Dimensi)")
          }
        } else {
          rv$ext_model
        }
        div(
          style = paste0(
            "text-align: center; padding: 20px; ",
            "background: linear-gradient(135deg, #fff3cd, #fef9e7); ",
            "border-radius: 12px; border-left: 5px solid #F39C12;"
          ),
          tags$span(style = "font-size: 0.9em; color: #7f8c8d;", "Model Eksternal"),
          tags$br(),
          tags$span(
            style = "font-size: 1.8em; font-weight: 800; color: #856404;",
            model_title
          )
        )
      } else {
        div(
          class = "alert alert-info",
          tags$i(class = "fa fa-info-circle", style = "margin-right: 8px;"),
          "Model belum tersedia. Pilih sumber parameter terlebih dahulu."
        )
      }
    })
    
    # ================================================================
    # SKORING TERPUSAT (fixed-parameter): satu jalur untuk semua sumber
    # parameter. Secara teori parameter butir diperlakukan known (fixed)
    # dan distribusi laten standar dipakai apa adanya dari tabel parameter
    # (MEAN/COV); theta kemudian diestimasi dengan fscores sesuai metode
    # terpilih. Kode respons adalah indeks kategori berurutan; penyesuaian
    # asal kode hanya terhadap minimum kalibrasi pada jalur internal.
    # ================================================================
    prepare_score_response <- function(resp_data, item_names, orig_min = NULL) {
      nd <- as.data.frame(resp_data[, item_names, drop = FALSE])
      nd[] <- lapply(seq_along(nd), function(j) {
        x <- suppressWarnings(as.numeric(as.character(nd[[j]])))
        if (all(is.na(x))) return(as.integer(x))
        if (!is.null(orig_min)) {
          lo <- min(x, na.rm = TRUE)
          # Selaraskan kode kategori: geser agar min sama dengan data kalibrasi
          if (is.finite(lo) && is.finite(orig_min[j]) && lo != orig_min[j])
            x <- x - (lo - orig_min[j])
        }
        as.integer(round(x))
      })
      nd
    }

    build_fixed_score_model <- function(resp_data, spec) {
      if (identical(spec$kind, "internal")) {
        fit_fixed_parameter_model_from_mod(resp_data, spec$mod)
      } else {
        fit_fixed_parameter_model(resp_data, spec$param_df, spec$model_type,
                                  spec$n_dim %||% 1, spec$mirt_type %||% "exploratory",
                                  spec$mirt_syntax %||% "")
      }
    }

    score_theta <- function(resp_data, spec, method = "EAP") {
      mod_use <- build_fixed_score_model(resp_data, spec)
      nf <- get_model_nfact(mod_use)
      scores <- fscores(mod_use, method = method, full.scores = TRUE,
                        full.scores.SE = TRUE, QMC = nf > 3)
      list(scores = scores, model = mod_use, nf = nf)
    }

    # ================================================================
    # HELPER: Klon model dengan data respons baru (fixed params)
    # ================================================================
    fit_fixed_parameter_model_from_mod <- function(new_data, mod) {
      item_names <- colnames(mod@Data$data)
      missing_cols <- setdiff(item_names, colnames(new_data))
      if (length(missing_cols) > 0) {
        stop(paste0("kolom tidak ditemukan: ", paste(missing_cols, collapse = ", "),
                    ". Nama dan urutan kolom harus sama persis dengan data kalibrasi."))
      }
      # Kode kategori saat kalibrasi (mis. 0/1) & jumlah kategori per butir
      orig_min <- vapply(mod@Data$data, function(x) suppressWarnings(min(x, na.rm = TRUE)), numeric(1))
      orig_K   <- mod@Data$K

      nd <- prepare_score_response(new_data, item_names, orig_min)

      # Validasi jumlah kategori tidak melebihi model
      new_K <- vapply(nd, function(x) length(unique(na.omit(x))), integer(1))
      bad_k <- which(new_K > orig_K)
      if (length(bad_k) > 0) {
        stop(paste0("butir ", paste(item_names[bad_k], collapse = ", "),
                    " memiliki kategori respons lebih banyak daripada saat kalibrasi."))
      }

      mod_new <- mod
      mod_new@Data$data  <- nd
      mod_new@Data$K     <- pmax(1L, as.integer(pmin(new_K, orig_K)))
      mod_new@Data$nobs  <- nrow(nd)

      # Re-fit 1 siklus dengan SEMUA parameter fixed (est=FALSE): struktur
      # internal (tabdata/Freq) dibangun ulang utk data baru, sehingga
      # fscores membaca pola respons yang benar.
      sv <- mirt::mod2values(mod_new)
      sv$est <- FALSE
      mod_fit <- tryCatch(
        mirt(nd, extract.mirt(mod, "model"),
             itemtype = extract.mirt(mod, "itemtype"),
             pars = sv, TOL = NaN,
             technical = list(NCYCLES = 1), verbose = FALSE),
        error = function(e) NULL
      )
      if (is.null(mod_fit)) {
        stop("gagal membangun model penskoran untuk data respons ini.")
      }
      mod_fit
    }

    # (score_theta terpusat didefinisikan di atas; jalur internal dan
    #  eksternal sama-sama melewatinya)

    # ================================================================
    # HELPER: FIT FIXED PARAMETER MODEL (PERBAIKAN BUG MIRT)
    # ================================================================
    fit_fixed_parameter_model <- function(response_data, param_df, model_type, n_dim = 1, mirt_type = "exploratory", mirt_syntax = "") {
      # Selaraskan kolom respons dengan butir pada file parameter SEBELUM
      # dipakai mirt: kolom bukan-butir (ID, nama, No, dsb.) tidak boleh
      # ikut diestimasi sebagai butir (penyebab theta 0 semua / error
      # "Input data must be integer or numeric values only").
      names(param_df) <- tolower(trimws(names(param_df)))
      if ("item" %in% names(param_df)) {
        its <- trimws(as.character(param_df$item))
        its <- its[nzchar(its)]
        if (length(its) && all(its %in% colnames(response_data)))
          response_data <- response_data[, its, drop = FALSE]
      } else if (nrow(param_df) <= ncol(response_data)) {
        response_data <- response_data[, seq_len(nrow(param_df)), drop = FALSE]
      }
      item_names <- colnames(response_data)
      if (nrow(param_df) > ncol(response_data))
        stop(paste0("file parameter memiliki ", nrow(param_df),
                    " butir tetapi hanya ", ncol(response_data),
                    " kolom respons yang dapat dicocokkan. Periksa kolom Item pada file parameter."))
      nonnum <- names(response_data)[vapply(response_data, function(x) {
        v <- suppressWarnings(as.numeric(as.character(x)))
        all(is.na(v))
      }, logical(1))]
      if (length(nonnum))
        stop(paste0("kolom respons bukan angka: ", paste(nonnum, collapse = ", "),
                    ". Hanya kolom respons butir (angka) yang boleh ada."))
      response_data <- prepare_score_response(response_data, colnames(response_data))

      # PERBAIKAN FATAL BUG: Jika model_type == "mirt", itemtype tidak boleh "mirt".
      # Otomatis deteksi: jika data dikotomus -> "2PL", jika politomus -> "graded".
      if (model_type == "mirt") {
        max_cat <- max(apply(response_data, 2, function(x) length(unique(na.omit(x)))))
        itemtype <- if (max_cat == 2) "2PL" else "graded"
      } else if (model_type == "1PL") {
        itemtype <- "Rasch"
      } else {
        itemtype <- model_type
      }
      
      model_spec <- n_dim
      if (model_type == "mirt") {
        if (identical(mirt_type, "confirmatory") && nzchar(trimws(mirt_syntax))) {
          model_spec <- tryCatch(
            mirt.model(mirt_syntax),
            error = function(e) {
              stop(paste0("Format sintaks model MIRT tidak valid: ", e$message))
            }
          )
        } else {
          model_spec <- n_dim
        }
      }
      
      sv <- mirt(response_data, model_spec, itemtype = itemtype, pars = "values")
      
      for (i in seq_along(item_names)) {
        it_name <- item_names[i]
        p_row <- if ("item" %in% names(param_df)) {
          param_df[param_df$item == it_name | param_df$item == paste0("Item_", i) | param_df$item == i, ]
        } else if (i <= nrow(param_df)) {
          param_df[i, ]
        } else {
          NULL
        }
        
        if (!is.null(p_row) && nrow(p_row) > 0) {
          p_row <- p_row[1, ]
          
          # Discrimination / Slopes (a1, a2, a3...)
          a_cols <- grep("^a[0-9]*$", names(p_row), value = TRUE)
          for (ac in a_cols) {
            target_name <- if (ac == "a") "a1" else ac
            if (target_name %in% sv$name) {
              sv[sv$item == it_name & sv$name == target_name, "value"] <- as.numeric(p_row[[ac]])
            }
          }
          
          # Difficulty (d / b)
          if ("d" %in% names(p_row)) {
            sv[sv$item == it_name & sv$name == "d", "value"] <- as.numeric(p_row[["d"]])
          } else if ("b" %in% names(p_row)) {
            a_val <- if ("a1" %in% names(p_row)) as.numeric(p_row[["a1"]]) else if ("a" %in% names(p_row)) as.numeric(p_row[["a"]]) else 1
            b_val <- as.numeric(p_row[["b"]])
            sv[sv$item == it_name & sv$name == "d", "value"] <- -a_val * b_val
          }
          
          # Thresholds (d1, d2, d3...)
          d_cols <- grep("^d[0-9]+$", names(p_row), value = TRUE)
          for (dc in d_cols) {
            if (dc %in% sv$name) {
              sv[sv$item == it_name & sv$name == dc, "value"] <- as.numeric(p_row[[dc]])
            }
          }
          
          # Guessing (g / c)
          if ("g" %in% names(p_row)) {
            sv[sv$item == it_name & sv$name == "g", "value"] <- as.numeric(p_row[["g"]])
          } else if ("c" %in% names(p_row)) {
            sv[sv$item == it_name & sv$name == "g", "value"] <- as.numeric(p_row[["c"]])
          }
          
          # Upper asymptote (u)
          if ("u" %in% names(p_row)) {
            sv[sv$item == it_name & sv$name == "u", "value"] <- as.numeric(p_row[["u"]])
          }
        }
      }
      
      # Fixed parameters: est = FALSE. Re-fit 1 siklus agar struktur internal
      # (tabdata/Freq) dibangun utk data respons ini (mirt tidak mendukung NCYCLES=0).
      sv$est <- FALSE
      
      mod <- mirt(response_data, model_spec, itemtype = itemtype, pars = sv,
                  TOL = NaN, technical = list(NCYCLES = 1), verbose = FALSE)
      return(mod)
    }
    
    # ------------------------------------------------
    # Sitasi ringkas untuk modal teori halaman Penskoran (pola SEMCompass:
    # sitasi sebaris di dalam teks; daftar referensi lengkap di halaman Referensi)
    # ------------------------------------------------
    theory_citation <- function(text) tags$span(style = "font-size:0.88em; color:var(--text-muted); font-style:italic;", paste0(" (", text, ")"))

    # Pop up Modal Contoh Format Parameter Butir (Mode 2)
    observeEvent(input$btn_contoh_param, {
      
      df_p_dicho <- data.frame(Item = c("Item_1", "Item_2", "Item_3", "Item_4"), a1 = c(1.25, 0.98, 1.45, 0.85), d = c(-0.45, 0.30, -1.20, 0.80), g = c(0.20, 0.15, 0.25, 0.10), u = c(0.95, 0.98, 0.90, 0.99))
      df_p_poly  <- data.frame(Item = c("Q1", "Q2", "Q3", "Q4"), a1 = c(1.15, 0.95, 1.30, 0.88), d1 = c(1.85, 2.10, 1.40, 1.90), d2 = c(0.20, -0.50, -0.10, 0.15), d3 = c(-1.45, -2.10, -1.80, -1.30))
      df_p_mirt  <- data.frame(Item = c("B1", "B2", "B3", "B4"), a1 = c(1.45, 0.00, 0.85, 1.10), a2 = c(0.00, 1.20, 0.90, 0.00), d = c(-0.50, 0.35, -0.10, 0.65))
      
      showModal(modalDialog(
        title = tagList(
          tags$i(class = "fa-solid fa-book-open", style = "margin-right: 8px; color: #f59e0b;"),
          "Panduan Format & Contoh File Parameter Butir (.xlsx)"
        ),
        size = "xl",
        easyClose = TRUE,
        footer = modalButton("Tutup"),
        
        tabsetPanel(
          tabPanel(
            title = "Dikotomus (1PL-4PL)",
            div(style = "padding: 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em;",
                    tags$strong("Format File Parameter Dikotomus (1PL, 2PL, 3PL, 4PL):"), tags$br(),
                    "\u2022 Kolom wajib: ", tags$code("Item"), ", ", tags$code("a1"), " (atau a), dan ", tags$code("d"), " (atau b).", tags$br(),
                    "\u2022 Kolom opsional (3PL/4PL): ", tags$code("g"), " (guessing/c) dan ", tags$code("u"), " (slipping/inattention).", tags$br(),
                    "\u2022 Jika menggunakan parameter lokasi b, nilai intersep d dihitung otomatis: d = -a * b."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Parameter Dikotomus:"),
                render_sample_table(df_p_dicho),
                downloadButton(ns("dl_param_tpl_dicho"), "Download Template Parameter Dikotomus (.xlsx)", class = "btn btn-success btn-sm")
            )
          ),
          
          tabPanel(
            title = "Politomus (GRM/GPCM/PCM)",
            div(style = "padding: 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em;",
                    tags$strong("Format File Parameter Politomus:"), tags$br(),
                    "\u2022 Kolom wajib: ", tags$code("Item"), ", ", tags$code("a1"), " (daya beda), dan kolom threshold ", tags$code("d1, d2, d3, ..."), tags$br(),
                    "\u2022 Jumlah kolom d1, d2, dst disesuaikan dengan (jumlah kategori - 1)."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Parameter Politomus:"),
                render_sample_table(df_p_poly),
                downloadButton(ns("dl_param_tpl_poly"), "Download Template Parameter Politomus (.xlsx)", class = "btn btn-success btn-sm")
            )
          ),
          
          tabPanel(
            title = "Multidimensional MIRT",
            div(style = "padding: 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em;",
                    tags$strong("Format File Parameter Multidimensional MIRT:"), tags$br(),
                    "\u2022 Kolom slope daya beda per faktor: ", tags$code("a1"), " (Faktor 1), ", tags$code("a2"), " (Faktor 2), dst.", tags$br(),
                    "\u2022 Kolom intersep: ", tags$code("d"), "."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Parameter Multidimensional:"),
                render_sample_table(df_p_mirt),
                downloadButton(ns("dl_param_tpl_mirt"), "Download Template Parameter Multidimensional (.xlsx)", class = "btn btn-success btn-sm")
            )
          )
        ),
        tags$p("Struktur parameter mengikuti parameterisasi model IRT pada paket mirt", theory_citation("Chalmers, 2012; Susanto et al., 2023"), ".")
      ))
    })
    
    output$dl_param_tpl_dicho <- downloadHandler(filename = function() "Template_Parameter_Dikotomus.xlsx", content = function(f) writexl::write_xlsx(data.frame(Item=c("Item_1","Item_2","Item_3","Item_4"), a1=c(1.25,0.98,1.45,0.85), d=c(-0.45,0.30,-1.20,0.80), g=c(0.20,0.15,0.25,0.10), u=c(0.95,0.98,0.90,0.99)), f))
    output$dl_param_tpl_poly  <- downloadHandler(filename = function() "Template_Parameter_Politomus.xlsx", content = function(f) writexl::write_xlsx(data.frame(Item=c("Q1","Q2","Q3","Q4"), a1=c(1.15,0.95,1.30,0.88), d1=c(1.85,2.10,1.40,1.90), d2=c(0.20,-0.50,-0.10,0.15), d3=c(-1.45,-2.10,-1.80,-1.30)), f))
    output$dl_param_tpl_mirt  <- downloadHandler(filename = function() "Template_Parameter_Multidimensional.xlsx", content = function(f) writexl::write_xlsx(data.frame(Item=c("B1","B2","B3","B4"), a1=c(1.45,0.00,0.85,1.10), a2=c(0.00,1.20,0.90,0.00), d=c(-0.50,0.35,-0.10,0.65)), f))
    
    # ------------------------------------------------
    # JALANKAN ESTIMASI KEMAMPUAN
    # ------------------------------------------------
    observeEvent(input$btn_estimate, {

      # Sembunyikan hasil lama; hasil baru ditampilkan hanya bila estimasi sukses.
      rv$theta_ready <- FALSE
      rv$konversi_ready <- FALSE
      rv$theta_df <- NULL
      rv$konversi_df <- NULL

      withProgress(message = "Mengestimasi kemampuan...", value = 0.2, {
        
        tryCatch({
          n_dim_active <- 1L
          
          if (input$sumber_param == "internal") {
            # === MODE 1: MODEL INTERNAL ===
            if (is.null(shared$active_model_obj)) {
              stop("Model Aktif belum ditetapkan. Silakan pilih model aktif di halaman Pemilihan Model.")
            }
            
            mod <- shared$active_model_obj
            if (!inherits(mod, c("SingleGroupClass", "MultipleGroupClass", "MergedModelList", "MixtureClass"))) {
              stop("Model aktif bukan objek mirt yang valid. Jalankan ulang estimasi di halaman Evaluasi Model.")
            }
            n_dim_active <- get_model_nfact(mod)
            if (isFALSE(tryCatch(mod@OptimInfo$converged, error = function(e) NA))) {
              showNotification("Model aktif belum konvergen penuh; hasil theta bisa jadi tidak informatif.",
                               type = "warning", duration = 6)
            }
            # Cek kesehatan parameter (a1 harus berhingga dan bervariasi)
            a1_values <- tryCatch({
              cf <- coef(mod, simplify = TRUE)
              it <- cf$items
              if (is.matrix(it) && "a1" %in% colnames(it)) as.numeric(it[, "a1"]) else NULL
            }, error = function(e) NULL)
            if (!is.null(a1_values) && length(a1_values) > 0) {
              a1_finite <- a1_values[is.finite(a1_values)]
              if (length(a1_finite) == 0) {
                stop("Parameter daya beda (a1) semua NA/NaN pada model aktif. Model gagal kalibrasi - ",
                     "theta tidak dapat dihitung. Ulangi Estimasi di halaman Model (coba prior ON atau model lebih sederhana).")
              }
              if (length(unique(round(a1_finite, 4))) <= 1) {
                showNotification(paste0(
                  "Parameter daya beda (a1) tidak bervariasi (semua ",
                  format(a1_finite[1], digits = 3),
                  "). Bila nilainya 0, theta akan jatuh ke 0 untuk semua peserta. ",
                  "Periksa kembali hasil estimasi di halaman Model."),
                  type = "error", duration = 8)
              }
            }
            method <- input$metode_theta
            if (is.null(method) || !nzchar(method)) method <- "EAP"
            
            if (identical(input$internal_data_mode, "kalibrasi") || is.null(input$internal_data_mode)) {
              req(shared$raw_data)
              resp_data <- shared$raw_data
            } else {
              req(input$file_internal_new_resp)
              resp_data <- as.data.frame(readxl::read_excel(input$file_internal_new_resp$datapath))
            }
            scored <- score_theta(resp_data, list(kind = "internal", mod = mod), method)
            theta_result <- scored$scores
            
            theta_df <- as.data.frame(theta_result)
            
            if (ncol(theta_df) == 2) {
              names(theta_df) <- c("Theta", "SE")
            } else if (ncol(theta_df) > 2 && ncol(theta_df) %% 2 == 0) {
              n_dim <- ncol(theta_df) %/% 2
              theta_cols <- paste0("Theta_F", 1:n_dim)
              se_cols <- paste0("SE_F", 1:n_dim)
              names(theta_df) <- c(theta_cols, se_cols)
            }
            
            theta_df$ID <- paste0("P", sprintf("%03d", 1:nrow(theta_df)))
            
            # Profil multidimensi: jangan menjumlahkan theta/dimensi menjadi
            # satu skor total. Kolom yang dipertahankan hanya ID, theta per
            # dimensi, dan SE per dimensi.
            first_cols <- "ID"
            other_cols <- setdiff(names(theta_df), first_cols)
            theta_df <- theta_df[, c(first_cols, other_cols)]
            rv$model_obj <- mod
            
            incProgress(0.5)
            
          } else {
            # === MODE 2: FIXED PARAMETER EKSTERNAL ===
            if (!rv$ext_loaded || is.null(rv$ext_params) || is.null(rv$ext_response)) {
              stop("File parameter atau respons eksternal belum dimuat. Klik tombol 'Muat Parameter Eksternal' terlebih dahulu.")
            }
            
            response <- rv$ext_response
            param_df <- rv$ext_params
            ext_type <- rv$ext_model
            method <- input$metode_theta
            n_dim <- if (ext_type == "mirt" && !is.null(input$ext_ndim)) input$ext_ndim else 1
            n_dim_active <- n_dim
            mirt_type <- if (ext_type == "mirt" && !is.null(input$ext_mirt_type)) input$ext_mirt_type else "exploratory"
            mirt_syntax <- if (ext_type == "mirt" && !is.null(input$ext_mirt_syntax)) input$ext_mirt_syntax else ""
            
            # Skor dengan parameter fixed lewat jalur terpusat yang sama
            scored <- score_theta(response,
                                  list(kind = "external", param_df = param_df,
                                       model_type = ext_type, n_dim = n_dim,
                                       mirt_type = mirt_type, mirt_syntax = mirt_syntax),
                                  method)
            mod_ext <- scored$model
            theta_result <- scored$scores
            
            theta_df <- as.data.frame(theta_result)
            
            if (ncol(theta_df) == 2) {
              names(theta_df) <- c("Theta", "SE")
            } else if (ncol(theta_df) > 2 && ncol(theta_df) %% 2 == 0) {
              n_d <- ncol(theta_df) %/% 2
              theta_cols <- paste0("Theta_F", 1:n_d)
              se_cols <- paste0("SE_F", 1:n_d)
              names(theta_df) <- c(theta_cols, se_cols)
            }
            
            theta_df$ID <- paste0("P", sprintf("%03d", 1:nrow(theta_df)))
            
            first_cols <- "ID"
            other_cols <- setdiff(names(theta_df), first_cols)
            theta_df <- theta_df[, c(first_cols, other_cols)]
            
            rv$model_obj <- mod_ext
            shared$skor_model_obj <- mod_ext
            incProgress(0.5)
          }
          
          # Bulatkan nilai numerik
          num_cols <- sapply(theta_df, is.numeric)
          theta_df[num_cols] <- lapply(theta_df[num_cols], function(x) round(x, 4))
          
          rv$theta_df <- theta_df
          rv$theta_ready <- TRUE
          rv$konversi_ready <- FALSE

          # Rentang acuan transformasi:
          # - MIRT (>= 2 dimensi): skala linear acuan [-3, 3] diterapkan
          #   terpisah pada tiap dimensi, sesuai praktik pelaporan profil.
          # - Unidimensi: tetap memakai rentang observasi dengan padding.
          if (n_dim_active >= 2L) {
            updateNumericInput(session, "theta_min", value = -3)
            updateNumericInput(session, "theta_max", value = 3)
          } else {
            theta_cols_init <- grep("^Theta", names(theta_df), value = TRUE)
            if (length(theta_cols_init) > 0) {
              all_theta <- as.numeric(unlist(theta_df[, theta_cols_init, drop = FALSE], use.names = FALSE))
              all_theta <- all_theta[is.finite(all_theta)]
              if (length(all_theta) > 0) {
                lo <- min(all_theta); hi <- max(all_theta)
                span <- max(hi - lo, 1)
                lo_r <- floor((lo - 0.05 * span) * 2) / 2
                hi_r <- ceiling((hi + 0.05 * span) * 2) / 2
                updateNumericInput(session, "theta_min", value = lo_r)
                updateNumericInput(session, "theta_max", value = hi_r)
              }
            }
          }
          
          shared$theta_estimates <- theta_df
          incProgress(0.3)

          # Wright map: sebaran peserta vs letak butir, satu sumbu logit.
          # Disimpan ke shared agar laporan PDF/HTML bisa memuat gambarnya.
          mod_wm <- rv$model_obj %||% shared$active_model_obj
          shared$wright_map_plot <- tryCatch(
            build_wright_map_gg(mod_wm, theta_df, n_dim_active),
            error = function(e) NULL)

          tryCatch({
            ws_autosave(shared, "skor")
            shared$sesi_autosave_tick <- Sys.time()
          }, error = function(e) NULL)

          # Diagnosa dini: apakah theta benar-benar bervariasi? (per dimensi)
          theta_diag_cols <- grep("^Theta", names(theta_df), value = TRUE)
          if (length(theta_diag_cols) > 0) {
            cfg_diag <- interp_cfg(shared)
            batas_sd <- th_val(cfg_diag, "sd_konstan")
            diag_sd <- vapply(theta_diag_cols, function(tc) {
              v <- suppressWarnings(as.numeric(theta_df[[tc]]))
              v <- v[is.finite(v)]
              if (length(v) < 2L) NA_real_ else stats::sd(v)
            }, numeric(1))
            if (all(!is.finite(diag_sd))) {
              showNotification("Semua theta NA. Periksa apakah respons peserta identik atau data hanya punya satu butir.",
                               type = "warning", duration = 8)
            } else {
              statis <- which(is.finite(diag_sd) & diag_sd < batas_sd)
              if (length(statis) == length(theta_diag_cols)) {
                showNotification(paste0(
                  "Theta hampir konstan (SD = ", format(diag_sd[1], digits = 3),
                  " untuk semua dimensi). Kemungkinan model tidak konvergen, hanya sedikit butir, atau seluruh respons peserta identik."),
                  type = "warning", duration = 8)
              } else if (length(statis) > 0) {
                showNotification(paste0(
                  "Theta pada dimensi ", paste(statis, collapse = ", "), " hampir konstan (SD < ",
                  format(batas_sd, digits = 3), "); dimensi tersebut tidak membedakan peserta."),
                  type = "warning", duration = 6)
              } else {
                showNotification("Estimasi kemampuan selesai!", type = "message", duration = 3)
              }
            }
          } else {
            showNotification("Estimasi kemampuan selesai!", type = "message", duration = 3)
          }
        }, error = function(e) {
          showNotification(paste0("Error Estimasi Skor: ", e$message), type = "error", duration = 5)
        })
      })
    })
    
    # ------------------------------------------------
    # WRIGHT MAP: sebaran peserta (theta) vs letak butir (b)
    # dalam satu sumbu logit. Unidimensi = satu panel;
    # multidimensi = facet per dimensi (butir ditempatkan
    # pada dimensi dominannya, b = -d/a dimensi itu).
    # ------------------------------------------------
    build_wright_map_gg <- function(mod_obj, theta_df, nf, l = "id") {
      req(mod_obj, theta_df)
      cf <- tryCatch(coef(mod_obj, simplify = TRUE)$items, error = function(e) NULL)
      if (is.null(cf) || !is.matrix(cf)) return(NULL)
      a_cols <- grep("^a[0-9]+$", colnames(cf), value = TRUE)
      d_cols <- grep("^d", colnames(cf), value = TRUE)
      if (length(a_cols) == 0L || length(d_cols) == 0L) return(NULL)
      am <- suppressWarnings(matrix(as.numeric(cf[, a_cols, drop = FALSE]),
                                    ncol = length(a_cols)))
      d1 <- suppressWarnings(as.numeric(cf[, d_cols[1]]))
      ok <- is.finite(d1) & rowSums(is.finite(am)) > 0
      if (!any(ok)) return(NULL)
      am <- am[ok, , drop = FALSE]; d1 <- d1[ok]
      item_names <- rownames(cf)[ok]
      dom <- max.col(abs(am), ties.method = "first")
      b_loc <- -d1 / am[cbind(seq_len(nrow(am)), dom)]
      dim_items <- paste0("F", dom)

      th_cols <- grep("^Theta", names(theta_df), value = TRUE)
      if (length(th_cols) == 0L) return(NULL)
      df_p <- do.call(rbind, lapply(seq_along(th_cols), function(j) {
        v <- suppressWarnings(as.numeric(theta_df[[th_cols[j]]]))
        v <- v[is.finite(v)]
        data.frame(Dimensi = paste0("F", j), Theta = v, stringsAsFactors = FALSE)
      }))
      df_i <- data.frame(Dimensi = dim_items, b = b_loc, Item = item_names,
                         stringsAsFactors = FALSE)
      df_p$Dimensi <- factor(df_p$Dimensi, levels = paste0("F", seq_len(max(1L, nf))))
      df_i$Dimensi <- factor(df_i$Dimensi, levels = levels(df_p$Dimensi))
      df_p$Row <- "Peserta"; df_i$Row <- "Butir"

      ggplot() +
        geom_histogram(data = df_p, aes(x = Theta),
                       bins = 30, fill = "#93c5fd", color = "#3b82f6",
                       alpha = 0.85) +
        geom_point(data = df_i, aes(x = b, y = 0.92), shape = 4,
                   size = 2.4, stroke = 0.9, color = "#7c3aed") +
        geom_text(data = df_i, aes(x = b, y = 0.18, label = Item),
                  angle = 90, size = 2.5, hjust = 0, color = "#374151") +
        facet_grid(Row ~ Dimensi, scales = "free_x",
                   labeller = labeller(Row = c(
                     Peserta = tr_text("Peserta", l),
                     Butir = tr_text("Butir", l)))) +
        labs(title = tr_text("Wright Map: Sebaran Peserta dan Letak Butir", l),
             x = expression(theta), y = NULL) +
        theme_minimal(base_size = 12) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5, color = "#2C3E50"),
              strip.text = element_text(face = "bold"),
              panel.grid.minor = element_blank(),
              axis.text.y = element_blank(), axis.ticks.y = element_blank())
    }

    output$plot_wright <- renderPlot({
      req(rv$theta_df)
      mod_wm <- rv$model_obj %||% shared$active_model_obj
      req(mod_wm)
      p <- tryCatch(
        build_wright_map_gg(mod_wm, rv$theta_df,
                            max(1L, get_model_nfact(mod_wm)),
                            lang_now(shared)),
        error = function(e) NULL)
      req(!is.null(p))
      p
    })

    output$ui_wright_interp <- renderUI({
      req(rv$theta_df)
      mod_wm <- rv$model_obj %||% shared$active_model_obj
      req(mod_wm)
      locs <- tryCatch(wright_item_locations(mod_wm), error = function(e) NULL)
      if (is.null(locs)) return(NULL)
      th_cols <- grep("^Theta", names(rv$theta_df), value = TRUE)
      if (!length(th_cols)) return(NULL)
      th_by_dim <- lapply(th_cols, function(tc) suppressWarnings(as.numeric(rv$theta_df[[tc]])))
      txt <- interp_wright_text(th_by_dim, locs, interp_cfg(shared), lang_now(shared))
      if (!length(txt)) return(NULL)
      div(style = "margin-top:8px; font-size:0.88em; line-height:1.6;",
          lapply(txt, function(s) tags$p(style = "margin-bottom:6px;", s)))
    })

    # ------------------------------------------------
    # Ekspor Laporan Skor (PDF, mesin grid). Mesin laporan
    # diregistrasi modul Hasil ke shared; scope "skor"
    # menaruh skor + Wright map di atas bagian Hasil
    # yang ada pada sesi ini.
    # ------------------------------------------------
    output$dl_laporan_pdf <- downloadHandler(
      filename = function() paste0("IRTcompass_Laporan_Skor_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
      content = function(file) {
        req(is.function(shared$laporan_pdf))
        shared$laporan_pdf("skor", file)
      },
      contentType = "application/pdf"
    )

    # ------------------------------------------------
    # BLOK 4: Ringkasan
    # ------------------------------------------------
    output$ui_ringkasan <- renderUI({
      req(rv$theta_df)
      df <- rv$theta_df
      theta_cols <- grep("^Theta", names(df), value = TRUE)
      if (length(theta_cols) == 0L) return(NULL)

      se_for <- function(tc) {
        cand <- if (identical(tc, "Theta")) "SE" else sub("^Theta", "SE", tc)
        if (cand %in% names(df)) suppressWarnings(as.numeric(df[[cand]])) else NULL
      }

      rows <- lapply(theta_cols, function(tc) {
        v  <- suppressWarnings(as.numeric(df[[tc]]))
        se <- se_for(tc)
        data.frame(
          Dimensi = if (identical(tc, "Theta")) "Theta" else sub("^Theta_", "", tc),
          n = sum(is.finite(v)),
          Mean = mean(v, na.rm = TRUE),
          SD = stats::sd(v, na.rm = TRUE),
          Min = min(v, na.rm = TRUE),
          Median = stats::median(v, na.rm = TRUE),
          Max = max(v, na.rm = TRUE),
          Mean_SE = if (!is.null(se)) mean(se, na.rm = TRUE) else NA_real_,
          stringsAsFactors = FALSE
        )
      })
      sum_df <- do.call(rbind, rows)
      fmt <- function(x, d = 3) {
        ifelse(is.finite(x), formatC(x, format = "f", digits = d), "-")
      }
      sd_by_dim <- stats::setNames(sum_df$SD, sum_df$Dimensi)
      bad_dim <- names(sd_by_dim)[!is.finite(sd_by_dim) | sd_by_dim < 0.05]

      mod <- shared$active_model_obj
      mod_class <- if (!is.null(mod)) paste(class(mod), collapse = ",") else "-"
      mod_conv <- tryCatch(as.character(mod@OptimInfo$converged), error = function(e) "-")

      diag_parts <- if (length(bad_dim) > 0L) {
        div(
          class = "alert alert-warning",
          style = "margin-top:12px; font-size:0.88em; line-height:1.7;",
          tags$strong(tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right:6px;"),
                      "Diagnostik: theta tidak bervariasi pada dimensi: ",
                      paste(bad_dim, collapse = ", ")),
          tags$br(),
          "Peserta mendapat theta yang sama (atau hampir sama) pada dimensi tersebut. ",
          "Periksa model, jumlah butir per dimensi, dan pola respons. Detail model aktif:", tags$br(),
          tags$ul(
            tags$li("Kelas model: ", tags$code(mod_class)),
            tags$li("Konvergen: ", tags$code(mod_conv)),
            tags$li("SD per dimensi: ", tags$code(paste(paste0(names(sd_by_dim), "=", fmt(sd_by_dim, 3)), collapse = "; ")))
          ),
          "Kemungkinan penyebab & solusi:", tags$br(),
          tags$ol(
            tags$li(tags$strong("Butir terlalu sedikit"), " per dimensi: informasi tidak cukup untuk membedakan peserta."),
            tags$li(tags$strong("Respons peserta identik"), " (semua benar / semua salah / pola sama): tidak ada variasi untuk diestimasi."),
            tags$li(tags$strong("Model tidak konvergen"), ": kembali ke halaman Evaluasi Model, jalankan ulang Estimasi ",
                    "dengan prior ON atau model yang lebih sederhana."),
            tags$li(tags$strong("Mode Peserta Baru"), ": pastikan berkas respons baru memiliki kolom dan urutan yang sama persis ",
                    "dengan data kalibrasi.")
          )
        )
      } else NULL

      tagList(
        layout_columns(
          col_widths = c(6, 6),
          div(class = "value-box", div(class = "value", nrow(df)), div(class = "label", "Jumlah Peserta")),
          div(class = "value-box", div(class = "value", length(theta_cols)), div(class = "label", "Jumlah Dimensi"))
        ),
        div(style = "overflow-x:auto; margin-top:12px;",
            tags$table(
              class = "table table-sm table-striped",
              style = "font-size:0.84em;",
              tags$thead(tags$tr(
                tags$th("Dimensi"), tags$th("n"), tags$th("Mean \U000003B8"), tags$th("SD \U000003B8"),
                tags$th("Min \U000003B8"), tags$th("Median \U000003B8"), tags$th("Max \U000003B8"),
                tags$th("Mean SE")
              )),
              tags$tbody(lapply(seq_len(nrow(sum_df)), function(i) {
                r <- sum_df[i, ]
                tags$tr(
                  tags$td(tags$strong(r$Dimensi)),
                  tags$td(as.character(r$n)),
                  tags$td(fmt(r$Mean)), tags$td(fmt(r$SD)),
                  tags$td(fmt(r$Min)), tags$td(fmt(r$Median)), tags$td(fmt(r$Max)),
                  tags$td(fmt(r$Mean_SE))
                )
              }))
            )
        ),
        div(style = "font-size:0.84em; color:var(--text-muted); margin-top:8px; line-height:1.5;",
            "Profil dibaca per dimensi: setiap dimensi memiliki theta dan SE sendiri. ",
            "Tidak ada penjumlahan theta antar dimensi menjadi skor total."),
        diag_parts
      )
    })
    
    # ------------------------------------------------
    # BLOK 5: Tabel estimasi
    # ------------------------------------------------
    output$tbl_theta <- renderDT({
      req(rv$theta_df)
      datatable(
        rv$theta_df,
        options = list(pageLength = 15, scrollX = TRUE, dom = "frtip",
                       language = list(search = "Cari Peserta:", info = "Menampilkan _START_ - _END_ dari _TOTAL_ peserta")),
        rownames = FALSE, class = "display compact stripe hover", style = "bootstrap5", filter = "top"
      )
    })
    
    output$dl_theta <- downloadHandler(
      filename = function() paste0("IRTcompass_Theta_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$theta_df)
        writexl::write_xlsx(rv$theta_df, file)
      }
    )
    
    # ------------------------------------------------
    # BLOK 6: Distribusi theta
    # ------------------------------------------------
    output$plot_theta_dist <- renderPlot({
      req(rv$theta_df)
      theta_cols <- grep("^Theta", names(rv$theta_df), value = TRUE)
      req(length(theta_cols) > 0)
      df_long <- tidyr::pivot_longer(
        rv$theta_df[, theta_cols, drop = FALSE],
        cols = dplyr::all_of(theta_cols),
        names_to = "Dimensi", values_to = "Theta"
      )
      dim_label <- function(x) ifelse(x == "Theta", "Theta", sub("^Theta_", "", x))
      df_long$Dimensi <- dim_label(df_long$Dimensi)
      df_long$Dimensi <- factor(df_long$Dimensi, levels = dim_label(theta_cols))
      means <- stats::aggregate(Theta ~ Dimensi, data = df_long,
                                FUN = function(x) mean(x, na.rm = TRUE))

      ggplot(df_long, aes(x = Theta)) +
        geom_histogram(aes(y = after_stat(density)), bins = 30,
                       fill = "#3498DB", alpha = 0.7, color = "white") +
        geom_density(color = "#2C3E50", linewidth = 1.1) +
        geom_vline(data = means, aes(xintercept = Theta), inherit.aes = FALSE,
                   color = "#E74C3C", linewidth = 1, linetype = "dashed") +
        facet_wrap(~ Dimensi, scales = "free_y", ncol = min(2L, length(theta_cols))) +
        labs(title = "Distribusi Kemampuan per Dimensi (Profil \U000003B8)",
             x = expression(theta), y = "Density") +
        theme_minimal(base_size = 13) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5, color = "#2C3E50"),
              panel.grid.minor = element_blank(),
              strip.text = element_text(face = "bold"))
    })
    
    # ------------------------------------------------
    # BLOK 7: Konversi skor
    # ------------------------------------------------
    observeEvent(input$btn_konversi, {
      req(rv$theta_df)
      
      if (is.null(input$skor_min) || is.null(input$skor_max) || input$skor_min >= input$skor_max) {
        showNotification("Skor minimum harus lebih kecil dari skor maksimum.", type = "error", duration = 4)
        return()
      }
      t_min_in <- input$theta_min
      t_max_in <- input$theta_max
      t_min <- if (is.null(t_min_in) || is.na(t_min_in)) NULL else as.numeric(t_min_in)
      t_max <- if (is.null(t_max_in) || is.na(t_max_in)) NULL else as.numeric(t_max_in)
      if (!is.null(t_min) && !is.null(t_max) && t_min >= t_max) {
        showNotification("Theta minimum harus lebih kecil dari theta maksimum.", type = "error", duration = 4)
        return()
      }
      
      theta_cols <- grep("^Theta", names(rv$theta_df), value = TRUE)
      theta_data <- rv$theta_df[, theta_cols, drop = FALSE]
      se_cols <- sub("^Theta", "SE", theta_cols)
      se_cols <- se_cols[se_cols %in% names(rv$theta_df)]
      se_data <- if (length(se_cols) > 0L) rv$theta_df[, se_cols, drop = FALSE] else NULL

      # Konversi linear per dimensi: setiap kolom theta ditransformasi
      # terpisah memakai domain yang sama (default MIRT: [-3, 3]).
      converted <- convert_theta_to_score(theta_data, input$skor_min, input$skor_max,
                                          theta_min = t_min, theta_max = t_max)
      if (!is.data.frame(converted)) converted <- as.data.frame(converted)
      score_names <- ifelse(theta_cols == "Theta", "Skor",
                            sub("^Theta_", "Skor_", theta_cols))
      names(converted) <- score_names

      konversi_df <- cbind(ID = rv$theta_df$ID, theta_data, se_data, converted)
      
      rv$konversi_df <- konversi_df
      rv$konversi_ready <- TRUE
      shared$score_conversion <- konversi_df
      
      showNotification(paste0("Skor berhasil dikonversi ke rentang ", input$skor_min, " - ", input$skor_max), type = "message", duration = 3)
    })
    
    observeEvent(input$btn_simpan_formula, {
      showNotification(paste0("Formula konversi (", input$skor_min, " - ", input$skor_max, ") disimpan."), type = "message", duration = 3)
    })
    
    output$tbl_konversi <- renderDT({
      req(rv$konversi_df)
      datatable(
        rv$konversi_df,
        options = list(pageLength = 15, scrollX = TRUE, dom = "frtip",
                       language = list(search = "Cari Peserta:", info = "Menampilkan _START_ - _END_ dari _TOTAL_ peserta")),
        rownames = FALSE, class = "display compact stripe hover", style = "bootstrap5", filter = "top"
      )
    })
    
    output$dl_konversi <- downloadHandler(
      filename = function() paste0("IRTcompass_Konversi_", input$skor_min, "_", input$skor_max, "_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$konversi_df)
        writexl::write_xlsx(rv$konversi_df, file)
      }
    )
    
    output$plot_konversi <- renderPlot({
      req(rv$konversi_df)
      theta_cols <- grep("^Theta", names(rv$konversi_df), value = TRUE)
      score_cols <- grep("^Skor", names(rv$konversi_df), value = TRUE)
      k <- min(length(theta_cols), length(score_cols))
      req(k > 0)
      df_long <- do.call(rbind, lapply(seq_len(k), function(i) {
        data.frame(
          Dimensi = if (identical(theta_cols[i], "Theta")) "Theta" else sub("^Theta_", "", theta_cols[i]),
          Theta = suppressWarnings(as.numeric(rv$konversi_df[[theta_cols[i]]])),
          Skor = suppressWarnings(as.numeric(rv$konversi_df[[score_cols[i]]])),
          stringsAsFactors = FALSE
        )
      }))

      ggplot(df_long, aes(x = Theta, y = Skor)) +
        geom_point(color = "#3498DB", alpha = 0.6, size = 2) +
        geom_smooth(method = "lm", formula = y ~ x, color = "#E74C3C",
                    se = FALSE, linewidth = 1) +
        facet_wrap(~ Dimensi, scales = "free_y", ncol = min(2L, k)) +
        labs(title = paste0("Hubungan \U000003B8 dan Skor Konversi per Dimensi (",
                            input$skor_min, " - ", input$skor_max, ")"),
             x = expression(theta), y = "Skor Konversi") +
        theme_minimal(base_size = 13) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5, color = "#2C3E50"),
              panel.grid.minor = element_blank(),
              strip.text = element_text(face = "bold"))
    })
    
    # ------------------------------------------------
    # BLOK 8: Interpretasi
    # ------------------------------------------------
    output$ui_interpretasi <- renderUI({
      req(rv$theta_df)
      cfg <- interp_cfg(shared)
      l   <- lang_now(shared)
      tr  <- function(x) tr_text(x, l)
      fmtl_s <- function(x, d = 2) {
        s <- formatC(as.numeric(x), format = "f", digits = d)
        if (identical(l, "en")) s else gsub(".", ",", s, fixed = TRUE)
      }
      tk  <- ik_terms(interp_konteks(shared))

      method <- input$metode_theta
      if (is.null(method) || !nzchar(method)) method <- "EAP"

      theta_cols <- grep("^Theta", names(rv$theta_df), value = TRUE)
      req(length(theta_cols) > 0)
      skor_status <- local({
        sds <- vapply(theta_cols, function(tc)
          suppressWarnings(stats::sd(as.numeric(rv$theta_df[[tc]]))), numeric(1))
        if (!any(is.finite(sds))) "belum_diuji"
        else if (all(is.finite(sds) & sds >= th_val(cfg, "sd_konstan"))) "baik"
        else "perhatian"
      })

      # Mode AI: teks interpretasi AI menggantikan narasi rule-based
      ai_txt <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$skor %||% NULL else NULL
      # Tombol interpretasi AI & chat hanya tampil saat Mode AI ON.
      toolbar <- if (isTRUE(shared$ai_mode)) div(
        style = "display:flex; justify-content:flex-end; gap:8px; margin-top:10px;",
        actionButton(ns("btn_ai_interp"),
                     tagList(tags$i(class = "fa-solid fa-robot", style = "margin-right:5px;"),
                             tr("Interpretasi AI")),
                     class = "btn btn-outline-primary btn-sm"),
        actionButton(ns("ai_chat_open"),
                     tagList(tags$i(class = "fa-solid fa-comments", style = "margin-right:5px;"),
                             tr("Chat")),
                     class = "btn btn-outline-secondary btn-sm")) else NULL

      if (!is.null(ai_txt) && nzchar(ai_txt)) {
        return(div(
          class = "alert alert-info", style = "padding: 20px;",
          tags$strong(tags$i(class = "fa fa-robot", style = "margin-right: 8px;"), "Interpretasi Otomatis (AI)",
                      span(style = "font-weight:400; font-size:0.75em; color:var(--text-muted); margin-left:8px;",
                           paste0("model: ", shared$ai_cfg$model %||% "-"))),
          " ", vonis_badge(skor_status, l),
          tags$br(), tags$br(),
          div(style = "font-size:0.95em; white-space:pre-wrap;", ai_txt),
          toolbar
        ))
      }

      se_of <- function(tc) {
        cand <- if (identical(tc, "Theta")) "SE" else sub("^Theta", "SE", tc)
        if (cand %in% names(rv$theta_df)) suppressWarnings(as.numeric(rv$theta_df[[cand]])) else NULL
      }
      
      paragraf_dim <- lapply(seq_along(theta_cols), function(i) {
        tc <- theta_cols[i]
        v  <- suppressWarnings(as.numeric(rv$theta_df[[tc]]))
        lab <- if (length(theta_cols) == 1L) tr(tk$theta)
                else paste0(tr("Dimensi"), " ",
                            if (identical(tc, "Theta")) "Theta" else sub("^Theta_", "", tc))
        if (!any(is.finite(v)))
          return(div(style = "margin-bottom:10px;",
                     tags$strong(lab), " ", tr("tidak menghasilkan estimasi theta yang sah.")))
        kalimat <- interp_theta_sebaran_text(v, cfg, l, tk, method)
        se <- se_of(tc)
        contoh <- if (!is.null(se)) {
          idx <- which.max(se)
          if (length(idx) == 1L && is.finite(se[idx]) && is.finite(v[idx])) {
            div(style = "margin-top:6px; padding:8px 10px; background:var(--bg-panel); border:1px solid var(--border-light); border-radius:var(--radius);",
                tags$strong(paste0(tr("Contoh individu dengan galat pengukuran terbesar"), " (", tr("baris"), " ", idx, "): ")),
                lapply(interp_individu_text(v[idx], se[idx], NA_real_, NA_real_, l),
                       function(s) tags$p(style = "margin-bottom:2px; font-size:0.9em;", s)))
          }
        } else {
          div(style = "margin-top:6px; font-size:0.86em; color:var(--text-muted);",
              tr("Standar error tidak tersedia pada metode estimasi ini; interval kredibel dan uji beda individu tidak dapat dibentuk."))
        }
        div(style = "margin-bottom:10px;",
            tags$strong(lab),
            lapply(kalimat, function(s) tags$p(style = "margin-bottom:3px; font-size:0.92em;", s)),
            contoh)
      })
      
      tagList(
        div(
          class = "alert alert-info", style = "padding: 20px;",
          tags$strong("Interpretasi Otomatis"), " ", vonis_badge(skor_status, l),
          tags$br(), tags$br(),
          p(style = "font-size:0.9em;", tr("Estimasi theta dibaca secara terpisah untuk setiap dimensi dan tidak digabung antar dimensi; penggabungan kolom theta dari dimensi yang berbeda akan menghasilkan sebaran campuran yang tidak bermakna.")),
          div(paragraf_dim),
          p(style = "font-size:0.9em; color:var(--text-secondary);",
            tr("Lebar rentang estimasi tidak digunakan sebagai vonis atas mutu instrumen karena rentang dapat menyempit sebagai konsekuensi sifat estimator, bukan sebagai cerminan sempitnya konstruk. Presisi dibaca melalui pita fungsi informasi/SEM dan reliabilitas marjinal.")),
          if (rv$konversi_ready) {
            s_cols <- grep("^Skor", names(rv$konversi_df), value = TRUE)
            tagList(
              tags$hr(),
              p(tr("Konversi diterapkan secara terpisah untuk setiap dimensi dan tidak menghasilkan penjumlahan menjadi skor total."),
                " ", tr("Rentang skor yang digunakan adalah"), ": ", tags$strong(paste0(input$skor_min, " - ", input$skor_max)), "."),
              tags$ul(lapply(s_cols, function(sc) {
                v <- suppressWarnings(as.numeric(rv$konversi_df[[sc]]))
                tags$li(tags$strong(sc), paste0(": ", tr("minimum"), " ", fmtl_s(min(v, na.rm = TRUE), 2), ", ",
                        tr("rata-rata"), " ", fmtl_s(mean(v, na.rm = TRUE), 2), ", ", tr("dan"), " ",
                        tr("maksimum"), " ", fmtl_s(max(v, na.rm = TRUE), 2), "."))
              }))
            )
          },
          tags$hr(),
          div(style = "font-size:0.88em;",
              tags$strong(tr("Metode estimasi yang dipakai"), ": "),
              interp_metode_theta_text(method, l)),
          tags$hr(),
          tags$em(style = "font-size: 0.9em; color: #0c5460;", "Interpretasi ini disusun secara otomatis berdasarkan distribusi estimasi kemampuan yang diperoleh."),
          toolbar
        )
      )
    })

    # ------------------------------------------------
    # Mode AI: interpretasi + chat (bagian Skor)
    # ------------------------------------------------
    observeEvent(input$btn_ai_interp, {
      l <- lang_now(shared)
      if (!ai_cfg_ok(shared)) {
        showNotification(tr_text("Mode AI belum aktif / pengaturan belum lengkap. Buka Pengaturan AI (ikon robot di sidebar).", l),
                         type = "warning", duration = 7)
        return()
      }
      ctx <- tryCatch(ai_context_skor(shared), error = function(e) "")
      prompt <- paste0(
        "KONTEKS HASIL:\n", ctx, "\n\n",
        "TUGAS: Tulis interpretasi hasil penskoran IRT dalam ",
        if (identical(l, "en")) "English" else "Bahasa Indonesia",
        ": paragraf mengalir yang mencakup sebaran theta per dimensi (profil, bukan skor total), ",
        "makna presisi/galat estimasi bagi keputusan individu, dan cara membaca konversi 0-100 bila tersedia. ",
        "Gunakan hanya angka pada konteks. Susun sebagai paragraf mengalir berurutan: ringkasan vonis, bukti numerik terpenting, lalu implikasi dan keterbatasan; tanpa judul atau label bagian.")
      withProgress(message = tr_text("AI menyusun interpretasi\u2026", l), value = 0.4, {
        r <- tryCatch(ai_ask(shared, prompt, ctx, lang = l), error = function(e)
          list(ok = FALSE, message = conditionMessage(e)))
      })
      if (isTRUE(r$ok) && !is.null(r$note)) {
        showNotification(paste0(ai_msg(l, "Jawaban AI ditolak untuk laporan: ",
                                       "AI answer rejected for the report: "),
                                r$note, " ", tr_text("Minta interpretasi baru.", l)),
                         type = "error", duration = 8)
      } else if (isTRUE(r$ok)) {
        shared$ai_interpretasi$skor <- r$text
        showNotification(tr_text("Interpretasi AI selesai dan dipakai untuk laporan bagian ini.", l),
                         type = "message", duration = 6)
      } else {
        showNotification(r$message, type = "error", duration = 8)
      }
    })

    ai_chat_server(input, output, session, shared, key = "skor",
                   key_label = "Penskoran",
                   context_fn = function() tryCatch(ai_context_skor(shared), error = function(e) ""),
                   chips = c("Apa makna rentang theta untuk keputusan individu?",
                             "Ringkas hasil dalam 3 kalimat",
                             "Bagaimana membaca konversi 0-100?"),
                   l_fn = function() lang_now(shared))
    
    # ------------------------------------------------
    # Download Utama
    # ------------------------------------------------
    output$dl_theta_xl <- downloadHandler(
      filename = function() paste0("IRTcompass_Penskoran_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$theta_df)
        sheets <- list("Estimasi Kemampuan" = rv$theta_df)
        if (rv$konversi_ready) sheets[["Konversi Skor"]] <- rv$konversi_df
        writexl::write_xlsx(sheets, file)
      }
    )
    
    # ------------------------------------------------
    # Bantuan: Sumber Parameter Butir
    # ------------------------------------------------
    observeEvent(input$help_sumber_param, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Sumber Parameter Butir"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p("Bagian ini menentukan dari mana parameter butir (a, b/d, g, u, threshold) yang dipakai untuk mengestimasi kemampuan peserta berasal", theory_citation("Lord & Novick, 1968; Chalmers, 2012"), "."),
        tags$p("Pilih salah satu mode sebelum melanjutkan ke metode estimasi."),

        tags$h6(tags$strong("1. Model Internal (Hasil Kalibrasi)")),
        tags$ul(
          tags$li("Parameter diambil dari model aktif yang sudah dikalibrasi pada halaman ",
                  tags$strong("Evaluasi Model"), "."),
          tags$li("Gunakan bila data peserta yang diskor ", tags$strong("sama"), " dengan data kalibrasi, atau bila respons baru berasal dari instrumen yang setara."),
          tags$li("Sub-pilihan ", tags$strong("Data Peserta"), ":"),
          tags$ul(
            tags$li(tags$strong("Data Kalibrasi (Saat Ini)"), " \u2014 skor peserta pada dataset yang digunakan di Evaluasi Model."),
            tags$li(tags$strong("Peserta Baru (.xlsx)"), " \u2014 unggah berkas respons baru. Kolom dan urutannya ",
                    tags$strong("harus sama persis"), " dengan data kalibrasi; bila ada butir yang berbeda, hasil tidak valid.")
          ),
          tags$li("Model, prior, itemtype, dan konfigurasi lain otomatis mengikuti model aktif; tidak perlu diisi ulang.")
        ),

        tags$h6(tags$strong("2. Parameter Eksternal (Upload File)")),
        tags$ul(
          tags$li("Parameter diambil dari berkas ", tags$code(".xlsx"), " yang kamu unggah \u2014 untuk penskoran dengan parameter yang sudah ditetapkan sebelumnya ",
                  "(fixed parameter scoring)."),
          tags$li("Perlu dua berkas: (1) ", tags$strong("File Parameter"), " butir dan (2) ", tags$strong("File Respons"), " peserta."),
          tags$li("Gunakan tombol ", tags$strong("Contoh Format & Template"), " untuk mengunduh contoh struktur file beserta template kosong."),
          tags$li("Pilih ", tags$strong("Model IRT Parameter"), " sesuai model yang menghasilkan file parameter (Rasch, 2PL, 3PL, 4PL, GRM, GPCM, PCM, atau MIRT)."),
          tags$li("Untuk MIRT, tentukan pendekatan: ", tags$strong("Exploratory"), " cukup isi jumlah dimensi; ",
                  tags$strong("Confirmatory"), " perlu syntax faktor (bisa dibuat otomatis dari nama kolom)."),
          tags$li("Klik ", tags$strong("Muat Parameter Eksternal"), " untuk memvalidasi berkas sebelum estimasi dijalankan.")
        ),

        tags$h6(tags$strong("Alur singkat")),
        tags$ul(
          tags$li("Pilih mode sumber parameter \u2192 isi kolom/file yang diminta."),
          tags$li("Lanjut ke bagian ", tags$strong("METODE ESTIMASI KEMAMPUAN"), " dan pilih estimasi (EAP direkomendasikan)."),
          tags$li("Tekan ", tags$strong("Jalankan Estimasi"), " untuk memperoleh theta peserta."),
          tags$li("Bila perlu, gunakan ", tags$strong("TRANSFORMASI SKOR IRT"), " untuk memetakan theta ke skala pelaporan.")
        ),

        tags$div(class = "alert alert-info", style = "margin-top:8px; margin-bottom:0;",
                 tags$strong("Catatan: "), "Estimasi kemampuan tidak melakukan kalibrasi ulang. Bila respons peserta berasal dari populasi yang sangat berbeda ",
                 "atau ada perubahan instrumen, sebaiknya kalibrasi ulang dilakukan di halaman Evaluasi Model.")
      ))
    })

    # ------------------------------------------------
    # Bantuan: Metode Estimasi Kemampuan
    # ------------------------------------------------
    observeEvent(input$help_metode_theta, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Metode Estimasi Kemampuan (theta)"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p("Metode estimasi kemampuan menentukan cara sistem menghitung posisi setiap peserta pada skala latent (theta) ",
               "berdasarkan responsnya dan parameter butir. Semua metode membaca masukan yang sama ",
               "(parameter butir + matriks respons) tetapi berbeda dalam perlakuan prior dan pola respons ekstrem", theory_citation("Lord & Novick, 1968; Warm, 1978, 1989; Bock & Aitkin, 1981; Fox, 2010; Chalmers, 2012"), "."),

        tags$h6(tags$strong("1. Maximum Likelihood (ML)")),
        tags$ul(
          tags$li("Memaksimalkan fungsi likelihood L(theta | respons). Tidak memakai prior."),
          tags$li(tags$strong("Kapan digunakan: "), "estimasi individual untuk peserta dengan pola respons wajar; analisis penelitian yang ingin menghindari asumsi prior."),
          tags$li(tags$strong("Keterbatasan: "), "tidak terdefinisi (tak hingga) bila peserta menjawab benar semua atau salah semua.")
        ),

        tags$h6(tags$strong("2. Weighted Likelihood Estimation (WLE / WL)")),
        tags$ul(
          tags$li("Memboboti likelihood dengan prior sehingga tetap stabil untuk pola respons ekstrem."),
          tags$li(tags$strong("Kapan digunakan: "), "penskoran individual atau CAT; bias estimasi lebih kecil daripada EAP untuk skor ekstrem."),
          tags$li("Selalu menghasilkan estimasi hingga (finite).")
        ),

        tags$h6(tags$strong("3. Expected A Posteriori (EAP)")),
        tags$ul(
          tags$li("Mean distribusi posterior theta | respons, dihitung dengan integrasi numerik."),
          tags$li(tags$strong("Kapan digunakan: "), "default untuk analisis kelompok, sampel kecil, dan ketika perlu estimasi yang stabil. Ini metode rekomendasi aplikasi."),
          tags$li("Menyusutkan estimasi ekstrem ke arah mean prior (regresi ke rata-rata).")
        ),

        tags$h6(tags$strong("4. Maximum A Posteriori (MAP)")),
        tags$ul(
          tags$li("Modus posterior theta | respons; memakai prior secara eksplisit."),
          tags$li(tags$strong("Kapan digunakan: "), "ketika prior informatif ingin ditegakkan penuh, atau sebagai alternatif Bayesian untuk ML."),
          tags$li("Stabil untuk pola respons ekstrem, tetapi shrinkage lebih kuat daripada EAP.")
        ),

        tags$h6(tags$strong("Ringkasan pemilihan")),
        tags$ul(
          tags$li("Analisis kelas/reguler: ", tags$strong("EAP"), " (default)."),
          tags$li("Estimasi per-orang/CAT: ", tags$strong("WLE"), "."),
          tags$li("Penelitian tanpa asumsi prior: ", tags$strong("ML"), " (hati-hati untuk respons sempurna)."),
          tags$li("Prior informatif kuat ingin ditegakkan: ", tags$strong("MAP"), ".")
        ),

        tags$p(style = "font-size:0.85em; color:var(--text-muted); margin-top:10px; margin-bottom:0;",
               tags$strong("Implementasi: "), "mirt::fscores(type = c('ML','WLE','EAP','MAP')). ", theory_citation("Chalmers, 2012"), ".")
      ))
    })

    # ------------------------------------------------
    # Bantuan: Transformasi Skor IRT
    # ------------------------------------------------
    observeEvent(input$help_transformasi, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Transformasi Skor IRT"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p("Transformasi skor memetakan estimasi kemampuan theta (skala latent mean = 0, SD = 1) ",
               "ke skala laporan yang lebih mudah dibaca (mis. 0-100, 100-500). Ini bersifat ",
               tags$strong("linear"), " - urutan dan bentuk distribusi theta tidak berubah, hanya satuannya", theory_citation("Kolen & Brennan, 2014; Susanto & Retnawati, 2023"), "."),

        tags$h6(tags$strong("Cara menggunakan bagian ini")),
        tags$ol(
          tags$li("Jalankan estimasi kemampuan terlebih dahulu (tombol ", tags$strong("Jalankan Estimasi"),
                  " pada bagian Metode)."),
          tags$li("Setelah estimasi selesai, ", tags$strong("Domain: Rentang Theta"),
                  " untuk model unidimensi terisi dari rentang theta aktual (padding +/-5%, dibulatkan ke 0,5). ",
                  "Untuk MIRT, domain otomatis memakai rentang acuan ", tags$code("-3"), " sampai ", tags$code("3"), " pada tiap dimensi."),
          tags$li("Sesuaikan ", tags$code("Theta Min"), " dan ", tags$code("Theta Max"),
                  " bila ingin menetapkan domain tetap lain. Untuk MIRT, domain yang sama diterapkan terpisah ke setiap dimensi."),
          tags$li("Isi ", tags$strong("Range: Rentang Skor"),
                  " sesuai skala laporan, misalnya Skor Min 0 / Skor Max 100, atau 100 / 500."),
          tags$li("Klik ", tags$strong("Konversi Skor"),
                  ". Hasil muncul di panel kanan: tabel theta vs skor, dan plot hubungan keduanya."),
          tags$li("Klik ", tags$strong("Ekspor Hasil Konversi"),
                  " untuk mengunduh Excel; ", tags$strong("Simpan Formula"),
                  " untuk menyimpan konfigurasi sebagai bagian dari laporan.")
        ),

        tags$h6(tags$strong("Formula yang dipakai")),
        tags$p(tags$code("Skor = Skor_min + (theta - theta_min) / (theta_max - theta_min) * (Skor_max - Skor_min)"),
               " - Nilai theta di luar domain di-clip ke ", tags$code("Skor_min"), " atau ", tags$code("Skor_max"), "."),

        tags$h6(tags$strong("Kasus Multidimensi (MIRT)")),
        tags$ul(
          tags$li("Skor laten peserta adalah ", tags$strong("vektor profil"), " ",
                  tags$code("\u03B8 = (\u03B8_F1, \u03B8_F2, ..., \u03B8_Fk)"), ", bukan satu theta tunggal."),
          tags$li("Jangan menjumlahkan elemen theta menjadi skor total. Model konfirmatori berkorelasi tidak dengan sendirinya membenarkan satu skor umum; skor umum hanya sah bila struktur bifactor/second-order mendukung adanya faktor umum yang cukup kuat ", theory_citation("Reise, 2012; Chen, West & Sousa, 2006"), "."),
          tags$li("Transformasi linear diterapkan ", tags$strong("terpisah untuk setiap dimensi"), ". Domain acuan yang dipakai adalah ", tags$code("-3"), " sampai ", tags$code("3"), " pada tiap dimensi, sehingga hasilnya tetap berupa profil skor per peserta, bukan satu angka."),
          tags$li("Sertakan ", tags$strong("SE per dimensi"), ". SE adalah posterior SD dari estimasi EAP/MAP (atau galat baku estimator lain) dan tidak boleh dirata-ratakan menjadi satu SE tunggal untuk profil."),
          tags$li("Transformasi linear dipilih agar sifat interval skor terjaga; transformasi non-linear berbasis distribusi kumulatif mengubah jarak antar skor ", theory_citation("Kolen & Brennan, 2014"), ".")
        ),

        tags$h6(tags$strong("Saran praktik")),
        tags$ul(
          tags$li("Gunakan domain theta yang mencakup rentang kemampuan yang diukur tes, misalnya -3 s.d. 3 atau -4 s.d. 4."),
          tags$li("Domain terlalu sempit membuat banyak peserta menempel di batas minimum/maximum (tie)."),
          tags$li("Domain terlalu lebar membuat skor terkonsentrasi di tengah dan mengurangi daya beda."),
          tags$li("Skor min/max harus mengikuti aturan pelaporan institusi, bukan disesuaikan setelah melihat distribusi."),
          tags$li("Transformasi ini tidak memperbaiki masalah pengukuran; bila theta kurang informatif, perbaiki instrumen/model lebih dahulu.")
        )
      ))
    })

    # ------------------------------------------------
    # Navigasi Tab
    # ------------------------------------------------
    observeEvent(input$btn_kembali, {
      updateTabsetPanel(session = parent_session, inputId = "main_nav", selected = "tab_hasil")
    })
    
    observeEvent(input$btn_lanjut, {
      updateTabsetPanel(session = parent_session, inputId = "main_nav", selected = "tab_dif")
    })
    
  })
}