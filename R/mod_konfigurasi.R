# ================================================================
# 3S IRT - mod_konfigurasi.R
# Halaman Konfigurasi Analisis \u2014 FINAL CLEAN
# ================================================================

mod_konfigurasi_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(
      class = "sci-layout",
      
      # ===========================================
      # SIDEBAR KIRI: KONTROL
      # ===========================================
      div(
        class = "sci-sidebar",
        
        # --- 1. Jenis Analisis ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span("1. JENIS ANALISIS"),
            actionButton(ns("help_jenis_analisis"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
          ),
          radioButtons(
            ns("jenis_analisis"), label = NULL,
            choices = c(
              "Unidimensional IRT" = "unidimensional",
              "Exploratory MIRT"   = "exploratory",
              "Confirmatory MIRT"  = "confirmatory",
              "Bifaktor IRT"       = "bifaktor"
            ),
            selected = "unidimensional", width = "100%"
          )
        ),
        
        # --- 2. Sifat Model (hanya MIRT) ---
        conditionalPanel(
          condition = sprintf(
            "input['%s'] == 'exploratory' || input['%s'] == 'confirmatory'",
            ns("jenis_analisis"), ns("jenis_analisis")
          ),
          div(
            class = "sci-section",
            div(class = "sci-section-title", "SIFAT MODEL"),
            radioButtons(
              ns("sifat_model"), label = NULL,
              choices = c(
                "Compensatory" = "compensatory",
                "Noncompensatory" = "noncompensatory"
              ),
              selected = "compensatory", width = "100%"
            )
          )
        ),
        
        # --- 3. Jenis Data ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span("2. JENIS DATA"),
            actionButton(ns("help_jenis_data"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
          ),
          uiOutput(ns("ui_jenis_data"))
        ),
        
        # --- 5. Konfigurasi Exploratory (hanya exploratory) ---
        conditionalPanel(
          condition = sprintf("input['%s'] == 'exploratory'", ns("jenis_analisis")),
          div(
            class = "sci-section",
            div(class = "sci-section-title", "KONFIGURASI EXPLORATORY"),
            numericInput(
              ns("n_dimensi"), "Jumlah Dimensi",
              value = 2, min = 2, max = 10, step = 1, width = "100%"
            )
          )
        ),
        

        
        # --- Metode Estimasi ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span("3. METODE ESTIMASI"),
            actionButton(ns("help_metode_estimasi"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
          ),
          selectInput(
            ns("metode_estimasi"), label = NULL,
            choices = c("EM" = "EM", "MHRM" = "MHRM", "QMCEM" = "QMCEM"),
            selected = "EM", width = "100%"
          )
        ),
        
        # --- Prior ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span("4. PRIOR PARAMETER"),
            actionButton(ns("help_prior"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
          ),
          switchInput(
            ns("use_prior"), label = NULL, value = FALSE,
            onLabel = "ON", offLabel = "OFF",
            onStatus = "success", offStatus = "danger",
            size = "small", width = "100%"
          )
        ),
        
        # --- Komputasi ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span("5. KOMPUTASI"),
            actionButton(ns("help_komputasi"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
          ),
          numericInput(ns("max_iter"), "Maks Iterasi", value = 500,
                       min = 100, max = 5000, step = 100, width = "100%"),
          numericInput(ns("seed"), "Seed", value = 12345, min = 1, width = "100%")
        ),

      ),
      # ===========================================
      # PANEL KANAN: OUTPUT
      # ===========================================
      div(
        class = "sci-main",
        
        tags$div(
          class = "section-title",
          tags$i(class = "fa-solid fa-gear"),
          "Konfigurasi Analisis"
        ),
        
        # --- Ringkasan + Model (2 kolom) ---
        div(
          class = "output-card",
          div(class = "output-card-header",
              tags$i(class = "fa-solid fa-list-check"),
              "Konfigurasi dan Model"),
          div(
            class = "output-card-body",
            layout_columns(
              col_widths = c(5, 7),
              div(
                style = "border-right:1px solid var(--border-light); padding-right:16px;",
                tags$div(style = "font-size:0.8em; font-weight:700; color:var(--text-muted); text-transform:uppercase; letter-spacing:0.5px; margin-bottom:10px;", "RINGKASAN"),
                uiOutput(ns("ui_ringkasan"))
              ),
              div(
                style = "padding-left:16px;",
                div(
                  style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:10px;",
                  tags$span(style = "font-size:0.8em; font-weight:700; color:var(--text-muted); text-transform:uppercase; letter-spacing:0.5px;", "MODEL YANG AKAN DIBANDINGKAN"),
                  actionButton(ns("help_model_compare"), guide_icon(), title = "Bantuan",
                               class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'campuran'", ns("jenis_data")),
                  checkboxInput(ns("show_all_models"),
                                "Tampilkan semua kombinasi model (lambat)", value = FALSE)
                ),
                div(style = "margin-bottom:8px;", uiOutput(ns("ui_model_count"))),
                uiOutput(ns("ui_model_checkboxes"))
              )
            )
          )
        ),
        

        # --- Penempatan Butir (Campuran) \u2014 pindah ke sini ---
        conditionalPanel(
          condition = sprintf("input['%s'] == 'campuran'", ns("jenis_data")),
            div(
              class = "output-card",
              div(class = "output-card-header",
                  style = "display:flex; justify-content:space-between; align-items:center;",
                  tags$span(tags$i(class = "fa-solid fa-table-cells-large"), " Penempatan Butir"),
                  actionButton(ns("help_penempatan_butir"), guide_icon(), title = "Bantuan",
                               class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")),
            div(
              class = "output-card-body",
              uiOutput(ns("ui_penempatan_butir"))
            )
          )
        ),
        
        # --- Prior Detail ---
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("use_prior")),
          div(
            class = "output-card",
            div(class = "output-card-header",
                tags$i(class = "fa-solid fa-sliders"),
                "Pengaturan Prior Parameter"),
            div(
              class = "output-card-body",
              
              # === a. PRIOR DISKRIMINASI (a) ===
              div(
                style = "margin-bottom:16px; padding:14px; border-radius:var(--radius-lg); background:var(--bg-section); border:1px solid var(--border-light);",
                div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:10px;",
                    tags$span(style = "font-weight:700; font-size:0.92em; color:var(--text-primary);", "a. Prior Diskriminasi (a)"),
                    div(style = "display:flex; align-items:center; gap:8px;",
                        tags$span(class = "status-badge badge-info", "Log-Normal (lnorm)"),
                        actionButton(ns("help_prior_a"), guide_icon(), title = "Bantuan",
                                     class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;"))),
                layout_columns(
                  col_widths = c(6, 6),
                  numericInput(ns("prior_a_par1"), "Meanlog", value = 0.4, step = 0.1, width = "100%"),
                  numericInput(ns("prior_a_par2"), "SDlog", value = 0.3, step = 0.05, width = "100%")
                )
              ),
              
              # === b. PRIOR DIFFICULTY (d) ===
              div(
                style = "margin-bottom:16px; padding:14px; border-radius:var(--radius-lg); background:var(--bg-section); border:1px solid var(--border-light);",
                div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:10px;",
                    tags$span(style = "font-weight:700; font-size:0.92em; color:var(--text-primary);", "b. Prior Kesulitan (d)"),
                    div(style = "display:flex; align-items:center; gap:8px;",
                        tags$span(class = "status-badge badge-info", "Normal (norm)"),
                        actionButton(ns("help_prior_d"), guide_icon(), title = "Bantuan",
                                     class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;"))),
                layout_columns(
                  col_widths = c(6, 6),
                  numericInput(ns("prior_d_par1"), "Mean", value = 0, step = 0.1, width = "100%"),
                  numericInput(ns("prior_d_par2"), "SD", value = 2.0, step = 0.1, width = "100%")
                )
              ),
              
              # === c. PRIOR GUESSING (g) ===
              uiOutput(ns("ui_prior_g_section")),
              
              # === d. PRIOR UPPER (u) ===
              uiOutput(ns("ui_prior_u_section"))
            )
          )
        ),
        
        # --- Syntax (Confirmatory / Bifaktor) ---
        conditionalPanel(
          condition = sprintf("input['%s'] == 'confirmatory' || input['%s'] == 'bifaktor'",
                              ns("jenis_analisis"), ns("jenis_analisis")),
            div(
              class = "output-card",
              div(class = "output-card-header",
                  style = "display:flex; justify-content:space-between; align-items:center;",
                  tags$span(tags$i(class = "fa-solid fa-diagram-project"), " ", uiOutput(ns("ui_syntax_header"), inline = TRUE)),
                  actionButton(ns("help_mirt_syntax"), guide_icon(), title = "Bantuan",
                               class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")),
              div(
                class = "output-card-body",
                uiOutput(ns("ui_mirt_syntax_guide")),
                div(style = "margin-bottom: 8px; display:flex; gap:8px; flex-wrap:wrap;",
                  conditionalPanel(
                    condition = sprintf("input['%s'] == 'confirmatory'", ns("jenis_analisis")),
                    actionButton(
                      ns("btn_auto_cfa_syntax"),
                      label = tagList(
                        tags$i(class = "fa-solid fa-wand-magic-sparkles", style = "margin-right: 5px; color: #16a34a;"),
                        "Auto-Generate Sintaks dari Data"
                      ),
                      class = "btn btn-outline-success btn-sm"
                    )
                  ),
                  conditionalPanel(
                    condition = sprintf("input['%s'] == 'bifaktor'", ns("jenis_analisis")),
                    actionButton(
                      ns("btn_auto_bf_syntax"),
                      label = tagList(
                        tags$i(class = "fa-solid fa-wand-magic-sparkles", style = "margin-right: 5px; color: #16a34a;"),
                        "Auto-Generate Syntax Bifaktor"
                      ),
                      class = "btn btn-outline-success btn-sm"
                    )
                  )
                ),
              textAreaInput(ns("model_syntax"), label = "Syntax Model MIRT",
                            value = "", rows = 6, width = "100%",
                            placeholder = "F1 = 1-5\nF2 = 6-10\nCOV = F1*F2"),
              uiOutput(ns("ui_preview_syntax"))
            )
          )
        ),

        # --- Estimasi Model / Pemilihan Model ---
        # Ditempatkan paling bawah setelah kartu Analysis Configuration;
        # bila prior aktif, kartu ini otomatis berada di bawah pengaturan
        # prior. Tombol menjalankan estimasi dan mengarahkan ke halaman
        # Pemilihan Model dan Pemeriksaan Asumsi.
        div(
          class = "output-card",
          div(
            class = "output-card-header",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span(tags$i(class = "fa-solid fa-rocket"), " ", tags$span("ESTIMASI MODEL")),
            actionButton(ns("help_fit_m2"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          div(
            class = "output-card-body",
            div(style = "font-size:0.82em; font-weight:600; color:var(--text-label); margin-bottom:4px;",
                "Kecocokan Model (M2)"),
            shinyWidgets::switchInput(
              ns("fit_m2"), label = NULL, value = FALSE,
              onLabel = "ON", offLabel = "OFF",
              onStatus = "success", offStatus = "danger",
              size = "small", width = "100%"
            ),
            div(style = "font-size:0.76em; color:var(--text-muted); margin:4px 0 10px;",
                "Tampilkan uji kecocokan model (M2/C2), CFI, TLI, SRMR, RMSEA pada tabel perbandingan."),
            actionButton(
              ns("btn_run"),
              label = tagList(
                tags$i(class = "fa-solid fa-rocket", style = "margin-right:5px;"),
                "Jalankan Pemilihan Model"
              ),
              class = "btn btn-primary btn-block",
              style = "margin-bottom:10px;"
            ),
            uiOutput(ns("ui_status_run"))
          )
        )
      )
    )
  )
}

# ================================================================
# SERVER
# ================================================================
mod_konfigurasi_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ================================================
    # MODEL POOLS
    # ================================================
    # Pool disatukan: istilah "Tes/Non-Tes" dihapus.
    pool_diko           <- c("1PL", "2PL", "3PL", "4PL")
    pool_poly           <- c("PCM", "GRM", "GPCM")
    pool_nrm            <- c("NRM")
    pool_noncomp_tes    <- c("PC2PL", "PC3PL")
    pool_noncomp_nontes <- c("PC2PL")
    
    # ================================================
    # HELPER
    # ================================================
    parse_butir_input <- function(txt) {
      if (is.null(txt) || trimws(txt) == "") return(integer(0))
      parts <- trimws(unlist(strsplit(txt, ",")))
      result <- integer(0)
      for (p in parts) {
        # Hanya pola "angka-angka" yang dianggap rentang (bukan tanda minus)
        if (grepl("^[0-9]+[[:space:]]*-[[:space:]]*[0-9]+$", p)) {
          rng <- as.integer(unlist(strsplit(p, "-")))
          if (length(rng) == 2 && !any(is.na(rng))) result <- c(result, seq(rng[1], rng[2]))
        } else {
          val <- suppressWarnings(as.integer(p))
          if (!is.na(val)) result <- c(result, val)
        }
      }
      result <- sort(unique(result))
      # Validasi: hanya indeks dalam rentang 1..jumlah butir
      nb <- shared$n_butir
      if (!is.null(nb) && is.numeric(nb)) result <- result[result >= 1 & result <= nb]
      result
    }
    
    is_noncomp <- reactive({
      if (input$jenis_analisis == "unidimensional") return(FALSE)
      if (is.null(input$sifat_model)) return(FALSE)
      input$sifat_model == "noncompensatory"
    })

    # Kartu interpretasi kondisi prior (dipakai untuk a, d, g, u)
    prior_box <- function(param, status, color, bg, text, dampak) {
      div(style = paste0("margin-top:10px; padding:10px 12px; border-radius:var(--radius); background:", bg, "; border-left:4px solid ", color, "; font-size:0.84em;"),
          div(style = paste0("font-weight:700; color:", color, "; margin-bottom:4px;"),
              paste0("Interpretasi Kondisi ", param, ": ", status)),
          div(style = "color:var(--text-secondary); line-height:1.5;", text),
          div(style = "margin-top:4px; font-weight:600; color:var(--text-primary);", dampak))
    }
    
    # ================================================
    # 3. JENIS DATA
    # ================================================
    output$ui_jenis_data <- renderUI({
      # Default mengikuti hasil deteksi pada halaman Input Data
      default_jd <- switch(shared$data_type %||% "",
                           "Dikotomus"    = "dikotomus",
                           "Politomus"    = "poly_ordered",
                           "Mixed-format" = "campuran",
                           "dikotomus")
      if (is_noncomp()) {
        tagList(
          radioButtons(ns("jenis_data"), label = NULL,
                       choices = c("Dikotomus" = "dikotomus"),
                       selected = "dikotomus", width = "100%"),
          div(class = "alert alert-warning",
              style = "padding:8px 12px; font-size:0.82em; margin-top:6px;",
              tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right:5px;"),
              "Noncompensatory hanya mendukung dikotomus.")
        )
      } else {
        tagList(
          if (!is.null(shared$data_type)) {
            div(style = "font-size:0.8em; color:var(--text-muted); margin-bottom:6px;",
                tags$i(class = "fa-solid fa-wand-magic-sparkles",
                       style = "margin-right:4px; color:#16a34a;"),
                "Terdeteksi dari data: ", tags$strong(shared$data_type))
          },
          radioButtons(ns("jenis_data"), label = NULL,
                       choices = c(
                         "Dikotomus"         = "dikotomus",
                         "Politomus Ordered" = "poly_ordered",
                         "Campuran"          = "campuran"
                       ),
                       selected = default_jd, width = "100%")
        )
      }
    })
    
    # ================================================
    # KOMPONEN (campuran) - otomatis: Dikotomus + Politomus
    # ================================================
    # Data campuran selalu memuat kedua format, jadi tidak perlu dipilih manual.
    komponen_terpilih <- reactive({
      c("Dikotomus", "Politomus")
    })
    
    # ================================================
    # AUTO-DETEKSI NAMA KOLOM DATASET
    # ================================================
    detected_mirt_groups <- reactive({
      req(shared$raw_data)
      cols <- colnames(shared$raw_data)
      if (length(cols) == 0) return(NULL)

      # Ekstrak awalan huruf (misal d1 -> d, e1 -> e, A1 -> A, B1 -> B)
      prefixes <- sub("^([a-zA-Z]+)[_-]?[0-9]+$", "\\1", cols)
      valid <- prefixes != cols & nchar(prefixes) > 0

      # Semua kolom harus mengikuti pola awalan+angka
      if (!all(valid)) return(NULL)

      # Pertahankan URUTAN KEMUNCULAN kolom (bukan alfabetis) agar F1/F2
      # sesuai urutan dimensi pada data.
      prefixes_u <- unique(prefixes)
      groups <- lapply(prefixes_u, function(p) cols[prefixes == p])
      names(groups) <- prefixes_u
      if (length(groups) >= 2) return(groups)
      NULL
    })

    detected_mixed_groups <- reactive({
      req(shared$raw_data)
      data <- shared$raw_data
      cols <- colnames(data)
      if (length(cols) == 0) return(NULL)
      
      diko_cols <- c()
      poly_cols <- c()
      
      for (i in seq_along(cols)) {
        vals <- unique(na.omit(data[[i]]))
        if (length(vals) <= 2) {
          diko_cols <- c(diko_cols, i)
        } else {
          poly_cols <- c(poly_cols, i)
        }
      }
      
      list(diko = diko_cols, poly = poly_cols)
    })

    # ================================================
    # PENEMPATAN BUTIR (panel kanan)
    # ================================================
    output$ui_penempatan_butir <- renderUI({
      labels <- komponen_terpilih()
      req(input$jenis_data == "campuran", length(labels) >= 2)
      n_butir <- if (!is.null(shared$n_butir)) shared$n_butir else "?"
      m_mix <- detected_mixed_groups()
      
      has_auto <- (!is.null(m_mix) && length(m_mix$diko) > 0 && length(m_mix$poly) > 0)
      
      tagList(
        if (has_auto) {
          div(class = "alert alert-success", style = "padding:12px; font-size:0.88em; margin-bottom:12px; line-height:1.6;",
              tags$i(class = "fa-solid fa-wand-magic-sparkles", style = "margin-right:6px; color:#16a34a;"),
              tags$strong("Otomatis Terdeteksi: "),
              paste0("Sistem mendeteksi ", length(m_mix$diko), " butir dikotomus (0/1) dan ", length(m_mix$poly), " butir politomus. Nilai awal telah disesuaikan."))
        },
        
        layout_columns(
          col_widths = {
            w <- rep(12 %/% length(labels), length(labels))
            w[seq_len(12 %% length(labels))] <- w[1] + 1
            w
          },
          lapply(seq_along(labels), function(i) {
            default_val <- ""
            if (has_auto) {
              # Daftar indeks eksplisit (aman untuk butir non-kontinu,
              # tidak menelan butir tipe lain di antaranya)
              if (grepl("Diko", labels[i]) && length(m_mix$diko) > 0) {
                default_val <- paste(m_mix$diko, collapse = ",")
              } else if (grepl("Poli", labels[i]) && length(m_mix$poly) > 0) {
                default_val <- paste(m_mix$poly, collapse = ",")
              }
            }
            textInput(
              ns(paste0("butir_comp", i)),
              label = tags$span(style = "font-weight:600; font-size:0.85em;", labels[i]),
              value = default_val, width = "100%",
              placeholder = "1,3,5,7-10"
            )
          })
        )
      )
    })
    
    # ================================================
    # MODEL GENERATION
    # ================================================
    get_model_pool <- function(tipe) {
      if (is_noncomp()) {
        return(switch(tipe,
                      "Dikotomus" = pool_noncomp_tes,
                      "Politomus" = pool_noncomp_nontes, c()))
      }
      switch(tipe,
             "Dikotomus" = pool_diko,
             "Politomus" = pool_poly,
             "NRM"       = pool_nrm, c())
    }

    # Model dasar (baseline) yang direkomendasikan per komponen
    baseline_model <- function(tipe) {
      switch(tipe,
             "Dikotomus" = "2PL",
             "Politomus" = "GPCM",
             "NRM"       = "NRM",
             NULL)
    }

    # Mode ringkas: model dasar + variasi SATU komponen sekaligus.
    # Menghindari perkalian penuh (expand.grid) yang bisa puluhan model.
    ringkas_combos <- function(labels, pools) {
      base <- vapply(seq_along(labels), function(i) {
        b <- baseline_model(labels[i])
        if (is.null(b) || !b %in% pools[[i]]) pools[[i]][1] else b
      }, character(1))

      combos <- list(base)
      for (i in seq_along(labels)) {
        for (m in setdiff(pools[[i]], base[i])) {
          v <- base; v[i] <- m
          combos[[length(combos) + 1]] <- v
        }
      }
      keys <- vapply(combos, function(v) paste(v, collapse = " + "), character(1))
      unique(keys)
    }
    
    models_to_compare <- reactive({
      req(input$jenis_data)
      jd <- input$jenis_data
      
      if (jd == "dikotomus") {
        if (is_noncomp()) return(pool_noncomp_tes)
        return(pool_diko)
      }
      if (jd == "poly_ordered") return(pool_poly)
      if (jd == "campuran") {
        labels <- komponen_terpilih()
        if (length(labels) < 2) return(c())
        pools <- lapply(labels, get_model_pool)
        if (any(vapply(pools, length, integer(1)) == 0)) return(c())

        # Mode lengkap (semua kombinasi) bila diminta; default mode ringkas.
        if (isTRUE(input$show_all_models)) {
          if (length(pools) == 2) {
            p <- expand.grid(pools[[1]], pools[[2]], stringsAsFactors = FALSE)
            return(paste(p$Var1, p$Var2, sep = " + "))
          }
          if (length(pools) == 3) {
            p <- expand.grid(pools[[1]], pools[[2]], pools[[3]], stringsAsFactors = FALSE)
            return(paste(p$Var1, p$Var2, p$Var3, sep = " + "))
          }
          return(c())
        }
        return(ringkas_combos(labels, pools))
      }
      return(c())
    })
    
    # ================================================
    # MODEL CHECKBOXES
    # ================================================
    output$ui_model_checkboxes <- renderUI({
      models <- models_to_compare()
      if (length(models) == 0) {
        return(div(style = "color:var(--text-muted); font-style:italic; font-size:0.88em;",
                   "Pilih jenis data dan instrumen terlebih dahulu."))
      }
      tagList(
        if (isTRUE(input$jenis_data == "campuran")) {
          div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:10px; line-height:1.5;",
              "Mode ringkas: 1 model dasar + variasi satu komponen. Centang \"Tampilkan semua kombinasi\" untuk seluruh kombinasi.")
        },
        if (length(models) > 16) {
          div(class = "alert alert-warning",
              style = "padding:8px 12px; font-size:0.82em; margin-bottom:10px;",
              tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right:5px;"),
              paste0(length(models), " model. Hapus centang yang tidak perlu."))
        },
        div(
          style = "margin-bottom: 8px;",
          actionButton(ns("btn_select_all_models"), "Pilih Semua",
                       class = "btn btn-outline-primary btn-sm",
                       style = "margin-right: 6px;"),
          actionButton(ns("btn_clear_models"), "Kosongkan",
                       class = "btn btn-outline-secondary btn-sm")
        ),
        # Kotak centang klasik agar status tercentang/tidak jelas terlihat
        shinyWidgets::awesomeCheckboxGroup(
          inputId = ns("selected_models"),
          label = NULL,
          choices = models,
          selected = models,
          status = "primary",
          inline = FALSE,
          width = "100%"
        )
      )
    })

    # Label jumlah model terpilih (dipisah agar grup centang tidak
    # dirender ulang / ter-reset setiap kali pilihan berubah)
    output$ui_model_count <- renderUI({
      models <- tryCatch(models_to_compare(), error = function(e) character(0))
      n_sel <- length(input$selected_models %||% character(0))
      tagList(
        tags$span(style = "font-size:0.85em; font-weight:600; color:var(--text-secondary);",
                  "Terpilih: ", tags$span(as.character(n_sel)),
                  " dari ", tags$span(as.character(length(models))), " model"),
        if (length(models) > 16) {
          tags$span(class = "status-badge badge-warning", style = "margin-left:6px;", "Banyak model")
        }
      )
    })

    # Tombol pilih semua / kosongkan model
    observeEvent(input$btn_select_all_models, {
      shinyWidgets::updateAwesomeCheckboxGroup(session, "selected_models",
                                               selected = models_to_compare())
    })
    observeEvent(input$btn_clear_models, {
      shinyWidgets::updateAwesomeCheckboxGroup(session, "selected_models",
                                               selected = character(0))
    })
    
    # ================================================
    # RINGKASAN
    # ================================================
    output$ui_ringkasan <- renderUI({
      req(input$jenis_analisis, input$jenis_data)
      
      ja <- switch(input$jenis_analisis,
                   "unidimensional" = "Unidimensional IRT",
                   "exploratory" = "Exploratory MIRT",
                   "confirmatory" = "Confirmatory MIRT",
                   "bifaktor" = "Bifaktor IRT",
                   "")
      
      sifat <- "-"
      if (input$jenis_analisis %in% c("exploratory", "confirmatory") && !is.null(input$sifat_model)) {
        sifat <- if (input$sifat_model == "compensatory") "Compensatory" else "Noncompensatory"
      }
      
      jd <- if (!is.null(input$jenis_data)) {
        switch(input$jenis_data,
               "dikotomus" = "Dikotomus",
               "poly_ordered" = "Poly Ordered",
               "poly_nominal" = "Poly Nominal",
               "campuran" = "Campuran",
               "-")
      } else "-"
      
      ji <- ""
      if (!is.null(input$jenis_data) && input$jenis_data == "campuran" &&
          length(komponen_terpilih()) >= 2) {
        ji <- paste(komponen_terpilih(), collapse = " + ")
      }
      
      models <- tryCatch(models_to_compare(), error = function(e) c())
      n_sel <- if (!is.null(input$selected_models)) length(input$selected_models) else 0
      prior_lbl <- if (!is.null(input$use_prior) && input$use_prior) "Aktif" else "Tidak"
      krit <- "AIC, BIC, LogLik"
      iter <- if (!is.null(input$max_iter)) input$max_iter else 500
      me <- if (!is.null(input$metode_estimasi)) input$metode_estimasi else "EM"
      
      make_row <- function(l, v) {
        div(style = "display:flex; justify-content:space-between; padding:6px 0; border-bottom:1px solid var(--border-light); font-size:0.85em;",
            tags$span(style = "color:var(--text-muted); font-weight:500;", l),
            tags$span(style = "font-weight:700; color:var(--text-primary);", v))
      }
      
      tagList(
        make_row("Analisis", ja),
        if (input$jenis_analisis %in% c("exploratory", "confirmatory")) make_row("Sifat Model", sifat),
        make_row("Data", jd),
        if (!is.null(shared$group_var)) make_row("Kelompok (DIF)", shared$group_var),
        if (nzchar(ji)) make_row("Komponen", ji),
        make_row("Estimasi", me),
        make_row("Prior", prior_lbl),
        make_row("Model", paste0(n_sel, "/", length(models))),
        make_row("Kriteria", krit),
        make_row("Iterasi", iter)
      )
    })
    
    # ================================================
    # PRIOR SECTIONS & INTERPRETASI KONDISI
    # ================================================
    # Interpretasi Kondisi Prior a
    output$ui_interp_prior_a <- renderUI({
      m <- input$prior_a_par1
      s <- input$prior_a_par2
      if (is.null(m) || is.null(s)) return(NULL)
      
      if (m >= 1.0 || s >= 0.8) {
        status <- "Terlalu Longgar"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior memberikan kebebasan yang sangat besar pada estimasi parameter a. Nilai a dapat bergerak sangat jauh dari pusat distribusi tanpa penalti berarti (misal > 4 atau < 0,2)."
        dampak <- "Risiko Overfitting \u2014 model sangat mengikuti noise/anomali data. Estimasi a tidak stabil pada sampel kecil (n < 200)."
      } else if (m <= 0.2 || s <= 0.15) {
        status <- "Terlalu Ketat"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior sangat 'memaksa' nilai a untuk berada sangat dekat dengan rata-rata (sekitar 1,0). Variasi diskriminasi antaritem menjadi sangat terbatas."
        dampak <- "Risiko Hilangnya Sifat Data \u2014 informasi diskriminasi item tertutupi prior yang terlalu kuat. Model kehilangan sensitivitas terhadap perbedaan kemampuan subjek."
      } else {
        status <- "Cukup (Optimal) \u2014 Rekomendasi Default"
        color <- "#16a34a"; bg <- "#dcfce7"
        text <- "Prior memberikan keseimbangan yang baik antara data dan prior. Nilai a (0,5 \u2013 2,5) diestimasi secara stabil, nilai ekstrem (> 3,5) ditarik secara moderat."
        dampak <- "Efek Regularisasi Moderat \u2014 estimasi stabil tanpa menghilangkan pola kuat dari data. Item diskriminatif tetap terdeteksi."
      }
      
      prior_box("a", status, color, bg, text, dampak)
    })

    # Interpretasi Kondisi Prior d
    output$ui_interp_prior_d <- renderUI({
      m <- input$prior_d_par1
      s <- input$prior_d_par2
      if (is.null(m) || is.null(s)) return(NULL)
      
      if (s >= 3.0) {
        status <- "Terlalu Longgar"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior memberikan kebebasan hampir tak terbatas pada estimasi d. Nilai d dapat bergerak ke rentang ekstrem (misal d = \u00B18) tanpa penalti."
        dampak <- "Risiko Estimasi Tidak Stabil \u2014 pada sampel kecil atau item dengan respons ekstrem, estimasi d akan melonjak ke nilai yang tidak realistis."
      } else if (s <= 1.0) {
        status <- "Terlalu Ketat"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior sangat 'memaksa' parameter d untuk berada dalam rentang yang sangat sempit (95% nilai d di antara -1,0 hingga +1,0)."
        dampak <- "Risiko Hilangnya Sifat Data & Distorsi \u2014 item mudah/sulit terestimasi sebagai item sedang. Hilangnya informasi sebaran kesulitan item."
      } else {
        status <- "Cukup (Optimal) \u2014 Rekomendasi Default"
        color <- "#16a34a"; bg <- "#dcfce7"
        text <- "Prior memberikan keseimbangan yang baik. Parameter d (-3 hingga +3) diestimasi secara stabil dan nilai ekstrem ditarik secara moderat."
        dampak <- "Efek Regularisasi Moderat \u2014 estimasi d menjadi lebih stabil. Sifat data tetap terjaga karena rentang -3 hingga +3 mencerminkan distribusi normal."
      }
      
      prior_box("d", status, color, bg, text, dampak)
    })

    # Section & Interpretasi Prior g (Beta)
    output$ui_prior_g_section <- renderUI({
      jd <- input$jenis_data
      needs <- FALSE
      if (jd == "dikotomus") needs <- TRUE
      if (jd == "campuran") needs <- TRUE
      if (is_noncomp()) needs <- TRUE
      if (!needs) return(NULL)
      
      div(
        style = "margin-bottom:16px; padding:14px; border-radius:var(--radius-lg); background:var(--bg-section); border:1px solid var(--border-light);",
        div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:10px;",
            tags$span(style = "font-weight:700; font-size:0.92em; color:var(--text-primary);", "c. Prior Peluang Tebak (g)"),
            div(style = "display:flex; align-items:center; gap:8px;",
                tags$span(class = "status-badge badge-info", "Beta (beta)"),
                actionButton(ns("help_prior_g"), guide_icon(), title = "Bantuan",
                             class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;"))),
        layout_columns(
          col_widths = c(6, 6),
          numericInput(ns("prior_g_par1"), "Shape 1", value = 5, step = 1, width = "100%"),
          numericInput(ns("prior_g_par2"), "Shape 2", value = 17, step = 1, width = "100%")
        )
      )
    })

    output$ui_interp_prior_g <- renderUI({
      s1 <- input$prior_g_par1
      s2 <- input$prior_g_par2
      if (is.null(s1) || is.null(s2)) return(NULL)
      
      if (s1 <= 2 && s2 <= 2) {
        status <- "Terlalu Longgar (Uniform)"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior memberikan kebebasan sangat besar pada estimasi g (0 hingga 1 tanpa penalti), yang dapat menyebabkan estimasi g tidak realistis (misal g > 0,5)."
        dampak <- "Risiko Overfitting & Underidentified \u2014 g dapat terestimasi sangat tinggi pada respons acak atau sampel kecil."
      } else if (s1 >= 10 || s2 >= 50) {
        status <- "Terlalu Ketat"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior sangat memaksa g untuk berada sangat dekat dengan nilai rata-rata yang sangat rendah. Item dengan g = 0,30 ditarik ke bawah."
        dampak <- "Risiko Hilangnya Sifat Data \u2014 estimasi g menjadi seragam, kehilangan informasi perbedaan peluang tebak, model bias pada kemampuan rendah."
      } else {
        status <- "Cukup (Optimal) \u2014 Rekomendasi Default (Pilihan Ganda 4-5 Opsi)"
        color <- "#16a34a"; bg <- "#dcfce7"
        text <- "Prior memberikan keseimbangan baik dengan mean sekitar 0,23 (mendekati 0,25 untuk pilihan ganda 4 opsi). Nilai g > 0,4 ditarik ke bawah."
        dampak <- "Efek Regularisasi Sesuai Desain Tes \u2014 estimasi g mencerminkan peluang tebak aktual tanpa overfitting."
      }
      
      prior_box("g", status, color, bg, text, dampak)
    })

    # Section & Interpretasi Prior u (Beta)
    output$ui_prior_u_section <- renderUI({
      jd <- input$jenis_data
      needs <- FALSE
      if (jd == "dikotomus") needs <- TRUE
      if (jd == "campuran") needs <- TRUE
      if (!needs) return(NULL)
      
      div(
        style = "margin-bottom:10px; padding:14px; border-radius:var(--radius-lg); background:var(--bg-section); border:1px solid var(--border-light);",
        div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:10px;",
            tags$span(style = "font-weight:700; font-size:0.92em; color:var(--text-primary);", "d. Prior Upper / Inattention (u)"),
            div(style = "display:flex; align-items:center; gap:8px;",
                tags$span(class = "status-badge badge-info", "Beta (beta)"),
                actionButton(ns("help_prior_u"), guide_icon(), title = "Bantuan",
                             class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;"))),
        layout_columns(
          col_widths = c(6, 6),
          numericInput(ns("prior_u_par1"), "Shape 1", value = 20, step = 1, width = "100%"),
          numericInput(ns("prior_u_par2"), "Shape 2", value = 2, step = 1, width = "100%")
        )
      )
    })

    output$ui_interp_prior_u <- renderUI({
      s1 <- input$prior_u_par1
      s2 <- input$prior_u_par2
      if (is.null(s1) || is.null(s2)) return(NULL)
      
      if (s1 <= 3 && s2 <= 3) {
        status <- "Terlalu Longgar (Uniform)"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior memberikan kebebasan sangat besar pada estimasi u (0 hingga 1 tanpa penalti), yang dapat menyebabkan u terestimasi terlalu rendah (misal u < 0,5)."
        dampak <- "Risiko Overfitting & Estimasi Tidak Stabil \u2014 u dapat terestimasi sangat rendah pada respons tidak sempurna, mencuri varians."
      } else if (s1 >= 30) {
        status <- "Terlalu Ketat"
        color <- "#f59e0b"; bg <- "#fef3c7"
        text <- "Prior sangat memaksa u untuk berada sangat dekat dengan 1,0 (> 0,95). Item yang memiliki u = 0,85 ditarik secara kuat ke atas."
        dampak <- "Risiko Hilangnya Sifat Data \u2014 kehilangan informasi perbedaan kualitas item pada ujung atas kemampuan subjek."
      } else {
        status <- "Cukup (Optimal) \u2014 Rekomendasi Default"
        color <- "#16a34a"; bg <- "#dcfce7"
        text <- "Prior memberikan keseimbangan baik (mean ~0,91), mengasumsikan kelengahan kecil (5-10%) pada peserta berkemampuan tinggi."
        dampak <- "Efek Regularisasi Moderat \u2014 estimasi u mencerminkan kualitas item secara aktual. Subjek berkemampuan tinggi tetap terukur akurat."
      }
      
      prior_box("u", status, color, bg, text, dampak)
    })

    # ------------------------------------------------
    # Sitasi ringkas untuk modal teori (pola SEMCompass: sitasi sebaris di
    # dalam teks; daftar referensi lengkap hanya di halaman Referensi)
    # ------------------------------------------------
    theory_citation <- function(text) {
      tags$span(style = "font-size:0.88em; color:var(--text-muted); font-style:italic; white-space:normal;",
                paste0(" (", text, ")"))
    }

    # Modal interpretasi prior (tombol orang jalan di tiap card)
    observeEvent(input$help_prior_a, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Interpretasi Prior Diskriminasi (a)"),
        size = "m", easyClose = TRUE, footer = modalButton("Tutup"),
        uiOutput(ns("ui_interp_prior_a"))
      ))
    })
    observeEvent(input$help_prior_d, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Interpretasi Prior Kesulitan (d)"),
        size = "m", easyClose = TRUE, footer = modalButton("Tutup"),
        uiOutput(ns("ui_interp_prior_d"))
      ))
    })
    observeEvent(input$help_prior_g, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Interpretasi Prior Peluang Tebak (g)"),
        size = "m", easyClose = TRUE, footer = modalButton("Tutup"),
        uiOutput(ns("ui_interp_prior_g"))
      ))
    })
    observeEvent(input$help_prior_u, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Interpretasi Prior Upper (u)"),
        size = "m", easyClose = TRUE, footer = modalButton("Tutup"),
        uiOutput(ns("ui_interp_prior_u"))
      ))
    })
    
    observeEvent(input$help_mirt_syntax, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Panduan Penulisan Sintaks Confirmatory MIRT"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),
        tags$p("Sintaks mengikuti format paket ", tags$code("mirt"), ". Setiap faktor ditulis pada satu baris dengan pola ", tags$strong("NamaFaktor = daftar butir"), "."),

        tags$h6(tags$strong("1. Aturan dasar")),
        tags$ul(
          tags$li("Satu faktor ditulis pada satu baris; tekan ", tags$strong("Enter"), " untuk pindah baris. Jangan memisahkan faktor dengan titik koma (;)."),
          tags$li("Nama faktor bebas, misalnya ", tags$code("F1"), ", ", tags$code("Verbal"), ", atau ", tags$code("F_1"), "."),
          tags$li("Butir dapat ditulis sebagai ", tags$strong("indeks/posisi kolom"), " atau ", tags$strong("nama kolom"), " sesuai data Anda."),
          tags$li("Pemisah antar butir menggunakan koma; rentang menggunakan tanda minus (", tags$code("-"), ").")
        ),

        tags$h6(tags$strong("2. Menulis daftar butir")),
        tags$ul(
          tags$li(tags$strong("Rentang indeks: "), tags$code("F1 = 1-5"), " berarti butir/kolom ke-1 sampai ke-5."),
          tags$li(tags$strong("Butir tertentu: "), tags$code("F1 = 1, 3, 5, 7"), " berarti hanya kolom 1, 3, 5, dan 7."),
          tags$li(tags$strong("Kombinasi: "), tags$code("F1 = 1-3, 7, 9-12"), " berarti kolom 1-3, 7, dan 9-12."),
          tags$li(tags$strong("Nama kolom: "), tags$code("F1 = X1, X2, X3"), " atau ", tags$code("F1 = PG_1, PG_2, PG_5"),
                  ". Nama harus sama persis dengan nama kolom di file data (huruf besar/kecil, spasi, dan garis bawah)."),
          tags$li(tags$strong("Penting: "), "dalam satu baris gunakan salah satu gaya saja, yaitu semua indeks atau semua nama kolom. Jangan mencampur indeks dan nama dalam satu faktor.")
        ),

        tags$h6(tags$strong("3. Menulis lebih dari satu faktor")),
        tags$p("Contoh menggunakan indeks butir:"),
        tags$pre(style = "background:#1e1e2e; color:#a6e3a1; padding:12px; border-radius:8px;",
                 "F1 = 1-5\nF2 = 6-10"),
        tags$p("Contoh menggunakan nama kolom:"),
        tags$pre(style = "background:#1e1e2e; color:#a6e3a1; padding:12px; border-radius:8px;",
                 "F1 = X1, X2, X3, X4, X5\nF2 = X6, X7, X8, X9, X10"),
        tags$p("Satu butir boleh dimuat pada lebih dari satu faktor (cross-loading) dengan menuliskannya di beberapa baris faktor."),

        tags$h6(tags$strong("4. Menghubungkan faktor dengan COV")),
        tags$ul(
          tags$li(tags$strong("Dengan kovarians/korelasi: "), tags$code("COV = F1*F2"),
                  " akan mengestimasi hubungan antara F1 dan F2. Gunakan bila faktor dianggap saling berkaitan."),
          tags$li(tags$strong("Tiga faktor atau lebih: "), tags$code("COV = F1*F2*F3"),
                  " akan mengestimasi semua korelasi pasangan antar ketiga faktor."),
          tags$li(tags$strong("Beberapa pasangan: "), tags$code("COV = F1*F2, F1*F3"),
                  " mengestimasi korelasi F1-F2 dan F1-F3 saja."),
          tags$li(tags$strong("Tanpa baris COV: "), "kovarians antar faktor ditetapkan nol (faktor dianggap ortogonal/tidak berkorelasi). Gunakan hanya jika teori memang menyatakan faktor independen."),
          tags$li("Penulisan ", tags$code("COV = F1, F2"), " salah. Hubungan antar faktor harus memakai tanda bintang: ", tags$code("F1*F2"), ".")
        ),

        tags$h6(tags$strong("5. Contoh sintaks lengkap")),
        tags$pre(style = "background:#1e1e2e; color:#a6e3a1; padding:12px; border-radius:8px;",
                 "F1 = 1-5\nF2 = 6-10\nCOV = F1*F2"),
        tags$p("Atau dengan nama kolom:"),
        tags$pre(style = "background:#1e1e2e; color:#a6e3a1; padding:12px; border-radius:8px;",
                 "F1 = X1, X2, X3, X4, X5\nF2 = X6, X7, X8, X9, X10\nCOV = F1*F2"),

        tags$h6(tags$strong("6. Kesalahan yang sering terjadi")),
        tags$ul(
          tags$li("Nama kolom salah ketik atau berbeda huruf besar/kecil dengan file data."),
          tags$li("Indeks butir melebihi jumlah kolom data."),
          tags$li("Memakai titik koma (;) untuk memisahkan faktor; gunakan baris baru (Enter)."),
          tags$li("Menulis COV tanpa tanda bintang, misalnya ", tags$code("COV = F1, F2"), "."),
          tags$li("Mencampur indeks angka dan nama kolom dalam satu baris faktor.")
        ),

        tags$p("Format sintaks dan spesifikasi kovarians mengikuti implementasi ", tags$code("mirt"),
               theory_citation("Chalmers, 2012"), ".")
      ))
    })

    observeEvent(input$help_penempatan_butir, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Panduan Penempatan Butir Model Campuran"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),
        tags$p("Bagian ini muncul ketika jenis data ", tags$strong("Campuran"), " dan Anda memilih minimal dua komponen model (misalnya Dikotomus dan Politomus)."),
        tags$p("Tugas Anda adalah memberi tahu sistem butir/kolom mana yang termasuk setiap komponen."),

        tags$h6(tags$strong("1. Format penulisan")),
        tags$ul(
          tags$li("Gunakan ", tags$strong("nomor posisi kolom"), " pada data, dimulai dari 1 untuk kolom pertama."),
          tags$li(tags$strong("Rentang: "), tags$code("1-5"), " berarti kolom 1 sampai 5."),
          tags$li(tags$strong("Daftar: "), tags$code("1, 3, 5"), " berarti kolom 1, 3, dan 5."),
          tags$li(tags$strong("Kombinasi: "), tags$code("1-3, 7, 9-12"), " berarti kolom 1-3, 7, dan 9-12.")
        ),

        tags$h6(tags$strong("2. Cara mengisi")),
        tags$ul(
          tags$li("Isi setiap kolom komponen dengan daftar butir yang sesuai. Contoh: komponen Dikotomus ", tags$code("1-5"), ", komponen Politomus ", tags$code("6-10"), "."),
          tags$li("Setiap butir sebaiknya dimasukkan ke ", tags$strong("satu komponen saja"), " agar tidak terjadi tumpang tindih."),
          tags$li("Pastikan seluruh butir yang ingin dianalisis tercakup dan tidak ada nomor yang melebihi jumlah kolom data."),
          tags$li("Sistem dapat mendeteksi otomatis jika nama kolom memiliki awalan pembeda, misalnya ", tags$code("PG_1"), " untuk dikotomus dan ", tags$code("Essai_1"), " untuk politomus. Nilai yang terisi otomatis tetap dapat Anda ubah."),
          tags$li("Jika nama kolom bersifat umum seperti ", tags$code("Q1"), " sampai ", tags$code("Q20"), " tanpa awalan pembeda, isi penempatan secara manual.")
        ),

        tags$h6(tags$strong("3. Contoh")),
        tags$p("Data 10 kolom, dua komponen:"),
        tags$ul(
          tags$li("Dikotomus: ", tags$code("1-5")),
          tags$li("Politomus: ", tags$code("6-10"))
        ),
        tags$p("Data 10 kolom dengan butir tidak berurutan:"),
        tags$ul(
          tags$li("Dikotomus: ", tags$code("1, 3, 5-7")),
          tags$li("Politomus: ", tags$code("2, 4, 8-10"))
        ),

        tags$h6(tags$strong("4. Jika terjadi kesalahan")),
        tags$ul(
          tags$li("Pastikan tidak ada butir yang sama muncul di dua komponen."),
          tags$li("Periksa kembali nomor butir terhadap urutan kolom pada file data."),
          tags$li("Pastikan setiap kolom komponen terisi dan tidak kosong."),
          tags$li("Untuk data campuran, setiap butir harus memiliki tipe yang jelas: dikotomus (0/1) atau politomus (lebih dari dua kategori).")
        ),
        tags$p("Penempatan ini menjaga agar setiap butir dianalisis dengan keluarga model yang sesuai dengan kategori responsnya",
               theory_citation("Chalmers, 2012; Susanto et al., 2023"), ".")
      ))
    })
    
    # ================================================
    # CONFIRMATORY SYNTAX
    # ================================================
    output$ui_mirt_syntax_guide <- renderUI({
      m_groups <- detected_mirt_groups()
      if (!is.null(m_groups)) {
        div(class = "alert alert-success", style = "font-size:0.88em; padding:12px; margin-bottom:12px; line-height:1.6;",
            tags$i(class = "fa-solid fa-wand-magic-sparkles", style = "margin-right:6px; color:#16a34a;"),
            tags$strong("Otomatis Terdeteksi: "),
            paste0("Sistem mendeteksi ", length(m_groups), " kelompok dimensi berdasarkan awalan kolom (",
                   paste(names(m_groups), collapse = ", "), "). Syntax di bawah telah dibuat otomatis."))
      } else {
        NULL
      }
    })

    cfa_syntax <- reactive({
      m_groups <- detected_mirt_groups()
      if (!is.null(m_groups)) {
        lines <- c()
        f_names <- paste0("F", 1:length(m_groups))
        for (i in seq_along(m_groups)) {
          grp_items <- paste(m_groups[[i]], collapse = ", ")
          lines <- c(lines, paste0(f_names[i], " = ", grp_items))
        }
        if (length(f_names) >= 2) {
          lines <- c(lines, paste0("COV = ", paste(f_names, collapse = "*")))
        }
        return(paste(lines, collapse = "\n"))
      } else {
        n_butir <- if (!is.null(shared$n_butir)) shared$n_butir else 10
        mid <- ceiling(n_butir / 2)
        return(paste0("F1 = 1-", mid, "\nF2 = ", (mid + 1), "-", n_butir, "\nCOV = F1*F2"))
      }
    })

    # Syntax Bifaktor: faktor umum G memuat SEMUA butir; faktor spesifik
    # S1..Sk masing-masing memuat sub-set butir (kovarian default 0 -> ortogonal)
    bif_syntax <- reactive({
      m_groups <- detected_mirt_groups()
      n_butir <- if (!is.null(shared$n_butir)) shared$n_butir else 10
      if (n_butir < 5) return(NULL)
      if (!is.null(m_groups) && length(m_groups) >= 2) {
        lines <- c(paste0("G = ", paste(seq_len(n_butir), collapse = ", ")))
        for (i in seq_along(m_groups)) {
          lines <- c(lines, paste0("S", i, " = ", paste(m_groups[[i]], collapse = ", ")))
        }
        return(paste(lines, collapse = "\n"))
      }
      mid <- floor(n_butir / 2)
      paste0("G = 1-", n_butir, "\nS1 = 1-", mid, "\nS2 = ", (mid + 1), "-", n_butir)
    })

    # Header panel syntax menyesuaikan jenis analisis
    output$ui_syntax_header <- renderUI({
      if (identical(input$jenis_analisis, "bifaktor")) {
        "Model Syntax Bifaktor IRT"
      } else {
        "Model Syntax Confirmatory MIRT"
      }
    })

    observeEvent(input$btn_auto_cfa_syntax, {
      syn <- cfa_syntax()
      updateTextAreaInput(session, "model_syntax", value = syn)
      showNotification("Sintaks model Confirmatory MIRT berhasil dibuat otomatis!", type = "message", duration = 3)
    })

    observeEvent(input$btn_auto_bf_syntax, {
      syn <- bif_syntax()
      if (is.null(syn)) {
        showNotification("Bifaktor membutuhkan minimal 5 butir, dengan minimal 2 faktor spesifik.",
                         type = "error", duration = 5)
        return()
      }
      updateTextAreaInput(session, "model_syntax", value = syn)
      showNotification("Sintaks model Bifaktor berhasil dibuat otomatis!", type = "message", duration = 3)
    })

    observe({
      req(input$jenis_analisis %in% c("confirmatory", "bifaktor"))
      if (is.null(input$model_syntax) || trimws(input$model_syntax) == "") {
        syn <- if (input$jenis_analisis == "bifaktor") bif_syntax() else cfa_syntax()
        if (!is.null(syn)) updateTextAreaInput(session, "model_syntax", value = syn)
      }
    })

    output$ui_preview_syntax <- renderUI({
      syntax <- input$model_syntax
      if (is.null(syntax) || trimws(syntax) == "") syntax <- "Belum ada syntax."
      mode_label <- if (identical(input$jenis_analisis, "bifaktor"))
        "Bifaktor IRT" else "Confirmatory MIRT"
      tagList(
        div(style = "background:#1e1e2e; color:#a6e3a1; padding:16px; border-radius:var(--radius-lg); font-family:var(--font-mono); font-size:0.88em; line-height:1.8; white-space:pre-wrap; border:1px solid #313244;", syntax),
        tags$br(),
        div(class = "alert alert-info", style = "font-size:0.85em;",
            tags$i(class = "fa-solid fa-circle-info", style = "margin-right:5px;"),
            paste0("Sintaks ini akan digunakan secara langsung untuk membuat model ",
                   mode_label, " pada tahap estimasi."))
      )
    })
    
    # ================================================
    # SAVE CONFIG
    # ================================================
    save_config <- function() {
      shared$jenis_analisis  <- input$jenis_analisis
      shared$jenis_data      <- input$jenis_data
      shared$metode_estimasi <- input$metode_estimasi
      shared$use_prior       <- input$use_prior
      shared$kriteria_model  <- c("AIC", "BIC", "LogLik")
      shared$technical       <- list(NCYCLES = if (!is.null(input$max_iter)) input$max_iter else 500)
      shared$selected_models <- input$selected_models
      shared$seed            <- input$seed

      # Konteks instrumen & ambang interpretasi kini diatur di halaman
      # Evaluasi Model (bagian "Konteks & Ambang Interpretasi") dan ditulis
      # langsung ke shared di modul tersebut; di sini tidak disentuh.

      # --- Reset field yang bergantung konteks (hindari state basi) ---
      shared$sifat_model        <- NULL
      shared$kombinasi_campuran <- NULL
      shared$butir_comp1        <- NULL
      shared$butir_comp2        <- NULL
      shared$butir_comp3        <- NULL
      shared$n_dimensi          <- NULL
      shared$model_syntax       <- NULL

      if (!is.null(input$jenis_analisis) &&
          input$jenis_analisis %in% c("exploratory", "confirmatory") &&
          !is.null(input$sifat_model)) {
        shared$sifat_model <- input$sifat_model
      }

      if (!is.null(input$jenis_data) && input$jenis_data == "campuran" &&
          length(komponen_terpilih()) >= 2) {
        labels <- komponen_terpilih()
        shared$kombinasi_campuran <- labels
        if (length(labels) > 0) {
          for (i in seq_along(labels))
            shared[[paste0("butir_comp", i)]] <- parse_butir_input(input[[paste0("butir_comp", i)]])
        }
      }

      if (!is.null(input$jenis_analisis)) {
        if (input$jenis_analisis == "exploratory" && !is.null(input$n_dimensi))
          shared$n_dimensi <- input$n_dimensi
        if (input$jenis_analisis %in% c("confirmatory", "bifaktor"))
          shared$model_syntax <- input$model_syntax
      }

      # --- Prior: setel ulang agar tidak menyisakan nilai lama ---
      if (isTRUE(input$use_prior)) {
        # 1. Prior Diskriminasi (a)
        if (isTRUE(input$jenis_analisis == "unidimensional")) {
          shared$prior_a <- c("lnorm", input$prior_a_par1, input$prior_a_par2)
        } else {
          # MIRT memakai Normal (antisipasi rotasi slope negatif), nilai dari input
          shared$prior_a <- c("norm", input$prior_a_par1, input$prior_a_par2)
        }
        # 2. Prior Difficulty (d)
        shared$prior_d <- c("norm", input$prior_d_par1, input$prior_d_par2)
        # 3. Prior Guessing & Upper (hanya bila nilainya tersedia)
        shared$prior_g <- if (!is.null(input$prior_g_par1) && !is.null(input$prior_g_par2))
          c("beta", input$prior_g_par1, input$prior_g_par2) else NULL
        shared$prior_u <- if (!is.null(input$prior_u_par1) && !is.null(input$prior_u_par2))
          c("beta", input$prior_u_par1, input$prior_u_par2) else NULL
      } else {
        shared$prior_a <- NULL
        shared$prior_d <- NULL
        shared$prior_g <- NULL
        shared$prior_u <- NULL
      }
    }
    
    # ================================================
    # AUTO-SAVE KONFIGURASI
    # ================================================
    # Simpan otomatis, tetapi di-debounce 400 ms agar tidak menulis ulang
    # shared pada setiap ketikan numeric (mengurangi churn).
    config_trigger <- shiny::debounce(reactive({
      list(input$jenis_analisis, input$jenis_data,
           input$sifat_model, input$n_dimensi,
           input$model_syntax, input$use_prior,
           input$prior_a_par1, input$prior_a_par2,
           input$prior_d_par1, input$prior_d_par2,
           input$prior_g_par1, input$prior_g_par2,
           input$prior_u_par1, input$prior_u_par2,
           input$selected_models, input$max_iter, input$seed)
    }), 400)

    observe({
      req(input$jenis_analisis, input$jenis_data)
      config_trigger()
      save_config()
    })

    # ================================================
    # WORKSPACE hook: simpan/muat konfigurasi (input)
    # ================================================
    ws_reg_save("konfigurasi", function() {
      list(
        jenis_analisis  = input$jenis_analisis,
        jenis_data      = input$jenis_data,
        sifat_model     = input$sifat_model,
        n_dimensi       = input$n_dimensi,
        metode_estimasi = input$metode_estimasi,
        use_prior       = input$use_prior,
        max_iter        = input$max_iter,
        seed            = input$seed,
        selected_models = input$selected_models,
        model_syntax    = input$model_syntax
      )
    })
    ws_reg_load("konfigurasi", function(st) {
      tryCatch(updateRadioButtons(session, "jenis_analisis", selected = st$jenis_analisis), error = function(e) NULL)
      tryCatch(updateSelectInput(session, "jenis_data", selected = st$jenis_data), error = function(e) NULL)
      if (!is.null(st$sifat_model))
        tryCatch(updateRadioButtons(session, "sifat_model", selected = st$sifat_model), error = function(e) NULL)
      if (!is.null(st$n_dimensi))
        tryCatch(updateNumericInput(session, "n_dimensi", value = st$n_dimensi), error = function(e) NULL)
      if (!is.null(st$metode_estimasi))
        tryCatch(updateSelectInput(session, "metode_estimasi", selected = st$metode_estimasi), error = function(e) NULL)
      tryCatch(shinyWidgets::updateSwitchInput(session, "use_prior", value = isTRUE(st$use_prior)), error = function(e) NULL)
      if (!is.null(st$max_iter))
        tryCatch(updateNumericInput(session, "max_iter", value = st$max_iter), error = function(e) NULL)
      if (!is.null(st$seed))
        tryCatch(updateNumericInput(session, "seed", value = st$seed), error = function(e) NULL)
      if (!is.null(st$selected_models))
        tryCatch(shinyWidgets::updateAwesomeCheckboxGroup(session, "selected_models", selected = st$selected_models), error = function(e) NULL)
      if (!is.null(st$model_syntax))
        tryCatch(updateTextAreaInput(session, "model_syntax", value = st$model_syntax), error = function(e) NULL)
    })

    # ================================================
    # ESTIMASI MODEL / PEMILIHAN MODEL
    # Kartu ini berada di halaman Konfigurasi (setelah Analysis
    # Configuration / pengaturan prior). Tombol menjalankan estimasi
    # (dipicu lewat shared$run_models_tick yang didengar modul Evaluasi)
    # lalu mengarahkan pengguna ke halaman Pemilihan Model & Asumsi.
    # ================================================
    observeEvent(input$fit_m2, {
      shared$fit_m2 <- isTRUE(input$fit_m2)
    }, ignoreInit = FALSE)

    observeEvent(input$btn_run, {
      shared$run_models_tick <- Sys.time()
      updateTabsetPanel(session = parent_session, inputId = "main_nav",
                        selected = "tab_evaluasi")
    }, ignoreInit = TRUE)

    output$ui_status_run <- renderUI({
      st <- shared$estimation_status
      if (isTRUE(st$done)) {
        n_ok <- st$n_ok %||% 0; n_fail <- st$n_fail %||% 0
        div(class = "alert alert-success", style = "font-size:0.85em; padding:8px 12px;",
            tags$i(class = "fa-solid fa-check-circle", style = "margin-right:5px;"),
            paste0(n_ok, " berhasil."), if (n_fail > 0) paste0(" ", n_fail, " gagal."))
      } else {
        div(style = "font-size:0.85em; color:var(--text-muted); font-style:italic;",
            "Tekan tombol untuk memulai.")
      }
    })

    # Bantuan: Kecocokan Model (M2) — ikut pindah bersama kartu estimasi
    observeEvent(input$help_fit_m2, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Kecocokan Model (M2)"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),
        tags$p(tags$strong("Kecocokan Model (M2)"), " adalah uji kecocokan model tambahan (di luar AIC/BIC). Jika diaktifkan, tabel perbandingan menampilkan kolom ",
               tags$strong("M2, p-value, CFI, TLI, SRMR, dan RMSEA"), theory_citation("Maydeu-Olivares & Joe, 2006; Hu & Bentler, 1999; Chalmers, 2012"), "."),
        tags$h6(tags$strong("Cara membaca (acuan umum)")),
        tags$ul(
          tags$li(tags$strong("RMSEA < 0,06"), " dan ", tags$strong("SRMR < 0,08"), " -> kecocokan baik."),
          tags$li(tags$strong("CFI / TLI >= 0,95"), " -> kecocokan baik (0,90 masih dapat diterima)."),
          tags$li(tags$strong("p-value M2 > 0,05"), " -> model tidak ditolak (cocok)."),
          tags$li("Nilai CFI/TLI ditampilkan apa adanya. Jika ", tags$strong("TLI > 1"),
                  " -> ini mengindikasikan ", tags$strong("overfit"), " (model terlalu kompleks relatif terhadap data).")
        ),
        tags$h6(tags$strong("Catatan")),
        tags$ul(
          tags$li("Backend memakai tipe ", tags$strong("C2"), " secara global: pada data dikotomus hasilnya identik dengan M2, sedangkan politomus & campuran juga didukung."),
          tags$li("Untuk MIRT dengan banyak dimensi, M2 dapat tidak tersedia (ditandai \"-\")."),
          tags$li("Perhitungan M2 lebih berat; aktifkan hanya bila diperlukan."),
          tags$li("Rekomendasi sistem tetap mengutamakan ", tags$strong("AIC"), ".")
        )
      ))
    })

    # ================================================
    # BANTUAN (modal) - tombol emoji di pojok kanan label
    # ================================================
    help_footer <- function() modalButton("Tutup")

    observeEvent(input$help_jenis_analisis, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Jenis Analisis"),
        size = "m", easyClose = TRUE, footer = help_footer(),
        tags$ul(
          tags$li(tags$strong("Unidimensional IRT"), " - satu dimensi kemampuan (theta). Paling umum untuk tes/angket tunggal."),
          tags$li(tags$strong("Exploratory MIRT"), " - mencari jumlah dimensi secara eksploratif (EFA). Tentukan jumlah dimensi."),
          tags$li(tags$strong("Confirmatory MIRT"), " - struktur faktor ditentukan lewat sintaks (mis. F1, F2, COV)."),
          tags$li(tags$strong("Bifaktor IRT"), " - satu faktor UMUM (G) memuat semua butir ditambah faktor SPESIFIK (S1, S2, ...) yang independen (ortogonal). Sesuai bila butir diukur oleh dimensi umum + sub-dimensi berbasis kelompok, mis. untuk menguji bias dimensi (essential unidimensionality). Struktur ditentukan lewat sintaks (G = 1-10; S1 = 1-5; S2 = 6-10).")
        ),
        tags$p("Pemilihan struktur harus mengikuti teori konstruk, pola muatan butir, dan bukti dimensionalitas",
               theory_citation("Lord, 1980; Reise, 2012; Chalmers, 2012"), ".")
      ))
    })

    observeEvent(input$help_jenis_data, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Jenis Data"),
        size = "m", easyClose = TRUE, footer = help_footer(),
        tags$ul(
          tags$li(tags$strong("Dikotomus"), " - jawaban 0/1 (benar/salah)."),
          tags$li(tags$strong("Politomus Ordered"), " - kategori berjenjang (mis. Likert 1-5)."),
          tags$li(tags$strong("Campuran"), " - gabungan dikotomus + politomus.")
        ),
        tags$p(style = "margin-bottom:0; color:var(--text-muted);",
               "Nilai default mengikuti hasil deteksi pada halaman Input Data."),
        tags$p("Pemilihan tipe data menentukan keluarga model dan parameter yang sah untuk diestimasi",
               theory_citation("Lord, 1980; Samejima, 1969; Muraki, 1992"), ".")
      ))
    })

    observeEvent(input$help_metode_estimasi, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Metode Estimasi Parameter Butir"),
        size = "l", easyClose = TRUE, footer = help_footer(),

        tags$p("Metode estimasi adalah ", tags$strong("cara komputer menghitung parameter butir"),
               " (daya beda a, kesulitan b/d, tebakan g, kelengahan u) dan kemampuan peserta (theta)."),
        tags$p("Semua metode mencari nilai parameter yang paling mungkin menghasilkan jawaban pada datamu. ",
               "Bedanya hanya pada ", tags$strong("algoritma perhitungannya"), ", bukan pada model yang dipakai."),

        tags$h6(tags$strong("EM (Expectation-Maximization)")),
        tags$ul(
          tags$li(tags$strong("Kapan dipakai:"), " unidimensional (1PL-4PL, GRM, GPCM, PCM) dan data pada umumnya."),
          tags$li(tags$strong("Kelebihan:"), " cepat, stabil, andal, paling jarang gagal. Menjadi standar/pilihan default."),
          tags$li(tags$strong("Kekurangan:"), " untuk MIRT multidimensi kurang fleksibel; standard error butuh perhitungan tambahan.")
        ),

        tags$h6(tags$strong("MHRM (Metropolis-Hastings Robbins-Monro)")),
        tags$ul(
          tags$li(tags$strong("Kapan dipakai:"), " MIRT (multidimensi), terutama saat EM sulit atau perlu standard error."),
          tags$li(tags$strong("Kelebihan:"), " mendukung MIRT lengkap dengan standard error; fleksibel."),
          tags$li(tags$strong("Kekurangan:"), " lebih berat/lambat; memakai bilangan acak sehingga hasil bisa sedikit berbeda tiap run (sebaiknya tetapkan Seed).")
        ),

        tags$h6(tags$strong("QMCEM (Quasi-Monte Carlo EM)")),
        tags$ul(
          tags$li(tags$strong("Kapan dipakai:"), " MIRT dengan beberapa dimensi; pilihan default aplikasi untuk MIRT."),
          tags$li(tags$strong("Kelebihan:"), " lebih stabil dan lebih konsisten (deterministik) dibanding MHRM; baik untuk dimensi lebih banyak."),
          tags$li(tags$strong("Kekurangan:"), " lebih berat daripada EM biasa; standard error juga butuh perhitungan tambahan.")
        ),

        tags$div(class = "alert alert-info", style = "margin-bottom:0;",
          tags$strong("Ringkasan:"), " Unidimensional -> gunakan ", tags$strong("EM"),
          ". MIRT -> gunakan ", tags$strong("QMCEM"), " (default) atau ", tags$strong("MHRM"),
          " bila memerlukan standard error."
        ),
        tags$p("Pilihan algoritme memengaruhi pendekatan komputasi dan konvergensi, bukan definisi substantif konstruk yang diukur",
               theory_citation("Bock & Aitkin, 1981; Cai, 2010; Chalmers, 2012"), ".")
      ))
    })

    observeEvent(input$help_prior, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Prior Parameter"),
        size = "l", easyClose = TRUE, footer = help_footer(),

        tags$h6(tags$strong("Apa itu prior?")),
        tags$p("Prior adalah ", tags$strong("dugaan awal (keyakinan Bayes)"),
               " tentang nilai parameter sebelum melihat data. Estimasi IRT menggabungkan ",
               tags$strong("data + prior"), ", sehingga parameter menjadi lebih ",
               tags$strong("stabil dan wajar"), "."),
        tags$p("Tanpa prior, parameter diestimasi murni dari data. Dengan prior, nilai ekstrem 'ditarik' ",
               "ke rentang yang lebih masuk akal (", tags$strong("regularisasi"), ")."),

        tags$h6(tags$strong("Kapan sebaiknya diaktifkan?")),
        tags$ul(
          tags$li("Sampel kecil (mis. n < 200) sehingga estimasi rawan goyah."),
          tags$li("Muncul ", tags$strong("Heywood case"), " (mis. daya beda a sangat besar/negatif, kesulitan d sangat ekstrem)."),
          tags$li("Model kompleks (3PL/4PL, politomus, MIRT) yang parameternya banyak."),
          tags$li("Model gagal konvergen atau hasil tidak stabil.")
        ),

        tags$h6(tags$strong("Efek kekuatan prior")),
        tags$ul(
          tags$li(tags$strong("Terlalu longgar"), " (sd besar) - hampir tak berpengaruh, risiko overfitting."),
          tags$li(tags$strong("Terlalu ketat"), " (sd kecil) - data 'tertutupi', sifat asli item bisa hilang."),
          tags$li(tags$strong("Seimbang"), " - estimasi stabil tetapi tetap mengikuti pola data.")
        ),

        tags$h6(tags$strong("Parameter & distribusinya")),
        tags$ul(
          tags$li(tags$strong("Diskriminasi (a)"), " - Log-Normal untuk unidimensional (menjamin a positif), Normal untuk MIRT."),
          tags$li(tags$strong("Kesulitan (d)"), " - Normal. Catatan: mirt memakai intersep d, dengan hubungan d = -a * b."),
          tags$li(tags$strong("Tebakan (g)"), " - Beta (hanya model 3PL/4PL)."),
          tags$li(tags$strong("Kelengahan / inattention (u)"), " - Beta (hanya model 4PL).")
        ),

        tags$h6(tags$strong("Contoh konkret")),
        tags$ul(
          tags$li(tags$strong("a ~ lnorm(0.4, 0.3)"), " - daya beda khas sekitar 1,2-1,8; nilai ekstrem ditarik moderat."),
          tags$li(tags$strong("d ~ norm(0, 2)"), " - kesulitan tersebar di sekitar 0, ~95% di antara -4 dan +4."),
          tags$li(tags$strong("g ~ beta(5, 20)"), " - peluang tebak khas ~0,20 (cocok untuk pilihan ganda 4 opsi)."),
          tags$li(tags$strong("u ~ beta(20, 2)"), " - batas atas khas ~0,91 (kelengahan kecil ~9% pada peserta berkemampuan tinggi).")
        ),
        tags$div(class = "alert alert-info", style = "margin-bottom:0;",
          tags$strong("Skenario belajar:"), " n = 150, model 3PL. Tanpa prior, a dan g bisa ekstrem ",
          "(mis. a = 6 atau g = 0,6). Aktifkan prior -> a ~ lnorm(0.4, 0.3) dan g ~ beta(5, 20) ",
          "-> estimasi jadi lebih stabil dan realistis."
        ),
        tags$p(style = "margin-top:10px; margin-bottom:0; color:var(--text-muted);",
               "Jika toggle dimatikan, prior lama otomatis dibersihkan (tidak menyisakan nilai sebelumnya)."),
        tags$p("Penggunaan prior adalah regularisasi Bayesian: bermanfaat untuk stabilitas, tetapi harus cukup longgar agar data tetap berperan",
               theory_citation("Fox, 2010; Chalmers, 2012"), ".")
      ))
    })

    observeEvent(input$help_komputasi, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Komputasi"),
        size = "l", easyClose = TRUE, footer = help_footer(),

        tags$p("Bagian ini berisi ", tags$strong("pengaturan teknis perhitungan"),
               ". Nilainya tidak mengubah model atau jenis data, hanya cara komputer menghitungnya."),

        tags$h6(tags$strong("Maks Iterasi")),
        tags$p("IRT menghitung parameter secara bertahap (berulang/iterasi) sampai hasilnya ",
               tags$strong("stabil (konvergen)"), ". Nilai ini adalah ", tags$strong("batas maksimum"), " berapa kali perhitungan boleh diulang."),
        tags$ul(
          tags$li(tags$strong("Kapan dinaikkan:"), " bila muncul pesan model ", tags$strong("belum konvergen"), " atau estimasi berhenti sebelum stabil (mis. naikkan dari 500 ke 1000 atau 2000)."),
          tags$li(tags$strong("Kelebihan nilai besar:"), " memberi kesempatan lebih banyak agar estimasi benar-benar stabil."),
          tags$li(tags$strong("Kekurangan nilai besar:"), " waktu perhitungan jadi lebih lama."),
          tags$li(tags$strong("Nilai terlalu kecil:"), " perhitungan berhenti sebelum stabil sehingga hasil bisa kurang akurat."),
          tags$li("Untuk kebanyakan kasus, nilai default ", tags$strong("500"), " sudah memadai.")
        ),

        tags$h6(tags$strong("Seed")),
        tags$p("Seed adalah ", tags$strong("angka awal untuk operasi acak"),
               ". Beberapa metode estimasi (mis. MHRM, QMCEM) memakai bilangan acak saat menghitung."),
        tags$ul(
          tags$li(tags$strong("Kegunaan:"), " menjamin ", tags$strong("hasil yang sama"), " bila analisis dijalankan ulang (reproduksibilitas)."),
          tags$li(tags$strong("Penting untuk:"), " laporan/skripsi, agar hasil bisa direproduksi orang lain."),
          tags$li(tags$strong("Catatan:"), " seed tidak memengaruhi kualitas estimasi, hanya konsistensi hasil."),
          tags$li("Saran: biarkan nilai default, atau gunakan angka tetap pilihanmu.")
        ),

        tags$div(class = "alert alert-info", style = "margin-bottom:0;",
          tags$strong("Contoh:"), " model belum konvergen pada iterasi 500 -> naikkan Maks Iterasi ke 1000, ",
          "dan biarkan Seed tetap agar hasil dapat direproduksi."
        ),
        tags$p("Pencatatan seed dan pengaturan iterasi adalah bagian dari praktik komputasi yang dapat direproduksi",
               theory_citation("Peng, 2011; Chalmers, 2012"), ".")
      ))
    })

    observeEvent(input$help_model_compare, {
      showModal(modalDialog(
        title = tagList(guide_icon(), " Panduan Pemilihan Model IRT"),
        size = "l", easyClose = TRUE, footer = help_footer(),

        tags$h6(tags$strong("\U0001F3AF Gambaran Umum")),
        tags$p("Fitur ini memungkinkan kamu mengestimasi dan membandingkan beberapa model IRT sekaligus. Sistem dilengkapi fitur ",
               tags$strong("DSS (Decision Support System)"),
               " yang akan merekomendasikan model terbaik secara otomatis berdasarkan kecocokan data."),

        tags$h6(tags$strong("\u2699\uFE0F Sumber Daftar Model")),
        tags$p("Daftar model yang muncul disesuaikan otomatis dengan ", tags$strong("Jenis Data"),
               " yang kamu pilih di panel kiri:"),
        tags$ul(
          tags$li(tags$strong("Dikotomus (0/1):"), " 1PL (Rasch), 2PL, 3PL, 4PL."),
          tags$li(tags$strong("Politomus (Skala/Gradasi):"), " PCM, GRM, GPCM."),
          tags$li(tags$strong("Data Campuran:"), " Model disesuaikan per komponen soal (misal: PG + Uraian).")
        ),

        tags$h6(tags$strong("\u2611\uFE0F Memilih Model")),
        tags$ul(
          tags$li(tags$strong("Centang"), " (\u2713): Model akan dihitung dan dimasukkan ke tabel perbandingan."),
          tags$li(tags$strong("Kosongkan"), " (\u2610): Model diabaikan untuk mempercepat proses estimasi."),
          tags$li("Gunakan tombol ", tags$strong("Pilih Semua"), " atau ", tags$strong("Kosongkan"), " untuk efisiensi."),
          tags$li("Tidak perlu mencentang semua model. Hapus centang pada model yang tidak kamu butuhkan agar prosesnya lebih cepat.")
        ),

        tags$h6(tags$strong("\U0001F500 Opsi Data Campuran")),
        tags$p("Jika instrumenmu menggabungkan soal Pilihan Ganda dan Uraian:"),
        tags$ul(
          tags$li(tags$strong("Mode Ringkas (Default):"), " Mengombinasikan model utama secara efisien tanpa membebani komputasi."),
          tags$li(tags$strong("Semua Kombinasi (Lebih Lambat):"), " Menghitung seluruh permutasi model antar-komponen (bisa menghasilkan puluhan kombinasi).")
        ),
        tags$p("Pemilihan model perlu mempertimbangkan kecocokan empiris sekaligus kesesuaian substantif dan parsimoni",
               theory_citation("Maydeu-Olivares, 2013; Chalmers, 2012; Susanto & Retnawati, 2023"), ".")
      ))
    })

  })
}