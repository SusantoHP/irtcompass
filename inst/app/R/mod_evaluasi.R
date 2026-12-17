# ================================================================
# 3S IRT - mod_evaluasi.R
# Halaman Evaluasi Model dan Pemeriksaan Asumsi
# REVISI: Menggunakan Master Function Terpadu dari global.R
# ================================================================

mod_evaluasi_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(
      class = "sci-layout",
      
      # ===========================================
      # SIDEBAR KIRI: KONTROL
      # ===========================================
      div(
        class = "sci-sidebar",
        
        # --- Ringkasan Konfigurasi ---
        div(
          class = "sci-section",
          div(class = "sci-section-title", "KONFIGURASI AKTIF"),
          uiOutput(ns("ui_config_summary"))
        ),
        
        # --- Pemeriksaan Asumsi ---
        conditionalPanel(
          condition = paste0("output['", ns("estimation_done"), "']"),
          div(
            class = "sci-section",
            div(class = "sci-section-title", "PEMERIKSAAN ASUMSI"),
            
            uiOutput(ns("ui_btn_unidim")),
            
            div(
              style = "display:flex; justify-content:space-between; align-items:center; gap:8px; margin-bottom:6px;",
              tags$label(class = "control-label", style = "margin-bottom:0;", "Metode Independensi Lokal"),
              actionButton(ns("help_ld_method"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
            ),
            selectInput(
              ns("metode_ld"), label = NULL,
              choices = c("Yen's Q3" = "Q3", "LD Chi-Square" = "LD"),
              selected = "Q3", width = "100%"
            ),
            actionButton(
              ns("btn_run_ld"),
              label = tagList(
                tags$i(class = "fa-solid fa-search", style = "margin-right:5px;"),
                "Cek Independensi Lokal"
              ),
              class = "btn btn-outline-primary btn-block"
            )
          )
        )
      ),
      
      # ===========================================
      # PANEL KANAN: OUTPUT
      # ===========================================
      div(
        class = "sci-main",
        
        tags$div(
          class = "section-title",
          tags$i(class = "fa-solid fa-flask"),
          "Pemilihan Model dan Pemeriksaan Asumsi"
        ),
        
        uiOutput(ns("ui_output_area"))
      )
    )
  )
}

# ================================================================
# SERVER
# ================================================================
mod_evaluasi_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ------------------------------------------------
    # Reactive values
    # ------------------------------------------------
    rv <- reactiveValues(
      estimation_done = FALSE,
      all_models      = list(),
      comparison_df   = NULL,
      recommended     = NULL,
      active_model    = NULL,
      active_name     = NULL,
      unidim_results  = NULL,
      ld_results      = NULL,
      m2_results      = list()
    )
    
    output$estimation_done <- reactive({ rv$estimation_done })
    outputOptions(output, "estimation_done", suspendWhenHidden = FALSE)
    
    # ------------------------------------------------
    # Helper: fit satu model (SUPER RINGKAS & CANGGIH)
    # ------------------------------------------------
    fit_one_model <- function(data, model_name, jenis_analisis, jenis_data,
                              sifat_model, use_prior, prior_a, prior_d,
                              prior_g, prior_u, method, technical,
                              model_syntax = NULL, n_dimensi = NULL,
                              butir_comp1 = NULL, butir_comp2 = NULL,
                              butir_comp3 = NULL, kombinasi_campuran = NULL) {
      
      tryCatch({
        
        # 1. TENTUKAN INTERACTION (Kompensatori vs Non-Kompensatori)
        inter_val <- if (!is.null(sifat_model) && sifat_model == "noncompensatory") {
          "non-kompensatori" 
        } else {
          "kompensatori"
        }
        
        # 2. BANGUN ARRAY ITEMTYPES
        n_items <- ncol(data)
        final_itemtypes <- rep("2PL", n_items) # default aman
        
        if (jenis_data == "dikotomus") {
          final_itemtypes <- rep(model_name, n_items)
        } 
        else if (jenis_data == "poly_ordered") {
          tm <- c("PCM"="PCM", "GPCM"="gpcm", "GRM"="graded")
          final_itemtypes <- rep(tm[model_name], n_items)
        } 
        else if (jenis_data == "campuran") {
          parts <- trimws(unlist(strsplit(model_name, "\\+")))
          tm <- c("1PL"="Rasch", "2PL"="2PL", "3PL"="3PL", "4PL"="4PL",
                  "PCM"="PCM", "GPCM"="gpcm", "GRM"="graded",
                  "PC2PL"="PC2PL", "PC3PL"="PC3PL")
          comps <- list(butir_comp1, butir_comp2, butir_comp3)
          
          for (k in seq_along(parts)) {
            if (k <= length(comps) && !is.null(comps[[k]]) && length(comps[[k]]) > 0) {
              mapped <- tm[parts[k]]
              if (!is.na(mapped)) final_itemtypes[comps[[k]]] <- mapped
            }
          }
        }
        
        # 3. ROUTING KE MASTER FUNCTION DI GLOBAL.R
        if (jenis_analisis == "unidimensional") {
          return(fit_irt_unidim(
            data = data, itemtypes = final_itemtypes, 
            use_prior = use_prior, prior_a = prior_a, prior_d = prior_d, 
            prior_g = prior_g, prior_u = prior_u, 
            method = method, technical = technical
          ))
        } 
        else if (jenis_analisis == "exploratory") {
          n_dim <- if (!is.null(n_dimensi)) as.numeric(n_dimensi) else 2
          return(fit_irt_multidim(
            data = data, model = n_dim, mode = "eksploratori", 
            interaction = inter_val, itemtypes = final_itemtypes,
            use_prior = use_prior, prior_a = prior_a, prior_d = prior_d, 
            prior_g = prior_g, prior_u = prior_u, 
            method = method, SE = FALSE, technical = technical
          ))
        } 
        else if (jenis_analisis == "confirmatory") {
          if (is.null(model_syntax) || trimws(model_syntax) == "") stop("Syntax CFA kosong.")
          return(fit_irt_multidim(
            data = data, model = model_syntax, mode = "konfirmatori", 
            interaction = inter_val, itemtypes = final_itemtypes,
            use_prior = use_prior, prior_a = prior_a, prior_d = prior_d, 
            prior_g = prior_g, prior_u = prior_u, 
            method = method, SE = TRUE, technical = technical
          ))
        }
        else if (jenis_analisis == "bifaktor") {
          if (is.null(model_syntax) || trimws(model_syntax) == "") stop("Syntax Bifaktor kosong.")
          # Bifaktor selalu kompensatori: G (faktor umum) + S1..Sk (spesifik,
          # ortogonal). SE=TRUE agar theta/SIF/ELP bisa dihitung.
          # TOL dilonggarkan (0.01): model bifaktor terkenal sangat lambat
          # konvergen di EM; TOL default mirt membuat estimator berhenti
          # di iterasi maksimum tanpa konvergen.
          return(fit_irt_multidim(
            data = data, model = model_syntax, mode = "konfirmatori",
            interaction = "kompensatori", itemtypes = final_itemtypes,
            use_prior = use_prior, prior_a = prior_a, prior_d = prior_d,
            prior_g = prior_g, prior_u = prior_u,
            method = method, SE = TRUE, TOL = 0.01, technical = technical
          ))
        }
        
      }, error = function(e) {
        return(list(error = TRUE, message = e$message, model_name = model_name))
      })
    }
    
    # ------------------------------------------------
    # Helper: buat tabel perbandingan
    # ------------------------------------------------
    build_comparison <- function(all_models) {
      if (length(all_models) == 0) return(NULL)
      results <- data.frame(Model = character(), LogLik = numeric(),
                            AIC = numeric(), BIC = numeric(), Status = character(),
                            stringsAsFactors = FALSE)
      for (name in names(all_models)) {
        mod <- all_models[[name]]
        row <- NULL
        if (!(is.list(mod) && !is.null(mod$error))) {
          row <- tryCatch({
            data.frame(
              Model = name,
              LogLik = round(mod@Fit$logLik, 2),
              AIC = round(mod@Fit$AIC, 2),
              BIC = round(mod@Fit$BIC, 2),
              Status = "",
              stringsAsFactors = FALSE)
          }, error = function(e) NULL)
        }
        if (is.null(row)) {
          row <- data.frame(
            Model = name, LogLik = NA_real_, AIC = NA_real_, BIC = NA_real_,
            Status = "Gagal Konvergen", stringsAsFactors = FALSE)
        }
        results <- rbind(results, row)
      }
      if (nrow(results) == 0) return(NULL)
      ok <- is.finite(results$AIC)
      results$Delta_AIC <- if (any(ok)) round(results$AIC - min(results$AIC[ok]), 2) else NA_real_
      results$Delta_BIC <- if (any(ok)) round(results$BIC - min(results$BIC[ok]), 2) else NA_real_
      best <- if (any(ok)) results$Model[which.min(results$AIC)] else NA_character_
      results$Status[ok] <- ""
      if (!is.na(best)) results$Status[results$Model == best] <- "\U00002B50 Rekomendasi"
      results <- results[order(results$AIC, na.last = TRUE), , drop = FALSE]
      attr(results, "recommended") <- if (is.na(best)) NULL else best
      return(results)
    }
    
    # ------------------------------------------------
    # Ringkasan Konfigurasi (sidebar)
    # ------------------------------------------------
    output$ui_config_summary <- renderUI({
      make_row <- function(label, value) {
        div(style = "display:flex; justify-content:space-between; padding:4px 0; font-size:0.82em;",
            tags$span(style = "color:var(--text-muted);", label),
            tags$span(style = "font-weight:600; color:var(--text-primary);", value))
      }
      
      ja <- if (!is.null(shared$jenis_analisis)) {
        switch(shared$jenis_analisis,
               "unidimensional" = "Unidimensional IRT",
               "exploratory" = "Exploratory MIRT",
               "confirmatory" = "Confirmatory MIRT",
               "bifaktor" = "Bifaktor IRT",
               "-")
      } else "-"
      
      sifat <- "-"
      if (!is.null(shared$sifat_model)) {
        sifat <- if (shared$sifat_model %in% c("compensatory", "kompensatori")) "Compensatory" else "Noncompensatory"
      }
      
      jd <- if (!is.null(shared$jenis_data)) {
        switch(shared$jenis_data,
               "dikotomus" = "Dikotomus",
               "poly_ordered" = "Politomus Ordered",
               "poly_nominal" = "Politomus Nominal",
               "campuran" = "Campuran",
               "-")
      } else "-"
      
      me <- if (!is.null(shared$metode_estimasi)) shared$metode_estimasi else "-"
      prior_lbl <- if (!is.null(shared$use_prior) && shared$use_prior) "Aktif" else "Nonaktif"
      n_models <- if (!is.null(shared$selected_models)) length(shared$selected_models) else 0
      iter <- if (!is.null(shared$technical$NCYCLES)) shared$technical$NCYCLES else 500
      
      if (is.null(shared$jenis_analisis) && is.null(shared$jenis_data)) {
        return(div(style = "font-size:0.82em; color:var(--text-muted); font-style:italic; padding:4px 0;",
                   tags$i(class = "fa-solid fa-circle-info", style = "margin-right:4px;"),
                   "Belum ada konfigurasi. Atur di halaman Konfigurasi."))
      }
      
      tagList(
        make_row("Analisis", ja),
        if (sifat != "-") make_row("Sifat", sifat),
        make_row("Data", jd),
        make_row("Estimasi", me),
        make_row("Prior", prior_lbl),
        make_row("Model", paste0(n_models, " model")),
        make_row("Iterasi", iter)
      )
    })
    
    # ------------------------------------------------
    # JALANKAN PEMILIHAN MODEL (dipicu tombol di halaman Konfigurasi;
    # setelah ditekan pengguna langsung diarahkan ke halaman ini)
    # ------------------------------------------------
    run_model_selection <- function() {
      if (is.null(shared$raw_data)) {
        showNotification("Data belum diunggah. Silakan unggah data di halaman Input Data.", type = "error", duration = 5)
        return()
      }
      if (is.null(shared$selected_models) || length(shared$selected_models) == 0) {
        showNotification("Belum ada model yang dipilih. Centang model di halaman Konfigurasi.", type = "error", duration = 5)
        return()
      }
      
      data <- shared$raw_data
      model_names <- shared$selected_models

      # Reproduksibilitas: terapkan seed yang dipilih pengguna sekali per run.
      if (!is.null(shared$seed)) set.seed(shared$seed)

      withProgress(message = "Mengestimasi model...", value = 0, {
        all_models <- list()
        n_models <- length(model_names)
        for (i in seq_along(model_names)) {
          mn <- model_names[i]
          incProgress(1/n_models, detail = paste0(i, "/", n_models, ": ", mn))
          result <- fit_one_model(
            data = data, model_name = mn,
            jenis_analisis = shared$jenis_analisis, jenis_data = shared$jenis_data,
            sifat_model = shared$sifat_model, use_prior = shared$use_prior,
            prior_a = shared$prior_a, prior_d = shared$prior_d,
            prior_g = shared$prior_g, prior_u = shared$prior_u,
            method = shared$metode_estimasi, technical = shared$technical,
            model_syntax = shared$model_syntax, n_dimensi = shared$n_dimensi,
            butir_comp1 = shared$butir_comp1, butir_comp2 = shared$butir_comp2,
            butir_comp3 = shared$butir_comp3, kombinasi_campuran = shared$kombinasi_campuran)
          all_models[[mn]] <- result
        }
        rv$all_models <- all_models
        shared$all_models <- all_models
        comp <- build_comparison(all_models)
        rv$comparison_df <- comp
        shared$model_comparison <- comp
        if (!is.null(comp)) {
          rec <- attr(comp, "recommended")
          rv$recommended <- rec
          shared$recommended_model <- rec
          if (!is.null(rec) && !is.null(all_models[[rec]]) &&
              !(is.list(all_models[[rec]]) && !is.null(all_models[[rec]]$error))) {
            rv$active_name <- rec
            rv$active_model <- all_models[[rec]]
            shared$active_model_name <- rec
            shared$active_model_obj <- all_models[[rec]]
            rv$ld_results <- NULL
            shared$ld_results <- NULL
          } else {
            rv$active_name <- NULL
            rv$active_model <- NULL
            shared$active_model_name <- NULL
            shared$active_model_obj <- NULL
          }
        }
        rv$estimation_done <- TRUE
      })
      if (isTRUE(shared$fit_m2)) compute_m2()
      # Status ringkas agar kartu Model Estimation di halaman Konfigurasi
      # bisa menampilkan berapa model yang berhasil/gagal.
      n_ok_now <- sum(vapply(rv$all_models, function(m)
        !(is.list(m) && !is.null(m$error)), logical(1)))
      shared$estimation_status <- list(
        done = TRUE, n_ok = n_ok_now,
        n_fail = length(rv$all_models) - n_ok_now)
      showNotification("Estimasi selesai!", type = "message", duration = 3)
      tryCatch({
        ws_autosave(shared, "estimasi")
        shared$sesi_autosave_tick <- Sys.time()
      }, error = function(e) NULL)
    }

    # Dipicu oleh tombol "Jalankan Pemilihan Model" di halaman Konfigurasi
    observeEvent(shared$run_models_tick, {
      run_model_selection()
    }, ignoreInit = TRUE)

    # ------------------------------------------------
    # Kecocokan Model (M2 / C2)
    # ------------------------------------------------
    # Standar default GLOBAL: selalu gunakan C2.
    #   - Dikotomus: C2 identik dengan M2.
    #   - Politomus: C2 optimal.
    #   - Campuran : C2 bekerja lancar (tidak crash).
    compute_m2 <- function() {
      models <- rv$all_models
      if (length(models) == 0) return(invisible())
      mtype <- "C2"
      res <- list()
      withProgress(message = "Menghitung kecocokan model (M2)...", value = 0, {
        n <- length(models)
        for (i in seq_along(models)) {
          nm <- names(models)[i]
          incProgress(1 / n, detail = nm)
          mod <- models[[nm]]
          if (is.list(mod) && !is.null(mod$error)) next
          res[[nm]] <- tryCatch({
            g <- mirt::M2(mod, type = mtype)
            list(M2 = g$M2, p = g$p, CFI = g$CFI, TLI = g$TLI,
                 SRMR = g$SRMSR, RMSEA = g$RMSEA)
          }, error = function(e) NULL)
        }
      })
      rv$m2_results <- res
    }

    observeEvent(shared$fit_m2, {
      if (isTRUE(shared$fit_m2) && length(rv$all_models) > 0) compute_m2()
    }, ignoreInit = TRUE)

    # ------------------------------------------------
    # Sitasi ringkas untuk seluruh modal teori halaman Model (pola SEMCompass:
    # sitasi sebaris di dalam teks; daftar referensi lengkap di halaman Referensi)
    # ------------------------------------------------
    theory_citation <- function(text) {
      tags$span(style = "font-size:0.88em; color:var(--text-muted); font-style:italic;", paste0(" (", text, ")"))
    }

    # (Modal bantuan Kecocokan Model (M2) ikut dipindah ke halaman
    #  Konfigurasi bersama kartu Estimasi Model.)

    # Bantuan: Istilah/definisi metrik perbandingan model
    observeEvent(input$help_compare_interp, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Istilah dalam Perbandingan Model"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),
        tags$p("Penjelasan singkat metrik yang ditampilkan pada tabel perbandingan model", theory_citation("Akaike, 1974; Schwarz, 1978; Maydeu-Olivares & Joe, 2006"), "."),

        tags$h6(tags$strong("Log-Likelihood (LogLik)")),
        tags$ul(
          tags$li("Ukuran kecocokan model berdasarkan probabilitas respons yang teramati; nilainya adalah logaritma dari likelihood model."),
          tags$li("Semakin besar (mendekati nol) semakin baik, tetapi LogLik selalu meningkat bila parameter ditambah. Karena itu LogLik tidak dipakai langsung untuk memilih model, melainkan menjadi dasar AIC dan BIC.")
        ),

        tags$h6(tags$strong("AIC (Akaike Information Criterion)")),
        tags$ul(
          tags$li("AIC = -2 LogLik + 2k, dengan k = jumlah parameter bebas."),
          tags$li("Menyeimbangkan kecocokan data dan kompleksitas model; ", tags$strong("semakin kecil semakin baik.")),
          tags$li("Selisih AIC < 2 antar model dianggap praktis setara; selisih > 10 menunjukkan perbedaan dukungan yang kuat.")
        ),

        tags$h6(tags$strong("BIC (Bayesian Information Criterion)")),
        tags$ul(
          tags$li("BIC = -2 LogLik + k ln(N), dengan N = jumlah observasi/responden."),
          tags$li("Semakin kecil semakin baik. BIC memberi penalti kompleksitas lebih besar daripada AIC, sehingga cenderung memilih model yang lebih sederhana.")
        ),

        tags$h6(tags$strong("M2 / C2 (Kecocokan Model Mutlak)")),
        tags$ul(
          tags$li("Statistik uji kecocokan berbasis informasi terbatas untuk model IRT; pada data dikotomus C2 identik dengan M2."),
          tags$li(tags$strong("p-value > 0,05"), " -> model tidak ditolak (cocok). Nilai p sangat sensitif terhadap jumlah sampel.")
        ),

        tags$h6(tags$strong("CFI, TLI, SRMR, dan RMSEA")),
        tags$ul(
          tags$li(tags$strong("CFI & TLI"), " (indeks kecocokan komparatif): ", tags$strong(">= 0,95"), " baik; 0,90 masih dapat diterima. TLI > 1 dapat mengindikasikan overfit."),
          tags$li(tags$strong("SRMR"), " (residual terstandardisasi): ", tags$strong("< 0,08"), " menandakan kecocokan baik."),
          tags$li(tags$strong("RMSEA"), " (error aproksimasi): ", tags$strong("< 0,06"), " menandakan kecocokan baik.")
        )
      ))
    })

    # Interpretasi hasil perbandingan model (ditampilkan di bawah tabel).
    # Karakteristik mengikuti pola SEMCompass: kalimat formal dwibahasa
    # dengan vonis, bukti numerik, dan kriteria yang menyatu dalam kalimat;
    # angka diformat seturut locale (desimal koma untuk Bahasa Indonesia).
    build_compare_interp <- function() {
      df <- rv$comparison_df
      if (is.null(df) || nrow(df) == 0) return(NULL)

      if (!is.null(shared$selected_models) && length(shared$selected_models) > 0) {
        df <- df[df$Model %in% shared$selected_models, , drop = FALSE]
      }
      if (nrow(df) == 0) return(NULL)

      df <- df[is.finite(df$AIC), , drop = FALSE]
      if (nrow(df) == 0) return(NULL)

      l_e <- lang_now(shared)
      tt2 <- function(id_txt, en_txt) if (identical(l_e, "en")) en_txt else id_txt
      fmt <- function(x, d = 2) if (is.null(x) || length(x) == 0 || !is.finite(x)) "-" else formatC(x, format = "f", digits = d)
      fmtl <- function(x, d = 3) {
        if (is.null(x) || length(x) == 0 || !is.finite(x)) return("-")
        s <- formatC(as.numeric(x), format = "f", digits = d)
        if (identical(l_e, "en")) s else gsub(".", ",", s, fixed = TRUE)
      }
      fmtpl <- function(p) {
        if (is.null(p) || length(p) == 0 || !is.finite(p)) return("-")
        if (p < 0.001) tt2("< 0,001", "< 0.001") else fmtl(p, 3)
      }

      best <- df$Model[which.min(df$AIC)]
      dAIC <- df$AIC - min(df$AIC)
      dBIC <- df$BIC - min(df$BIC)
      best_row <- df[df$Model == best, , drop = FALSE][1, ]
      tied <- df$Model[df$Model != best & (dAIC < 2 | dBIC < 2)]

      jenis_label <- switch(shared$jenis_data %||% "",
        dikotomus = tt2("data dikotomus", "dichotomous data"),
        poly_ordered = tt2("data politomus ordinal", "ordered polytomous data"),
        campuran = tt2("data campuran (dikotomus dan politomus)", "mixed-format data (dichotomous and polytomous)"),
        tt2("struktur data yang dianalisis", "the analysed data structure"))
      mode_label <- switch(shared$jenis_analisis %||% "",
        unidimensional = tt2("mode unidimensi", "unidimensional mode"),
        exploratory = tt2("mode eksploratori multidimensi", "multidimensional exploratory mode"),
        confirmatory = tt2("mode konfirmatori multidimensi", "multidimensional confirmatory mode"),
        bifaktor = tt2("mode bifaktor", "bifactor mode"),
        tt2("konfigurasi analisis aktif", "the active analysis configuration"))
      prior_clause <- if (isTRUE(shared$use_prior))
        tt2(" yang diestimasi dengan prior konjugat sebagaimana ditetapkan pada halaman Konfigurasi",
            " estimated with conjugate priors as specified on the Configuration page") else ""

      parts <- list(
        tags$h6(tags$strong(tt2("Pemilihan Model", "Model Selection"))),
        tags$p(style = "margin-bottom:8px;",
               paste0(tt2("Perbandingan dilakukan atas ", "Comparison was conducted over "),
                      fmtl(nrow(df), 0),
                      tt2(" model kandidat untuk ", " candidate models fitted to "),
                      jenis_label, tt2(" dalam ", " under "), mode_label, prior_clause, ". "),
               tt2("Model terpilih adalah ", "The selected model is "),
               tags$strong(best),
               paste0(" (AIC = ", fmtl(best_row$AIC, 2),
                      "; BIC = ", fmtl(best_row$BIC, 2), "), ",
                      tt2("yang memiliki nilai AIC terendah di antara kandidat yang berhasil diestimasi. Berdasarkan kriteria informasi (Burnham & Anderson, 2004), nilai AIC terendah menunjukkan keseimbangan yang paling baik antara kecocokan empiris dan kompleksitas model.",
                          "which has the lowest AIC among the successfully estimated candidates. By information criteria (Burnham & Anderson, 2004), the lowest AIC indicates the best balance between empirical fit and model complexity.")))
      )

      if (length(tied) > 0) {
        parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
          paste0(tt2("Model ", "Models "),
                 paste(tied, collapse = ", "),
                 tt2(" memiliki selisih AIC/BIC terhadap model terpilih kurang dari 2, sehingga berdasarkan konvensi Burnham dan Anderson (2004) model-model tersebut memperoleh dukungan empiris yang setara dan layak dipertimbangkan sebagai alternatif yang sahih.",
                     " differ from the selected model by less than 2 AIC/BIC units, so by the Burnham and Anderson (2004) convention they receive essentially equal empirical support and remain legitimate alternatives.")))
      }

      parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
        tt2("Model ", "Model "), tags$strong(best),
        tt2(" ditetapkan sebagai model aktif untuk pemeriksaan asumsi dan analisis lanjutan. Pemilihan model lain tetap dapat dibenarkan sepanjang didukung oleh pertimbangan teoretis yang dinyatakan secara eksplisit.",
            " is designated the active model for assumption checks and subsequent analyses. Choosing another model remains defensible when supported by explicitly stated theoretical considerations."))

      if (isTRUE(shared$use_prior)) {
        parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
          tt2("Keberadaan prior konjugat tidak mengubah kriteria penilaian kecocokan yang digunakan pada bagian ini; nilai parameter yang terestimasi, bagaimanapun, telah dipengaruhi oleh prior tersebut dan dibaca sebagai estimasi posterior.",
              "The use of conjugate priors does not alter the fit criteria applied here; the estimated parameter values, however, have been influenced by those priors and are read as posterior estimates."))
      }

      if (isTRUE(shared$fit_m2)) {
        g <- rv$m2_results[[best]]
        parts[[length(parts) + 1]] <- tags$h6(tags$strong(tt2("Kecocokan Absolut Model (M2/C2)", "Absolute Model Fit (M2/C2)")))
        if (!is.null(g)) {
          n_txt <- if (!is.null(shared$n_peserta) && is.finite(shared$n_peserta))
            paste0(tt2(" (n = ", " (n = "), fmtl(shared$n_peserta, 0), ")") else ""
          p_par <- if (!is.null(g$p) && is.finite(g$p)) {
            if (g$p > 0.05) {
              paste0(tt2("Statistik M2/C2 menghasilkan p = ", "The M2/C2 statistic yielded p = "), fmtpl(g$p),
                     tt2(", yang tidak menolak model pada taraf signifikansi 0,05; diskrepansi antara model dan data dengan demikian tidak melampaui variasi sampling yang diharapkan.",
                         ", which does not reject the model at the 0.05 significance level; the discrepancy between model and data thus does not exceed expected sampling variation."))
            } else {
              paste0(tt2("Statistik M2/C2 menghasilkan p = ", "The M2/C2 statistic yielded p = "), fmtpl(g$p),
                     tt2(", yang menolak model pada taraf signifikansi 0,05. Mengingat sensitivitas uji ini terhadap ukuran sampel",
                         ", which rejects the model at the 0.05 significance level. Given this test's sensitivity to sample size"),
                     n_txt,
                     tt2(", hasil penolakan tersebut dibaca bersama indeks aproksimasi berikut dan tidak dengan sendirinya menggugurkan model.",
                         ", this rejection is read together with the approximation indices below and does not by itself invalidate the model."))
            }
          } else {
            tt2("Statistik M2/C2 tidak tersedia untuk model terpilih.",
                "The M2/C2 statistic is not available for the selected model.")
          }
          parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;", p_par)

          lvl_hi <- function(v, good_min) {
            if (is.null(v) || length(v) == 0 || !is.finite(v)) "na"
            else if (v >= good_min) "good"
            else if (v >= good_min - 0.05) "marginal"
            else "poor"
          }
          lvl_lo <- function(v, good_max, marg_max) {
            if (is.null(v) || length(v) == 0 || !is.finite(v)) "na"
            else if (v <= good_max) "good"
            else if (!is.na(marg_max) && v <= marg_max) "marginal"
            else "poor"
          }
          overfit <- !is.null(g$TLI) && is.finite(g$TLI) && g$TLI > 1
          lvls <- list(
            CFI = lvl_hi(g$CFI, 0.95),
            TLI = if (overfit) "marginal" else lvl_hi(g$TLI, 0.95),
            RMSEA = lvl_lo(g$RMSEA, 0.06, 0.08),
            SRMR = lvl_lo(g$SRMR, 0.08, NA_real_)
          )
          idx_sent <- function(nm, v, crit, good_txt, marg_txt, poor_txt) {
            lv <- lvls[[nm]]
            if (identical(lv, "na"))
              return(tt2(paste0(nm, " tidak tersedia untuk model terpilih."),
                         paste0(nm, " is not available for the selected model.")))
            paste0(nm, " = ", fmtl(v, 3), " ",
                   switch(lv,
                          good = paste0(tt2("memenuhi kriteria ", "meets the criterion "), crit[[1]], "). ", good_txt),
                          marginal = paste0(tt2("berada pada kategori marginal ", "is in the marginal category "), crit[[2]], "). ", marg_txt),
                          poor = paste0(tt2("tidak memenuhi kriteria ", "does not meet the criterion "), crit[[3]], "). ", poor_txt)))
          }
          crit_cfi <- list(tt2("(\u2265 0,95)", "(\u2265 0.95)"),
                           tt2("(0,90\u2013<0,95)", "(0.90\u2013<0.95)"),
                           tt2("(< 0,90)", "(< 0.90)"))
          crit_rmsea <- list(tt2("(\u2264 0,06)", "(\u2264 0.06)"),
                             tt2("(0,06\u2013<0,08)", "(0.06\u2013<0.08)"),
                             tt2("(> 0,08)", "(> 0.08)"))
          crit_srmr <- list(tt2("(\u2264 0,08)", "(\u2264 0.08)"),
                            tt2("(> 0,08)", "(> 0.08)"),
                            tt2("(> 0,08)", "(> 0.08)"))
          parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
            idx_sent("CFI", g$CFI, crit_cfi,
                     tt2("yang menunjukkan kecocokan komparatif yang baik terhadap model nol.",
                         "indicating good comparative fit against the null model."),
                     tt2("sehingga kecocokan komparatif dinilai cukup tetapi belum optimal.",
                         "so comparative fit is judged adequate but not yet optimal."),
                     tt2("sehingga kecocokan komparatif dinilai kurang baik.",
                         "so comparative fit is judged poor.")))
          if (overfit) {
            parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
              paste0("TLI = ", fmtl(g$TLI, 3),
                     tt2(" melebihi 1,000, yang mengindikasikan model nyaris jenuh/overfit (chi-square < df); nilai ini dengan demikian tidak dibaca sebagai bukti kecocokan tambahan.",
                         " exceeds 1.000, indicating a near-saturated/overfit model (chi-square < df); this value is therefore not read as additional evidence of fit.")))
          } else {
            parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
              idx_sent("TLI", g$TLI, crit_cfi,
                       tt2("yang menunjukkan kecocokan yang baik setelah memperhitungkan kompleksitas model.",
                           "indicating good fit after accounting for model complexity."),
                       tt2("sehingga kecocokan dinilai cukup, dengan catatan efisiensi dan kesederhanaan model masih perlu dievaluasi.",
                           "so fit is judged adequate, noting that model efficiency and parsimony still warrant evaluation."),
                       tt2("sehingga kecocokan dinilai belum baik setelah memperhitungkan kompleksitas model.",
                           "so fit is judged not yet good after accounting for its complexity.")))
          }
          parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
            idx_sent("RMSEA", g$RMSEA, crit_rmsea,
                     tt2("yang menunjukkan tingkat error aproksimasi yang dapat diterima.",
                         "indicating an acceptable level of approximation error."),
                     tt2("sehingga error aproksimasi dinilai marginal dan masih dapat diterima dengan kualifikasi.",
                         "so approximation error is judged marginal yet still acceptable with qualification."),
                     tt2("sehingga error aproksimasi dinilai cukup besar.",
                         "so approximation error is judged substantial.")))
          parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
            idx_sent("SRMR", g$SRMR, crit_srmr,
                     tt2("yang menunjukkan residual antara korelasi sampel dan model tergolong kecil.",
                         "indicating small residuals between the sample and model correlations."),
                     tt2("sehingga masih terdapat residual yang cukup besar antara data dan model.",
                         "so residuals between data and model remain substantial."),
                     tt2("sehingga masih terdapat residual yang cukup besar antara data dan model.",
                         "so residuals between data and model remain substantial.")))
          g_idx <- names(lvls)[vapply(lvls, function(z) identical(z, "good"), logical(1))]
          m_idx <- names(lvls)[vapply(lvls, function(z) identical(z, "marginal"), logical(1))]
          p_idx <- names(lvls)[vapply(lvls, function(z) identical(z, "poor"), logical(1))]
          synth <- if (length(g_idx) + length(m_idx) + length(p_idx) == 0) {
            tt2("Indeks kecocokan absolut tidak tersedia untuk model terpilih.",
                "Absolute fit indices are not available for the selected model.")
          } else {
            clauses <- character(0)
            if (length(g_idx)) clauses <- c(clauses, paste0(tt2("kriteria terpenuhi untuk ", "the criteria are met for "), paste(g_idx, collapse = ", ")))
            if (length(m_idx)) clauses <- c(clauses, paste0(tt2("kategori marginal berlaku untuk ", "the marginal category applies to "), paste(m_idx, collapse = ", ")))
            if (length(p_idx)) clauses <- c(clauses, paste0(tt2("kriteria belum terpenuhi untuk ", "the criteria are not met for "), paste(p_idx, collapse = ", ")))
            verdict_word <- if (length(p_idx) > 0) tt2("belum memadai", "inadequate")
              else if (length(m_idx) > 0) tt2("memadai dengan kualifikasi", "adequate with qualification")
              else tt2("baik", "good")
            paste0(tt2("Secara keseluruhan, berdasarkan kriteria yang digunakan dalam tradisi Hu dan Bentler (1999), ",
                       "Overall, under the criteria applied in the Hu and Bentler (1999) tradition, "),
                   paste(clauses, collapse = "; "),
                   tt2(", sehingga kecocokan absolut model dinilai ", ", so absolute fit is judged "),
                   verdict_word, ".")
          }
          parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;", synth)
          if (length(g_idx) + length(m_idx) + length(p_idx) > 0) {
            fit_status <- if (length(p_idx) > 0) "belum"
              else if (length(m_idx) > 0) "perhatian" else "baik"
            parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
                                                 vonis_badge(fit_status, lang_now(shared)))
          }
        } else {
          parts[[length(parts) + 1]] <- tags$p(style = "margin-bottom:8px;",
            tt2("Indeks kecocokan absolut tidak tersedia untuk model terpilih.",
                "Absolute fit indices are not available for the selected model."))
        }
      }

      parts[[length(parts) + 1]] <- tags$p(style = "margin-top:8px; margin-bottom:0; font-size:0.8em; color:var(--text-muted); line-height:1.55;",
        tt2("Angka acuan pada bagian ini merupakan konvensi pelaporan, bukan batas uji formal: selisih AIC/BIC kurang dari 2 mengikuti Burnham dan Anderson (2004), sedangkan pita RMSEA, SRMR, CFI, dan TLI berasal dari tradisi Hu dan Bentler (1999) sebagaimana lazim diterapkan pada penilaian kecocokan model IRT.",
            "The reference values in this section are reporting conventions, not formal test bounds: an AIC/BIC difference below 2 follows Burnham and Anderson (2004), while the RMSEA, SRMR, CFI, and TLI bands stem from the Hu and Bentler (1999) tradition as commonly applied in IRT fit assessment."))

      do.call(tagList, parts)
    }


    output$ui_compare_interp <- renderUI({
      ui <- build_compare_interp()
      if (is.null(ui)) return(NULL)
      l_c <- lang_now(shared)
      tagList(
        tags$h6(tags$strong(if (identical(l_c, "en")) "Model Comparison Interpretation" else "Interpretasi Perbandingan Model")),
        ui
      )
    })
    
    # ------------------------------------------------
    # Aktifkan model (otomatis saat radio/baris dipilih)
    # ------------------------------------------------
    activate_model <- function(sel) {
      if (is.null(sel) || !nzchar(sel)) return(invisible(FALSE))
      mod <- rv$all_models[[sel]]
      if (is.null(mod) || (is.list(mod) && !is.null(mod$error))) return(invisible(FALSE))
      if (identical(rv$active_name, sel)) return(invisible(FALSE))
      rv$active_name <- sel
      rv$active_model <- mod
      shared$active_model_name <- sel
      shared$active_model_obj <- mod
      rv$ld_results <- NULL
      shared$ld_results <- NULL
      showNotification(paste0("Model Aktif: ", sel), type = "message", duration = 3)
      invisible(TRUE)
    }

    observeEvent(input$selected_active_model, {
      activate_model(input$selected_active_model)
    })

    # Klik pada baris tabel perbandingan -> langsung jadikan model aktif
    observeEvent(input$row_click_model, {
      activate_model(input$row_click_model)
    })

    # ------------------------------------------------
    # PEMERIKSAAN ASUMSI: Unidimensionalitas & Independensi Lokal
    # ------------------------------------------------
    output$ui_btn_unidim <- renderUI({
      actionButton(
        ns("btn_run_unidim"),
        label = tagList(tags$i(class = "fa-solid fa-magnifying-glass", style = "margin-right:5px;"),
                        "Cek Unidimensionalitas"),
        class = "btn btn-outline-primary btn-block",
        style = "margin-bottom:8px;"
      )
    })

    # Parser indeks butir ("1-5,7,9-10") atau nama kolom ("X1, X2, X3")
    parse_item_indices <- function(txt, item_names) {
      parts <- trimws(unlist(strsplit(txt, ",")))
      out <- integer(0)
      for (p in parts) {
        if (!nzchar(p)) next
        if (grepl("^[0-9]+\\s*-\\s*[0-9]+$", p)) {
          rng <- as.integer(unlist(strsplit(p, "-")))
          out <- c(out, seq(rng[1], rng[2]))
        } else if (grepl("^[0-9]+$", p)) {
          out <- c(out, as.integer(p))
        } else {
          pos <- match(p, item_names)
          if (!is.na(pos)) out <- c(out, pos)
        }
      }
      sort(unique(out[out >= 1 & out <= length(item_names)]))
    }

    # Parser sintaks MIRT -> daftar faktor beserta indeks butir
    parse_mirt_factors <- function(syntax, item_names) {
      if (is.null(syntax) || !nzchar(trimws(syntax))) return(NULL)
      lines <- strsplit(syntax, "\n")[[1]]
      res <- list()
      for (ln in lines) {
        ln <- trimws(ln)
        if (!nzchar(ln)) next
        if (grepl("^(COV|MEAN|CONSTRAINT|START|FIXED|FREE|PRIOR|LBOUND|UBOUND)\\b", ln, ignore.case = TRUE)) next
        m <- regmatches(ln, regexec("^([A-Za-z][A-Za-z0-9_]*)\\s*=\\s*(.+)$", ln))[[1]]
        if (length(m) == 3) {
          idx <- parse_item_indices(m[3], item_names)
          if (length(idx) >= 3) res[[m[2]]] <- idx
        }
      }
      if (length(res) == 0) NULL else res
    }

    # Jalankan uji dimensi: satu baris untuk unidim, multi-baris untuk MIRT CFA
    run_dimensionality_check <- function() {
      dat <- as.data.frame(shared$raw_data)
      groups <- NULL
      if (shared$jenis_analisis %in% c("confirmatory", "bifaktor")) {
        groups <- parse_mirt_factors(shared$model_syntax, names(dat))
      }
      mk_row <- function(label, r) {
        data.frame(
          Dimensi = label,
          MAP = r$step_1_map$m_min,
          EVR = r$step_2_evr$evr,
          ECV = r$step_3_ecv$ecv_value,
          DETECT = r$step_4_detect$detect %||% NA_real_,
          Status = r$final_verdict$status,
          Aman = isTRUE(r$final_verdict$irt_safe),
          stringsAsFactors = FALSE
        )
      }
      if (is.null(groups)) {
        r <- check_dimensionality(dat)
        return(list(rows = mk_row("Keseluruhan", r), details = list(Keseluruhan = r)))
      }
      rows <- list(); details <- list()
      for (fname in names(groups)) {
        sub <- dat[, groups[[fname]], drop = FALSE]
        r <- tryCatch(check_dimensionality(sub), error = function(e) NULL)
        if (is.null(r)) {
          rows[[fname]] <- data.frame(Dimensi = fname, MAP = NA, EVR = NA, ECV = NA,
                                      DETECT = NA_real_,
                                      Status = "Tidak dapat dihitung", Aman = FALSE,
                                      stringsAsFactors = FALSE)
        } else {
          rows[[fname]] <- mk_row(fname, r); details[[fname]] <- r
        }
      }
      rows <- do.call(rbind, rows)
      rownames(rows) <- NULL
      list(rows = rows, details = details, groups = groups)
    }

    observeEvent(input$btn_run_unidim, {
      req(shared$raw_data)
      withProgress(message = "Uji kelayakan dimensi (MAP - EVR - ECV - DETECT)...", value = 0.3, {
        res <- tryCatch(run_dimensionality_check(), error = function(e) list(error = e$message))
        rv$unidim_results <- res
        shared$unidim_results <- res
      })
      # Hasil asumsi ikut tersimpan sesi (folder dataset): agar tetap ada
      # saat sesi dimuat ulang dan bisa masuk laporan PDF.
      tryCatch(ws_autosave(shared, "asumsi"), error = function(e) NULL)
      showNotification("Uji kelayakan dimensi selesai.", type = "message", duration = 3)
    })

    output$plot_scree_pa <- renderPlot({
      req(rv$unidim_results)
      res_pa <- rv$unidim_results
      shiny::validate(shiny::need(!is.null(res_pa$details) && length(res_pa$details),
                    "Scree plot tidak tersedia untuk sesi ini (jalankan ulang Uji Unidimensi)."))
      build_scree_pa_plot(res_pa$details, lang_now(shared))
    })

    output$ui_unidim_results <- renderUI({
      req(rv$unidim_results)
      res <- rv$unidim_results
      if (!is.null(res$error)) {
        return(div(
          class = "output-card eval-section",
          div(class = "output-card-header",
              div(style = "display:flex; align-items:center; gap:10px;",
                  tags$span(class = "section-num", "2"),
                  tags$span(class = "section-title",
                            tags$i(class = "fa-solid fa-ruler-combined"), " UJI UNIDIMENSI"))),
          div(class = "output-card-body",
              div(class = "alert alert-danger", paste("Gagal:", res$error)))
        ))
      }
      rows <- res$rows
      n_fac <- nrow(rows)
      fmtn <- function(x, d = 3) if (is.null(x) || length(x) == 0 || !is.finite(x)) "-" else formatC(x, format = "f", digits = d)
      l_u2 <- lang_now(shared)
      tt2u <- function(id_txt, en_txt) if (identical(l_u2, "en")) en_txt else id_txt
      ai_txt_uni <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$unidim %||% NULL else NULL
      fmtnl <- function(x, d = 3) {
        if (is.null(x) || length(x) == 0 || !is.finite(x)) return("-")
        s <- formatC(as.numeric(x), format = "f", digits = d)
        if (identical(l_u2, "en")) s else gsub(".", ",", s, fixed = TRUE)
      }
      batas_evr_u <- th_val(interp_cfg(shared), "rasio_eigen")

      header <- tags$tr(
        tags$th(style = "padding:8px 12px;", tr_text("Dimensi/Faktor", l_u2)),
        tags$th(style = "padding:8px 12px; text-align:right;", "MAP (m)"),
        tags$th(style = "padding:8px 12px; text-align:right;", "EVR"),
        tags$th(style = "padding:8px 12px; text-align:right;", "ECV"),
        tags$th(style = "padding:8px 12px; text-align:right;", "DETECT"),
        tags$th(style = "padding:8px 12px;", tr_text("Kesimpulan", l_u2))
      )

      trs <- lapply(seq_len(n_fac), function(i) {
        r <- rows[i, ]
        col <- if (isTRUE(r$Aman)) "var(--success)" else "var(--danger)"
        det_v <- suppressWarnings(as.numeric(r$DETECT))
        if (!length(det_v)) det_v <- NA_real_
        tags$tr(
          tags$td(style = "padding:8px 12px; font-weight:600;", r$Dimensi),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono);", if (is.na(r$MAP)) "-" else r$MAP),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono);", fmtn(r$EVR, 3)),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono);", fmtn(r$ECV, 3)),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono);", fmtn(det_v, 3)),
          tags$td(style = "padding:8px 12px;",
                  tags$span(style = paste0("color:", col, "; font-weight:600;"),
                            tr_text_any(r$Status, l_u2)))
        )
      })

      all_safe <- all(rows$Aman)
      # Detail lengkap per dimensi bila tersedia (sesi baru); sesi lama yang
      # direstore hanya punya baris ringkas -> bangun detail minimal darinya.
      detail_untuk <- function(i) {
        r <- rows[i, ]
        det_obj <- if (!is.null(res$details)) res$details[[as.character(r$Dimensi)]] else NULL
        if (!is.null(det_obj)) return(det_obj)
        det_v <- suppressWarnings(as.numeric(r$DETECT))
        if (!length(det_v)) det_v <- NA_real_
        rec_id <- switch(as.character(r$Status),
          "Strictly Unidimensional" = "Gunakan 1D-IRT",
          "Essentially Unidimensional" = "Gunakan 1D-IRT",
          "Essential with Minor Residual" = "Gunakan 1D-IRT; periksa independensi lokal (mis. Q3)",
          "Borderline / Bifactor Indicated" = "Uji model bifaktor atau pisahkan subskala sebelum penskoran unidimensi",
          "Weak Dominance" = "Telaah butir berdaya beda rendah; konfirmasi struktur sebelum penskoran unidimensi",
          "Multidimensional Tendency" = "Konfirmasi struktur dimensionalitas (mis. CFA) sebelum model unidimensi",
          "Inconclusive" = "Ulangi analisis eksploratori dengan data/spesifikasi yang lebih memadai",
          "Strictly Multidimensional" = "Gunakan model multidimensi atau skor subskala terpisah",
          "")
        list(step_1_map = list(m_min = r$MAP),
             step_2_evr = list(evr = r$EVR),
             step_3_ecv = list(ecv_value = r$ECV),
             step_4_detect = list(detect = det_v),
             step_0_parallel = list(n_factors_pa = NA_integer_),
             final_verdict = list(status = r$Status, irt_safe = isTRUE(r$Aman),
                                  recommendation = rec_id, recommendation_en = ""))
      }
      narlist <- lapply(seq_len(n_fac), function(i)
        interp_unidim_narrative(detail_untuk(i), l_u2))
      interp_lines <- lapply(seq_len(n_fac), function(i) {
        r <- rows[i, ]; nar <- narlist[[i]]
        tags$div(
          tags$p(style = "margin-bottom:4px;", tags$strong(r$Dimensi)),
          lapply(names(nar$per_index), function(nm)
            tags$p(style = "margin-bottom:4px;", tags$strong(nm), ": ", nar$per_index[[nm]])),
          tags$p(style = "margin-top:8px; margin-bottom:6px;", nar$synthesis),
          tags$p(style = "margin-bottom:6px;", nar$implication))
      })
      rec_lines <- lapply(seq_len(n_fac), function(i) {
        nar <- narlist[[i]]
        if (!nzchar(nar$recommendation)) return(NULL)
        tags$li(style = "margin-bottom:4px;",
                tags$strong(rows$Dimensi[i]), ": ", nar$recommendation)
      })
      rec_lines <- Filter(Negate(is.null), rec_lines)
      det_any <- ("DETECT" %in% names(rows)) &&
        any(is.finite(suppressWarnings(as.numeric(rows$DETECT))))

      div(
        class = "output-card eval-section",
        div(
          class = "output-card-header",
          style = "display:flex; justify-content:space-between; align-items:center;",
          div(style = "display:flex; align-items:center; gap:10px;",
              tags$span(class = "section-num", "2"),
              tags$span(class = "section-title",
                        tags$i(class = "fa-solid fa-ruler-combined"), " UJI UNIDIMENSI")),
          div(style = "display:flex; align-items:center; gap:8px;",
              vonis_badge(if (all_safe) "baik" else "belum", l_u2),
              actionButton(ns("help_dim"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;"))
        ),
        div(
          class = "output-card-body",
          div(style = "font-size:0.88em; line-height:1.6; margin-bottom:8px;",
              tt2u("Uji unidimensionalitas bertujuan untuk memastikan bahwa respons butir cukup didominasi oleh satu dimensi sehingga penskoran unidimensi dapat dibenarkan.",
                   "The unidimensionality test aims to verify that item responses are sufficiently dominated by a single dimension so that unidimensional scoring is justified.")),
          if (!is.null(ai_txt_uni) && nzchar(ai_txt_uni)) div(
            class = "alert alert-info", style = "padding:14px; margin-bottom:10px;",
            tags$strong(tags$i(class = "fa-solid fa-robot", style = "margin-right:6px;"),
                        tt2u("Interpretasi Otomatis (AI)", "Automatic Interpretation (AI)"),
                        span(style = "font-weight:400; font-size:0.75em; color:var(--text-muted); margin-left:8px;",
                             paste0("model: ", shared$ai_cfg$model %||% "-"))),
            tags$br(), tags$br(),
            div(style = "font-size:0.95em; white-space:pre-wrap;", ai_txt_uni)),
          if (n_fac > 1) {
            div(style = "font-size:0.85em; color:var(--text-muted); margin-bottom:8px;",
                tt2u("Pada mode multidimensi, prasyarat unidimensionalitas diuji secara terpisah untuk setiap dimensi.",
                     "In multidimensional mode, the unidimensionality prerequisite is tested separately for each dimension."))
          },
          div(style = "overflow-x:auto;",
              tags$table(style = "width:100%; border-collapse:collapse; font-size:0.88em; border:1px solid var(--border-light); border-radius:var(--radius-lg);",
                         tags$thead(style = "background:var(--bg-section); border-bottom:2px solid var(--border-medium);", header),
                         tags$tbody(trs))),
          div(style = "margin-top:12px;",
              tags$h6(tags$strong(tt2u("Scree Plot & Analisis Paralel", "Scree Plot & Parallel Analysis"))),
              plotOutput(ns("plot_scree_pa"), height = "300px")),
          tags$br(),
          div(class = if (all_safe) "alert alert-success" else "alert alert-warning",
              tags$strong(tt2u("Kesimpulan: ", "Conclusion: ")),
              if (all_safe) {
                paste0(tt2u("Berdasarkan kriteria indeks yang digunakan (",
                            "By the index criteria applied ("),
                       if (det_any) "MAP, EVR, ECV, DETECT" else "MAP, EVR, ECV",
                       tt2u("), seluruh dimensi yang diuji memenuhi prasyarat unidimensionalitas secara esensial; penskoran unidimensi per dimensi dapat dilanjutkan.",
                            "), every dimension tested meets the essential unidimensionality prerequisite; per-dimension unidimensional scoring may proceed."))
              } else {
                tt2u("Sebagian dimensi belum memenuhi prasyarat unidimensionalitas menurut kriteria indeks yang digunakan; pemeriksaan lanjutan pada dimensi yang bersangkutan diperlukan sebelum penskoran unidimensi diterapkan.",
                     "Some dimensions do not yet meet the unidimensionality prerequisite under the index criteria applied; further examination of those dimensions is required before unidimensional scoring is applied.")
              }),
          tags$h6(tags$strong(tt2u("Interpretasi", "Interpretation"))),
          div(style = "margin-bottom:0;", interp_lines),
          if (length(rec_lines)) {
            div(class = "alert alert-info", style = "margin-top:10px; font-size:0.88em;",
                tags$strong(tt2u("Rekomendasi tindak lanjut: ", "Recommended next steps: ")),
                tags$ul(style = "margin:6px 0 0 18px; padding-left:14px;", rec_lines))
          },
          local({
            l_u <- lang_now(shared)
            tr_u <- function(x) tr_text(x, l_u)
            batas_evr <- th_val(interp_cfg(shared), "rasio_eigen")
            div(style = "margin-top:10px; font-size:0.84em; color:var(--text-secondary); line-height:1.6;",
                tt2u("Vonis di atas memakai kriteria indeks (MAP, EVR, ECV, dan DETECT bila tersedia), bukan uji formal. Tidak ada cutoff baku untuk unidimensionalitas; rasio atribusi 4:1 yang sering dikutip (Hattie, 1985) terbukti tidak konsisten.",
                     "The verdict above uses index criteria (MAP, EVR, ECV, and DETECT when available), not a formal test. There is no universal cutoff for unidimensionality; the widely cited 4:1 attribution ratio (Hattie, 1985) has proven inconsistent."),
                div(paste0(tr_u("Patokan deskriptif aplikasi untuk rasio eigenvalue:"), " ", format(batas_evr, nsmall = 2), ". ",
                           tr_u("Indikator ini hanya membantu membaca dominasi faktor pertama, tidak menggantikan uji statistik.")),
                    style = "margin-top:4px;"),
                div(tr_u("Untuk keputusan yang lebih kuat, jalankan uji esensialitas (DIMTEST/ATBHI), periksa magnitudo korelasi antar faktor, dan pertimbangkan makna konten konstruk."),
                    style = "margin-top:4px;"))
          }),
          ai_toolbar_ui(ns, l_u2, suffix = "_unidim", aktif = isTRUE(shared$ai_mode))
        )
      )
    })

    # Bantuan: Uji Kelayakan Dimensi (MAP - EVR - ECV - DETECT)
    observeEvent(input$help_dim, {
      l_p <- lang_now(shared)
      tt2 <- function(id_txt, en_txt) if (identical(l_p, "en")) en_txt else id_txt
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " ",
                        tt2("Uji Unidimensi (MAP - EVR - ECV - DETECT)",
                            "Unidimensionality Test (MAP - EVR - ECV - DETECT)")),
        size = "l", easyClose = TRUE, footer = modalButton(tt2("Tutup", "Close")),
        tags$p(paste0(tt2("Uji ini memastikan data layak dianalisis dengan IRT unidimensi, memakai indeks yang saling melengkapi",
                         "This test checks whether the data are suitable for unidimensional IRT analysis, using complementary indices"),
                     theory_citation("Velicer, 1976; Horn, 1965; Reise, 2012; Stout et al., 1996; Zhang & Stout, 1999"), ".")),

        tags$h6(tags$strong(tt2("1. Velicer's MAP (Minimum Average Partial)",
                                "1. Velicer's MAP (Minimum Average Partial)"))),
        tags$ul(
          tags$li(tt2("Mengukur sisa korelasi parsial antar butir setelah sejumlah faktor dikeluarkan.",
                      "Measures the residual partial correlations among items after a given number of factors have been removed.")),
          tags$li(tags$strong(tt2("Kriteria:", "Criterion:")),
                  tt2(" titik minimum pada faktor ke-1 -> unidimensional.",
                      " minimum point at factor 1 -> unidimensional.")),
          tags$li(tags$strong(tt2("Interpretasi:", "Interpretation:")),
                  tt2(" bila minimum di faktor >= 2, data cenderung multidimensional.",
                      " if the minimum is at factor >= 2, the data tend to be multidimensional."))
        ),

        tags$h6(tags$strong(tt2("2. EVR (Eigenvalue Ratio, Reckase 1979)",
                                "2. EVR (Eigenvalue Ratio, Reckase 1979)"))),
        tags$ul(
          tags$li(tt2("Rasio eigenvalue pertama terhadap kedua: lambda1 / lambda2.",
                      "Ratio of the first to the second eigenvalue: lambda1 / lambda2.")),
          tags$li(tags$strong(tt2("Kriteria:", "Criterion:")),
                  tt2(" EVR >= 3,0 -> faktor utama dominan kuat.",
                      " EVR >= 3.0 -> strong main-factor dominance.")),
          tags$li(tags$strong(tt2("Interpretasi:", "Interpretation:")),
                  tt2(" EVR < 3 menandakan ada dimensi sekunder yang bersaing.",
                      " EVR < 3 indicates a competing secondary dimension."))
        ),

        tags$h6(tags$strong(tt2("3. ECV (Explained Common Variance, Reise dkk. 2013)",
                                "3. ECV (Explained Common Variance, Reise et al. 2013)"))),
        tags$ul(
          tags$li(tt2("Proporsi common variance yang dijelaskan oleh faktor utama.",
                      "Proportion of the common variance explained by the main factor.")),
          tags$li(tags$strong(tt2("Kriteria:", "Criterion:")),
                  tt2(" ECV >= 0,70 -> essentially unidimensional; >= 0,80 -> sangat kuat.",
                      " ECV >= 0.70 -> essentially unidimensional; >= 0.80 -> very strong.")),
          tags$li(tags$strong(tt2("Interpretasi:", "Interpretation:")),
                  tt2(" ECV dianggap indeks paling menentukan kelayakan IRT unidimensi.",
                      " ECV is regarded as the most decisive index of suitability for unidimensional IRT."))
        ),

        tags$h6(tags$strong(tt2("4. DETECT (Stout dkk., 1996; Zhang & Stout, 1999)",
                                "4. DETECT (Stout et al., 1996; Zhang & Stout, 1999)"))),
        tags$ul(
          tags$li(tt2("Indeks berbasis IRT dari kovarians kondisional nonparametrik antarbutir setelah kemampuan (skor total) dikontrol, dengan partisi eksploratori dua klaster Ward (paket sirt). Butir diskalakan ke rentang [0,1] agar nilainya sebanding lintas format dikotomus/politomus.",
                      "An IRT-based index from nonparametric conditional item covariances after conditioning on ability (total score), with an exploratory two-cluster Ward partition (sirt package). Items are rescaled to [0,1] so the index is comparable across dichotomous/polytomous formats.")),
          tags$li(tags$strong(tt2("Kriteria:", "Criterion:")),
                  tt2(" DETECT < 0,20 -> unidimensionalitas esensial; 0,20-0,40 -> multidimensionalitas lemah; > 0,40 -> moderat hingga kuat (klasifikasi Jang & Roussos, 2007; Zhang, 2007).",
                      " DETECT < 0.20 -> essential unidimensionality; 0.20-0.40 -> weak multidimensionality; > 0.40 -> moderate to strong (classification of Jang & Roussos, 2007; Zhang, 2007).")),
          tags$li(tags$strong(tt2("Interpretasi:", "Interpretation:")),
                  tt2(" pada data unidimensi dengan independensi lokal, kovarians kondisional yang diharapkan bernilai negatif sehingga DETECT dapat negatif; nilai yang makin positif menunjukkan struktur dimensi tambahan. Bila paket sirt tidak terpasang, DETECT tidak dihitung dan vonis memakai matriks MAP-EVR-ECV.",
                      " under unidimensional data with local independence, the expected conditional covariance is negative, so DETECT can be negative; increasingly positive values indicate additional dimensional structure. If the sirt package is not installed, DETECT is not computed and the verdict uses the MAP-EVR-ECV matrix."))
        ),

        tags$h6(tags$strong(tt2("5. Scree Plot & Analisis Paralel (Horn, 1965)",
                                "5. Scree Plot & Parallel Analysis (Horn, 1965)"))),
        tags$ul(
          tags$li(tt2("Garis padat adalah eigenvalue empiris matriks korelasi butir; garis putus-putus adalah ambang persentil ke-95 dari eigenvalue data acak tidak berkorelasi berukuran sama.",
                      "The solid line shows the empirical eigenvalues of the item correlation matrix; the dashed line is the 95th-percentile threshold from equally sized uncorrelated random data.")),
          tags$li(tags$strong(tt2("Kriteria:", "Criterion:")),
                  tt2(" jumlah komponen empiris di atas ambang paralel adalah jumlah faktor yang disarankan analisis paralel (pelengkap deskriptif MAP, bukan penentu vonis).",
                      " the number of empirical components above the parallel threshold is the number of factors suggested by parallel analysis (a descriptive companion to MAP, not the verdict determinant)."))
        ),

        tags$h6(tags$strong(tt2("6. Matriks keputusan (24 kombinasi)",
                                "6. Decision matrix (24 combinations)"))),
        tags$ul(
          tags$li(tt2("Vonis akhir ditentukan kombinasi status MAP (= 1 / > 1), EVR (>= 3), ECV (>= 0,70), dan tingkat DETECT (< 0,20 / 0,20-0,40 / > 0,40) menjadi 24 pola keputusan.",
                      "The final verdict combines MAP status (= 1 / > 1), EVR (>= 3), ECV (>= 0.70), and DETECT level (< 0.20 / 0.20-0.40 / > 0.40) into 24 decision patterns.")),
          tags$li(tt2("Status dinyatakan aman untuk penskoran unidimensi hanya bila rekomendasi barisnya melanjutkan ke model 1D-IRT; pola ambigu/cenderung bifaktor diarahkan ke uji bifaktor, dan pola multidimensi ke MIRT atau pemisahan subskala.",
                      "A pattern is judged safe for unidimensional scoring only when its recommendation proceeds to a 1D-IRT model; ambiguous/bifactor-tending patterns are directed to bifactor testing, and multidimensional patterns to MIRT or subscale separation.")),
          tags$li(tt2("Bila DETECT tidak tersedia (paket sirt tidak terpasang atau kasus lengkap tidak mencukupi), vonis memakai matriks 8 kombinasi MAP-EVR-ECV.",
                      "When DETECT is unavailable (sirt not installed or too few complete cases), the verdict uses the 8-combination MAP-EVR-ECV matrix."))
        ),

        tags$div(class = "alert alert-info", style = "margin-bottom:0;",
          tags$strong(tt2("Catatan:", "Note:")),
          tt2(" untuk model multidimensi (mis. CFA), setiap dimensi/faktor diuji agar bersifat unidimensional di dalamnya.",
              " for multidimensional models (e.g., CFA), each dimension/factor is tested for unidimensionality within itself."))
      ))
    })

    observeEvent(input$help_ld_method, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Independensi Lokal dan Metodenya"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p(tags$strong("Independensi lokal"), " adalah asumsi IRT bahwa setelah kemampuan laten (trait) dikontrol, respons pada satu butir tidak saling berkaitan dengan respons pada butir lain", theory_citation("Yen, 1984; Chen & Thissen, 1997"), "."),
        tags$ul(
          tags$li("Dengan kata lain, tidak boleh ada asosiasi sisa antar-butir di luar dimensi yang diukur."),
          tags$li("Pelanggaran dapat terjadi bila butir berbagi stimulus/teks, saling bergantung, berada dalam satu testlet, atau mengukur keterampilan tambahan yang sama."),
          tags$li("Dampaknya: estimasi parameter butir dan kemampuan dapat bias, serta kesalahan pengukuran/reliabilitas menjadi tidak akurat.")
        ),

        tags$h6(tags$strong("Ada dua metode yang tersedia")),
        tags$p("Pilih metode pada menu; ", tags$strong("Yen's Q3"), " adalah metode default."),

        tags$h6(tags$strong("1. Yen's Q3")),
        tags$ul(
          tags$li(tags$strong("Apa itu: "), "korelasi antara residual dua butir setelah skor kemampuan laten dikeluarkan dari respons masing-masing butir."),
          tags$li(tags$strong("Kriteria: "), "|Q3| > ", format(th_val(interp_cfg(shared), "q3_flag"), nsmall = 2),
                  " dianggap indikasi awal pelanggaran independensi lokal; sebagian peneliti memakai batas 0,30. Batas penandaan ini dapat diubah di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi), dan ambang tetap bersifat heuristik: Christensen, Makransky & Horton (2016) menegaskan tidak ada nilai kritis tunggal untuk Q3."),
          tags$li(tags$strong("Kelebihan: "), "sederhana, mudah dibandingkan antar-pasangan butir, dan tidak memerlukan distribusi uji formal."),
          tags$li(tags$strong("Keterbatasan: "), "ambang ini bersifat heuristik (bukan uji signifikansi), serta dapat dipengaruhi kualitas model dan ukuran sampel.")
        ),

        tags$h6(tags$strong("2. LD Chi-Square")),
        tags$ul(
          tags$li(tags$strong("Apa itu: "), "statistik chi-square berbasis perbandingan frekuensi respons observasi dan ekspektasi untuk setiap pasangan butir. Matriks LD menampilkan statistik LD di segitiga bawah dan korelasi residual terstandardisasi di segitiga atas."),
          tags$li(tags$strong("Kriteria: "), "pasangan ditandai bila p-value < ", format(th_val(interp_cfg(shared), "alpha_ld"), nsmall = 3),
                  " (chi-square df = 1). Nilai alpha ini dapat diubah di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi)."),
          tags$li(tags$strong("Kelebihan: "), "memberikan uji signifikansi formal dan p-value untuk setiap pasangan butir."),
          tags$li(tags$strong("Keterbatasan: "), "pada sampel sangat besar, ketergantungan yang kecil dapat menjadi signifikan; pada sampel kecil atau sel frekuensi jarang, hasilnya kurang stabil. Untuk banyak pasangan, nilai-p perlu dibaca dengan memperhatikan banyaknya pengujian yang dilakukan.")
        ),

        tags$div(class = "alert alert-info",
          tags$strong("Cara memilih: "), "gunakan kedua metode sebagai diagnostik, bukan aturan otomatis untuk menghapus butir. Periksa isi butir dan teori; bila ada pelanggaran, pertimbangkan penggabungan butir (parcel), model testlet, atau menghapus butir yang redundan."
        )
      ))
    })

    observeEvent(input$btn_run_ld, {
      mod <- shared$active_model_obj
      if (is.null(mod)) {
        rec <- shared$recommended_model
        if (!is.null(rec) && !is.null(rv$all_models[[rec]])) mod <- rv$all_models[[rec]]
      }
      if (is.null(mod)) {
        showNotification("Belum ada model terestimasi. Jalankan pemilihan model dari halaman Konfigurasi terlebih dahulu.",
                         type = "error", duration = 5)
        return()
      }
      method <- input$metode_ld
      if (is.null(method) || !(method %in% c("Q3", "LD"))) method <- "Q3"
      cfg_ld <- interp_cfg(shared)
      batas_q3 <- th_val(cfg_ld, "q3_flag")
      alpha_ld <- th_val(cfg_ld, "alpha_ld")

      withProgress(message = "Menguji independensi lokal...", value = 0.3, {
        res <- tryCatch({
          if (identical(method, "Q3")) {
            ld <- residuals(mod, type = "Q3")
            m <- as.matrix(ld)
            nm <- rownames(m)
            if (is.null(nm)) nm <- as.character(seq_len(nrow(m)))
            diag(m) <- NA
            idx <- which(abs(m) > batas_q3 & lower.tri(m), arr.ind = TRUE)
            if (nrow(idx) > 0) {
              pairs <- data.frame(
                Butir_1 = nm[idx[, 1]],
                Butir_2 = nm[idx[, 2]],
                Q3 = round(m[idx], 3),
                stringsAsFactors = FALSE
              )
              pairs <- pairs[order(-abs(pairs$Q3)), , drop = FALSE]
            } else {
              pairs <- data.frame(Butir_1 = character(0), Butir_2 = character(0), Q3 = numeric(0))
            }
            maxv <- suppressWarnings(max(abs(m[lower.tri(m)]), na.rm = TRUE))
            if (!is.finite(maxv)) maxv <- NA_real_
            list(method = "Q3", pairs = pairs, n_flag = nrow(pairs),
                 n_pairs = sum(lower.tri(m) & !is.na(m)), matrix = m,
                 max_val = maxv, max_label = "Q3 maksimum (absolut)",
                 threshold = paste0("|Q3| > ", format(batas_q3, nsmall = 2)))
          } else {
            ld <- residuals(mod, type = "LD")
            m <- as.matrix(ld)
            nm <- rownames(m)
            if (is.null(nm)) nm <- as.character(seq_len(nrow(m)))
            lt <- m
            lt[upper.tri(lt, diag = TRUE)] <- NA
            crit <- qchisq(1 - alpha_ld, df = 1)
            idx <- which(!is.na(lt) & lt > crit, arr.ind = TRUE)
            if (nrow(idx) > 0) {
              pairs <- data.frame(
                Butir_1 = nm[idx[, 1]],
                Butir_2 = nm[idx[, 2]],
                `LD Chi-Square` = round(m[idx], 3),
                `p-value` = signif(pchisq(m[idx], df = 1, lower.tail = FALSE), 3),
                `Res. Corr` = round(m[cbind(idx[, 2], idx[, 1])], 3),
                stringsAsFactors = FALSE,
                check.names = FALSE
              )
              pairs <- pairs[order(pairs$`p-value`, -pairs$`LD Chi-Square`), , drop = FALSE]
            } else {
              pairs <- data.frame(
                Butir_1 = character(0), Butir_2 = character(0),
                `LD Chi-Square` = numeric(0), `p-value` = numeric(0), `Res. Corr` = numeric(0),
                stringsAsFactors = FALSE, check.names = FALSE
              )
            }
            maxv <- suppressWarnings(max(lt[lower.tri(lt)], na.rm = TRUE))
            if (!is.finite(maxv)) maxv <- NA_real_
            list(method = "LD", pairs = pairs, n_flag = nrow(pairs),
                 n_pairs = sum(!is.na(lt)), matrix = m,
                 max_val = maxv, max_label = "LD Chi-Square maksimum",
                 threshold = paste0("p < ", format(alpha_ld, nsmall = 3)))
          }
        }, error = function(e) list(error = e$message))
        rv$ld_results <- res
        shared$ld_results <- res
      })
      # Hasil asumsi ikut tersimpan sesi (folder dataset): agar tetap ada
      # saat sesi dimuat ulang dan bisa masuk laporan PDF.
      tryCatch(ws_autosave(shared, "asumsi"), error = function(e) NULL)
      showNotification("Pemeriksaan independensi lokal selesai.", type = "message", duration = 3)
    })

    output$ui_ld_results <- renderUI({
      req(rv$ld_results)
      res <- rv$ld_results
      if (!is.null(res$error)) {
        return(div(
          class = "output-card eval-section",
          div(class = "output-card-header",
              div(style = "display:flex; align-items:center; gap:10px;",
                  tags$span(class = "section-num", "3"),
                  tags$span(class = "section-title",
                            tags$i(class = "fa-solid fa-link-slash"), " INDEPENDENSI LOKAL"))),
          div(class = "output-card-body",
              div(class = "alert alert-danger", paste("Gagal:", res$error)))
        ))
      }
      ok <- res$n_flag == 0
      is_ld <- identical(res$method, "LD")
      l_ld <- lang_now(shared)
      tr_ld <- function(x) tr_text(x, l_ld)
      tt2_ld <- function(id_txt, en_txt) if (identical(l_ld, "en")) en_txt else id_txt
      ai_txt_ld <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$ld %||% NULL else NULL
      fmtl_ld <- function(x, d = 3) {
        if (is.null(x) || length(x) == 0 || !is.finite(x)) return("-")
        s <- formatC(as.numeric(x), format = "f", digits = d)
        if (identical(l_ld, "en")) s else gsub(".", ",", s, fixed = TRUE)
      }
      cfg_ld2 <- interp_cfg(shared)
      thr_txt <- if (is_ld) paste0("p < ", fmtl_ld(th_val(cfg_ld2, "alpha_ld"), 3))
        else paste0("|Q3| > ", fmtl_ld(th_val(cfg_ld2, "q3_flag"), 2))
      pesan_ld <- if (ok)
        paste0(tt2_ld("Tidak ditemukan pasangan butir yang melampaui kriteria keputusan (",
                      "No item pair exceeded the decision criterion ("), thr_txt,
               tt2_ld("), sehingga independensi lokal dinilai terpenuhi pada kriteria yang digunakan.",
                      "), so local independence is judged satisfied under the criterion applied."))
      else
        paste0(res$n_flag, tt2_ld(" pasangan butir melampaui kriteria keputusan (",
                                   " item pairs exceeded the decision criterion ("), thr_txt,
               tt2_ld("), yang mengindikasikan adanya dependensi lokal pada pasangan-pasangan tersebut.",
                      "), indicating local dependence in those pairs."))
      ld_str <- ld_strength(res, interp_cfg(shared), l_ld)
      div(
        class = "output-card eval-section",
        div(class = "output-card-header",
            style = "display:flex; justify-content:space-between; align-items:center; gap:10px;",
            div(style = "display:flex; align-items:center; gap:10px;",
                tags$span(class = "section-num", "3"),
                tags$span(class = "section-title",
                          tags$i(class = "fa-solid fa-link-slash"), " INDEPENDENSI LOKAL")),
            vonis_badge(if (ok) "baik" else "perhatian", l_ld)),
        div(
          class = "output-card-body",
          div(class = if (ok) "alert alert-success" else "alert alert-warning",
              tags$i(class = if (ok) "fa-solid fa-circle-check" else "fa-solid fa-triangle-exclamation",
                     style = "margin-right:5px;"),
              pesan_ld),
          if (!is.null(ai_txt_ld) && nzchar(ai_txt_ld)) div(
            class = "alert alert-info", style = "padding:14px; margin-bottom:10px;",
            tags$strong(tags$i(class = "fa-solid fa-robot", style = "margin-right:6px;"),
                        tt2_ld("Interpretasi Otomatis (AI)", "Automatic Interpretation (AI)"),
                        span(style = "font-weight:400; font-size:0.75em; color:var(--text-muted); margin-left:8px;",
                             paste0("model: ", shared$ai_cfg$model %||% "-"))),
            tags$br(), tags$br(),
            div(style = "font-size:0.95em; white-space:pre-wrap;", ai_txt_ld)),
          div(style = "font-size:0.88em; line-height:1.6; margin-bottom:8px;",
              tt2_ld("Pemeriksaan independensi lokal bertujuan untuk memastikan tidak ada asosiasi sisa antarbutir setelah kemampuan laten dikontrol.",
                     "The local independence check aims to verify that there is no residual association between items once latent ability is controlled.")),
          if (!is.null(res$n_pairs) && is.finite(res$n_pairs) && res$n_pairs > 0) {
            div(style = "margin-bottom:8px; line-height:1.6;",
                paste0(res$n_flag, " ", tt2_ld("dari", "of"), " ", res$n_pairs, " ",
                       tt2_ld("pasangan butir yang diuji melampaui kriteria keputusan",
                              "tested item pairs exceeded the decision criterion"),
                       " (", fmtl_ld(100 * res$n_flag / res$n_pairs, 1), "%). ",
                       tt2_ld("Proporsi tersebut dibaca bersama magnitudo statistik terbesar berikut sebagai besaran temuan.",
                              "This proportion is read together with the largest statistic below as the magnitude of the findings.")))
          },
          if (nzchar(ld_str)) div(style = "margin-bottom:8px; line-height:1.6;", ld_str),
          div(style = "font-size:0.82em; color:var(--text-muted); margin-bottom:8px; line-height:1.6;",
              if (is_ld) {
                tt2_ld("Statistik LD menguji asosiasi sisa antarbutir; pada sampel besar ia mudah mencapai signifikansi dan pada sampel kecil mudah melewatkan pelanggaran nyata. Dengan demikian, hasil ini dibaca sebagai indikasi awal yang memerlukan penelaahan konten \u2014 misalnya butir yang berbagi stimulus atau membentuk testlet \u2014 dan bukan sebagai vonis akhir atas independensi lokal.",
                       "The LD statistic tests residual associations between items; in large samples it readily reaches significance and in small samples it readily misses genuine violations. The result is therefore read as a preliminary indication requiring content review \u2014 for example, items sharing a stimulus or forming a testlet \u2014 rather than as a final verdict on local independence.")
              } else {
                tt2_ld("Tidak terdapat nilai kritis tunggal untuk Q3: batas 0,20 dan 0,30 sama-sama digunakan sebagai konvensi, dan uji permutasi memberikan nilai kritis yang lebih spesifik terhadap struktur data. Oleh karena itu, tidak terdeteksinya pelanggaran berarti tidak ditemukan asosiasi sisa yang melampaui kriteria, bukan bukti independensi lokal yang mutlak.",
                       "There is no single critical value for Q3: cutoffs of 0.20 and 0.30 are both used as conventions, and permutation tests provide critical values more specific to the data structure. Undetected violations therefore mean that no residual association exceeded the criterion, not proof of absolute local independence.")
              }),
          div(style = "margin-top:4px; margin-bottom:8px;",
              checkboxInput(ns("ld_masuk_pdf"),
                            label = tt2_ld("Sertakan matriks independensi lokal (metode terpilih) pada laporan PDF",
                                           "Include the local independence matrix (selected method) in the PDF report"),
                            value = isTRUE(shared$ld_masuk_pdf %||% TRUE))),
          if (!ok) tagList(
            div(style = "font-size:0.85em; color:var(--text-muted); margin-bottom:6px;",
                paste0(tt2_ld("Statistik terbesar: ", "Largest statistic: "), tr_text(res$max_label, l_ld), ": "),
                tags$strong(fmtl_ld(res$max_val, 3))),
            DTOutput(ns("tbl_ld"))
          ),
          ai_toolbar_ui(ns, l_ld, suffix = "_ld", aktif = isTRUE(shared$ai_mode))
        )
      )
    })

    output$tbl_ld <- renderDT({
      req(rv$ld_results)
      req(is.data.frame(rv$ld_results$pairs))
      pairs <- rv$ld_results$pairs
      l_dt <- lang_now(shared)
      if (identical(l_dt, "en")) {
        cn <- tr_text(colnames(pairs), l_dt)
        if (!any(is.na(cn))) colnames(pairs) <- cn
      }
      datatable(
        pairs,
        rownames = FALSE,
        options = list(pageLength = 10, dom = "frtip"),
        class = "display compact stripe hover",
        style = "bootstrap5"
      )
    })
    
    # Pilihan menyertakan matriks independensi lokal pada laporan PDF
    observeEvent(input$ld_masuk_pdf, {
      shared$ld_masuk_pdf <- isTRUE(input$ld_masuk_pdf)
    }, ignoreInit = TRUE)

    # ================================================
    # KONTEKS & AMBANG INTERPRETASI (dipindah dari halaman Konfigurasi)
    # Hanya untuk dasar pengambilan keputusan interpretasi (kata kategori
    # dan kalimat penilaian pada laporan), bukan untuk estimasi model,
    # kecocokan, maupun penskoran. Kotak parameter yang ditampilkan
    # mengikuti model yang dipilih di halaman Konfigurasi.
    # ================================================
    AMBANG_GROUP_LABEL <- c(
      a    = "Daya beda / diskriminasi (a)",
      b    = "Tingkat kesukaran / letak butir (b)",
      g    = "Tebakan semu (g, hanya tes)",
      info = "Informasi tes & presisi pengukuran",
      rel  = "Reliabilitas menurut tujuan keputusan",
      fit  = "Uji kecocokan butir",
      uni  = "Unidimensionalitas",
      ld   = "Independensi lokal (Q3 / chi-square lokal)",
      n    = "Kelayakan sampel",
      kat  = "Kategori butir politomus (model Rasch non-kumulatif)"
    )
    AMBANG_KATEGORI <- list(
      list(label = "Pengaturan Parameter", groups = c("a", "b", "g", "kat")),
      list(label = "Kualitas Instrumen", groups = c("info", "rel", "n")),
      list(label = "Kecocokan & Asumsi", groups = c("fit", "uni", "ld"))
    )
    dyn_def <- list(
      a = list("2" = c(0.65, 1.35), "3" = c(0.35, 0.65, 1.35), "4" = c(0.35, 0.65, 1.35, 1.71)),
      b = list("2" = c(-0.5, 0.5), "3" = c(-1.5, -0.5, 0.5), "4" = c(-1.5, -0.5, 0.5, 1.5)),
      g = list("1" = c(0.25), "2" = c(0.20, 0.30))
    )
    dyn_max <- c(a = 4L, b = 4L, g = 2L)
    dyn_min <- c(a = 2L, b = 2L, g = 1L)
    dyn_deflt_jml <- c(a = 4L, b = 4L, g = 2L)

    # Daftar kelompok parameter yang relevan dengan model terpilih:
    # 1PL (dan PCM) hanya kesulitan/letak butir (b); 2PL/GRM/GPCM daya beda
    # (a) + kesulitan (b); 3PL/4PL menambah tebakan semu (g).
    model_param_groups <- reactive({
      mods <- toupper(trimws(unlist(strsplit(shared$selected_models %||% character(0), "\\+"))))
      mods <- mods[nzchar(mods)]
      if (!length(mods)) return(c("a", "b", "g"))
      tampil_a <- any(mods %in% c("2PL", "3PL", "4PL", "PC2PL", "PC3PL", "GRM", "GPCM"))
      tampil_g <- any(mods %in% c("3PL", "4PL", "PC3PL"))
      c(if (tampil_a) "a", "b", if (tampil_g) "g")
    })

    jml_read <- function(gr, iso = FALSE) {
      v <- if (iso) isolate(input[[paste0("ambang_jml_", gr)]]) else input[[paste0("ambang_jml_", gr)]]
      v <- suppressWarnings(as.integer(v))
      if (length(v) != 1L || is.na(v)) {
        fb <- suppressWarnings(as.numeric(shiny::isolate(shared$interp[[paste0(gr, "_batas")]])))
        fb <- fb[is.finite(fb)]
        if (length(fb) >= dyn_min[[gr]] && length(fb) <= dyn_max[[gr]]) v <- length(fb)
        else v <- dyn_deflt_jml[[gr]]
      }
      max(dyn_min[[gr]], min(dyn_max[[gr]], v))
    }
    batas_cur <- function(gr, k) {
      defs <- dyn_def[[gr]][[as.character(k)]]
      fb <- shared$interp[[paste0(gr, "_batas")]]
      vapply(seq_len(k), function(i) {
        v <- suppressWarnings(as.numeric(isolate(input[[paste0("ambang_", gr, "_batas_", i)]])))
        if (length(v) == 1L && is.finite(v)) v
        else if (!is.null(fb) && length(fb) >= i && is.finite(suppressWarnings(as.numeric(fb[i])))) as.numeric(fb[i])
        else defs[i]
      }, numeric(1))
    }
    collect_batas <- function(gr) {
      k <- jml_read(gr, iso = TRUE)
      v <- batas_cur(gr, k)
      v <- sort(unique(v[is.finite(v)]))
      if (!length(v)) dyn_def[[gr]][[as.character(k)]] else v
    }
    amb_init_val <- function(key) {
      cur <- isolate(input[[paste0("ambang_", key)]])
      if (!is.null(cur) && length(cur) == 1L && is.finite(suppressWarnings(as.numeric(cur))))
        return(as.numeric(cur))
      v <- shiny::isolate(shared$interp[[key]])
      if (!is.null(v) && length(v) == 1L && is.finite(suppressWarnings(as.numeric(v))))
        return(as.numeric(v))
      IRT_AMBANG_DEFAULT[[key]]
    }

    output$ui_ambang_card <- renderUI({
      l_u <- lang_now(shared)
      ttu <- function(id_txt, en_txt) if (identical(l_u, "en")) en_txt else id_txt
      cur_k <- isolate(input$konteks_instrumen)
      if (is.null(cur_k) || !cur_k %in% c("tes", "non_tes")) cur_k <- isolate(shared$jenis_instrumen)
      if (is.null(cur_k) || !cur_k %in% c("tes", "non_tes")) cur_k <- "tes"
      div(
        class = "output-card eval-section",
        div(class = "output-card-header",
            style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:8px;",
            tags$span(style = "display:flex; align-items:center; gap:10px;",
                      tags$i(class = "fa-solid fa-sliders-horizontal"),
                      tags$span(class = "section-title",
                                tr_text("KONTEKS & AMBANG INTERPRETASI", l_u))),
            div(style = "display:flex; gap:8px; align-items:center;",
                actionButton(ns("btn_ambang_default"), tr_text("Reset", l_u),
                             class = "btn btn-sm btn-outline-secondary",
                             style = "padding:1px 10px; line-height:1.3;"),
                actionButton(ns("help_interp_ambang"), guide_icon(),
                             title = ttu("Bantuan", "Help"),
                             class = "btn btn-sm btn-outline-secondary",
                             style = "padding:1px 8px; line-height:1;"))),
        div(class = "output-card-body",
            div(style = "font-size:0.84em; line-height:1.55; color:var(--text-secondary); margin-bottom:10px;",
                ttu("Bagian ini hanya dipakai sebagai dasar pengambilan keputusan interpretasi (kata kategori dan kalimat penilaian pada laporan), bukan untuk estimasi model, kecocokan, maupun penskoran. Nilai bawaan disediakan; pengguna boleh mengganti jumlah batas maupun nilainya mengikuti referensi yang digunakan.",
                    "This section is used only as the basis for interpretation decisions (category labels and evaluative statements in the report), not for model estimation, fit, or scoring. Default values are provided; users may change the number of bounds and their values according to the references they use.")),
            div(style = "font-size:0.84em; line-height:1.55; color:var(--text-secondary); margin-bottom:10px;",
                ttu("Konteks instrumen menentukan klaim yang boleh muncul di teks interpretasi: instrumen tes memakai kosakata kemampuan, tingkat kesukaran, dan tebakan; instrumen non-tes memakai kosakata responden dan letak butir pada kontinum, tanpa klaim benar-salah atau tebakan.",
                    "The instrument context determines which claims may appear in the interpretation text: a test uses ability, difficulty, and guessing vocabulary; a non-test uses respondent and item-location-on-the-continuum vocabulary, without right/wrong or guessing claims.")),
            tags$label(style = "font-size:0.82em; font-weight:600; color:var(--text-label);",
                       tr_text("Konteks Instrumen", l_u)),
            radioButtons(ns("konteks_instrumen"), label = NULL,
                         choices = stats::setNames(c("tes", "non_tes"),
                           c(ttu("Tes (hasil belajar)", "Test (achievement)"),
                             ttu("Non-tes (angket/skala sikap)", "Non-test (questionnaire/attitude scale)"))),
                         selected = cur_k, width = "100%"),
            div(style = "font-size:0.76em; color:var(--text-muted); margin:-4px 0 10px;",
                ttu("Menentukan klaim yang boleh muncul di teks interpretasi.",
                    "Determines which claims may appear in the interpretation text.")),
            uiOutput(ns("ui_ambang_inputs"))
        )
      )
    })

    output$ui_ambang_inputs <- renderUI({
      l_u <- lang_now(shared)
      ttu <- function(id_txt, en_txt) if (identical(l_u, "en")) en_txt else id_txt
      grs_tampil <- model_param_groups()
      grp_block <- function(gr) {
        metas <- Filter(function(m) identical(m$group, gr), IRT_AMBANG_META)
        lbl_grp <- div(style = "font-size:0.74em; font-weight:700; text-transform:uppercase; color:var(--text-muted); margin:8px 0 2px;",
                       tr_text(AMBANG_GROUP_LABEL[[gr]], l_u))
        if (gr %in% c("a", "b", "g")) {
          tagList(
            div(style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
                lbl_grp,
                actionButton(ns(paste0("btn_bantuan_", gr)), guide_icon(), title = ttu("Bantuan", "Help"),
                             class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")),
            div(style = "display:flex; gap:8px; align-items:flex-end; margin-bottom:2px;",
                div(style = "flex:1; min-width:170px;",
                    numericInput(ns(paste0("ambang_jml_", gr)),
                                 paste0(ttu("Jumlah batas kategori", "Number of category bounds"), " (", gr, ")"),
                                 value = jml_read(gr), min = dyn_min[[gr]], max = dyn_max[[gr]], step = 1, width = "100%")),
                actionButton(ns(paste0("btn_tabel_", gr)), ttu("Lihat Tabel", "View Table"),
                             class = "btn btn-outline-primary btn-sm",
                             style = "margin-bottom:8px;")),
            uiOutput(ns(paste0("ui_batas_", gr))),
            lapply(metas, function(m) {
              numericInput(ns(paste0("ambang_", m$key)), tr_text(m$label_id, l_u),
                           value = amb_init_val(m$key),
                           min = m$min, max = m$max, step = m$step, width = "100%")
            })
          )
        } else {
          if (length(metas) == 0) return(NULL)
          tagList(lbl_grp, lapply(metas, function(m) {
            numericInput(ns(paste0("ambang_", m$key)), tr_text(m$label_id, l_u),
                         value = amb_init_val(m$key),
                         min = m$min, max = m$max, step = m$step, width = "100%")
          }))
        }
      }
      tagList(lapply(AMBANG_KATEGORI, function(kat) {
        # Bagian yang disembunyikan sementara (nilai default tetap berlaku).
        if (kat$label %in% c("Kualitas Instrumen", "Kecocokan & Asumsi")) return(NULL)
        heading <- div(style = "font-size:0.85em; font-weight:700; color:var(--accent); text-transform:uppercase; letter-spacing:0.4px; margin:14px 0 4px; padding-bottom:4px; border-bottom:1px solid var(--border-light);",
                       tr_text(kat$label, l_u))
        if (identical(kat$label, "Pengaturan Parameter")) {
          # Satu box besar berisi box parameter yang relevan dengan model
          # terpilih (1PL: b; 2PL: a+b; 3PL/4PL: a+b+g).
          param_boxes <- lapply(grs_tampil, function(gr) {
            div(style = "flex:1 1 220px; min-width:220px; border:1px solid var(--border-light); border-radius:var(--radius); background:var(--bg-section); padding:10px 12px;",
                grp_block(gr))
          })
          tagList(
            heading,
            div(style = "font-size:0.78em; color:var(--text-muted); margin:4px 0 6px; line-height:1.5;",
                ttu("Parameter yang ditampilkan mengikuti model yang dipilih: 1PL hanya kesulitan (b); 2PL daya beda (a) dan kesulitan (b); 3PL/4PL ditambah tebakan (g); politomus daya beda dan letak butir (PCM hanya letak butir).",
                    "The parameters shown follow the selected models: 1PL shows difficulty (b) only; 2PL shows discrimination (a) and difficulty (b); 3PL/4PL add guessing (g); polytomous shows discrimination and item location (PCM: item location only).")),
            div(style = "border:1px solid var(--border-light); border-radius:var(--radius-lg); background:var(--bg-panel); padding:12px; margin:8px 0 4px;",
                div(style = "display:flex; gap:12px; flex-wrap:wrap; align-items:flex-start;",
                    param_boxes))
          )
        } else {
          grp_blocks <- lapply(kat$groups, grp_block)
          if (all(vapply(grp_blocks, is.null, logical(1)))) return(NULL)
          tagList(heading, grp_blocks)
        }
      }))
    })

    batas_output <- function(gr, minv, maxv, stepv) {
      output[[paste0("ui_batas_", gr)]] <- renderUI({
        k <- jml_read(gr)
        vals <- batas_cur(gr, k)
        lapply(seq_len(k), function(i) {
          numericInput(ns(paste0("ambang_", gr, "_batas_", i)),
                       paste0("Batas ", gr, i),
                       value = vals[i], min = minv, max = maxv, step = stepv, width = "100%")
        })
      })
    }
    batas_output("a", 0.01, 10, 0.05)
    batas_output("b", -4, 4, 0.1)
    batas_output("g", 0, 0.95, 0.01)

    tabel_kategori_modal <- function(gr) {
      k <- jml_read(gr, iso = TRUE)
      bounds <- batas_cur(gr, k)
      konteks_now <- isolate(input$konteks_instrumen) %||% isolate(shared$jenis_instrumen) %||% "tes"
      labs <- kategori_labels(k + 1L, gr, if (identical(gr, "b")) konteks_now else "tes")
      l_now <- lang_now(shared)
      fmtb <- function(x) fp(x, 2, l_now)
      rows <- lapply(seq_len(k + 1L), function(i) {
        interval <- if (i == 1L) paste0(gr, " < ", fmtb(bounds[1]))
          else if (i == k + 1L) paste0(gr, " \u2265 ", fmtb(bounds[k]))
          else paste0(fmtb(bounds[i - 1L]), " \u2264 ", gr, " < ", fmtb(bounds[i]))
        tags$tr(
          tags$td(style = "padding:6px 12px; border:1px solid var(--border-light); text-align:center;", i),
          tags$td(style = "padding:6px 12px; border:1px solid var(--border-light); text-align:center;", interval),
          tags$td(style = "padding:6px 12px; border:1px solid var(--border-light);", tr_text(labs[i], l_now)))
      })
      ttl <- switch(gr,
        a = "Tabel Kategorisasi Daya Beda (a)",
        b = "Tabel Kategorisasi Tingkat Kesukaran (b)",
        "Tabel Kategorisasi Tebakan Semu (g)")
      catatan <- switch(gr,
        a = paste0("Di luar pita kategori: a \u2264 0 dikategorikan negatif dan a > ",
                   fmtb(th_val(interp_cfg(shared), "a_tidak_wajar")), " sebagai ekstrem."),
        g = "Batas bersifat absolut pada skala parameter tebakan (0-1).",
        "")
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-table"), " ", ttl),
        size = "m", easyClose = TRUE, footer = modalButton("Tutup"),
        p("Interval berikut mengikuti nilai batas yang saat ini ditetapkan."),
        tags$table(style = "border-collapse:collapse; width:100%; margin-top:8px;",
                   tags$thead(tags$tr(
                     tags$th(style = "padding:6px 12px; border:1px solid var(--border-light); background:var(--bg-section);", "No"),
                     tags$th(style = "padding:6px 12px; border:1px solid var(--border-light); background:var(--bg-section);", "Interval Kategorisasi"),
                     tags$th(style = "padding:6px 12px; border:1px solid var(--border-light); background:var(--bg-section);", "Nama Kategorisasi"))),
                   tags$tbody(rows)),
        if (nzchar(catatan)) div(style = "font-size:0.82em; color:var(--text-muted); margin-top:8px;", catatan) else NULL
      ))
    }
    observeEvent(input$btn_tabel_a, tabel_kategori_modal("a"))
    observeEvent(input$btn_tabel_b, tabel_kategori_modal("b"))
    observeEvent(input$btn_tabel_g, tabel_kategori_modal("g"))

    # Panduan pengisian kategori per parameter (tombol kompas di label grup)
    panduan_kategori_modal <- function(gr) {
      ttl <- switch(gr,
        a = "Panduan Pengisian: Daya Beda (a)",
        b = "Panduan Pengisian: Tingkat Kesukaran (b)",
        "Panduan Pengisian: Tebakan Semu (g)")
      intro <- switch(gr,
        a = "Pengaturan ini menentukan bagaimana nilai daya beda (a) setiap butir dikelompokkan menjadi kategori pada teks interpretasi. Jumlah batas yang diisi menentukan banyaknya kategori: setiap batas memisahkan satu kategori dari kategori berikutnya.",
        b = "Pengaturan ini menentukan bagaimana letak butir pada skala logit dikelompokkan menjadi kategori. Jumlah batas yang diisi menentukan banyaknya kategori: setiap batas memisahkan satu kategori dari kategori berikutnya.",
        "Pengaturan ini menentukan bagaimana parameter tebakan (g) setiap butir dikelompokkan menjadi kategori. Jumlah batas yang diisi menentukan banyaknya kategori (maksimum dua batas, tiga kategori).")
      kb <- if (identical(gr, "b")) (isolate(input$konteks_instrumen) %||% isolate(shared$jenis_instrumen) %||% "tes") else "tes"
      jb <- isolate(shared$jenis_data) %||% "dikotomus"
      if (identical(gr, "b")) {
        intro <- paste0(
          "Pengaturan ini menentukan bagaimana letak butir pada skala logit dikelompokkan menjadi kategori. Jumlah batas yang diisi menentukan banyaknya kategori: setiap batas memisahkan satu kategori dari kategori berikutnya. ",
          if (identical(kb, "non_tes"))
            "Pada konteks non-tes, kategori tidak lagi disebut mudah, sedang, atau sulit karena respons tidak bersifat benar atau salah; kategori dibaca sebagai posisi butir pada kontinum konstruk, dari rendah ke tinggi. "
          else
            "Pada konteks tes, kategori dibaca dari kemudahan ke kesulitan butir. ",
          if (identical(jb, "poly_ordered"))
            "Untuk butir politomus, kategorisasi memakai generalized difficulty, yaitu rerata ambang kategori butir, sehingga setiap butir memperoleh satu kategori dari rerata ambangnya."
          else if (identical(jb, "campuran"))
            "Untuk data campuran, butir dikotomus dikategorikan dari nilai b-nya, sedangkan butir politomus dikategorikan dari rerata ambang kategorinya; kedua jenis butir memakai pita batas dan nama kategori yang sama."
          else
            "Untuk butir dikotomus, kategori ditentukan langsung dari nilai b setiap butir.")
      }
      langkah <- tags$ul(
        tags$li("Isi ", tags$strong("Jumlah batas kategori"), " (", dyn_min[[gr]], "\u2013", dyn_max[[gr]], ")."),
        tags$li("Isian batas sejumlah itu akan tampil dengan nilai default; sesuaikan nilainya dengan kebutuhan pelaporan. Nilai yang sudah diisi pada posisi yang sama dipertahankan bila jumlah batas diubah."),
        tags$li("Urutan nilai batas harus menaik; aplikasi menjaga keterurutan ini secara otomatis."),
        tags$li("Tekan ", tags$strong("Lihat Tabel"), " untuk melihat interval dan nama kategori yang terbentuk dari batas yang sedang ditetapkan."))
      defs <- dyn_def[[gr]]
      rows_def <- lapply(names(defs), function(kk) {
        kk_int <- as.integer(kk)
        tags$tr(
          tags$td(style = "padding:6px 12px; border:1px solid var(--border-light); text-align:center;", kk_int),
          tags$td(style = "padding:6px 12px; border:1px solid var(--border-light); text-align:center;",
                  paste(kategori_labels(kk_int + 1L, gr, kb), collapse = ", ")),
          tags$td(style = "padding:6px 12px; border:1px solid var(--border-light); text-align:center;",
                  paste(fp(defs[[kk]], 2, "id"), collapse = "; ")))
      })
      makna <- switch(gr,
        a = tagList(
          tags$h6(tags$strong("Makna kategori")),
          tags$ul(
            tags$li("Kategori terendah: butir memberikan informasi yang sangat terbatas hingga terbatas untuk membedakan peserta."),
            tags$li("Kategori tengah: butir memberikan informasi yang memadai hingga baik di sekitar letaknya."),
            tags$li("Kategori tertinggi: butir sangat tajam membedakan peserta di sekitar letaknya.")),
          tags$p("Di luar pita kategori: a \u2264 0 dikategorikan negatif dan a > 4,00 sebagai ekstrem (ambang ekstrem bersifat tetap dan tidak dapat diubah).")),
        b = tagList(
          tags$h6(tags$strong("Makna kategori")),
          tags$ul(
            tags$li("Kategori dengan batas terendah: butir sangat mudah sampai mudah (letak jauh di bawah rata-rata kemampuan)."),
            tags$li("Kategori tengah: butir berkekuatan sedang (letak di sekitar rata-rata kemampuan)."),
            tags$li("Kategori dengan batas tertinggi: butir sulit sampai sangat sulit (letak jauh di atas rata-rata kemampuan).")),
          tags$p("Sebaran theta sampel tetap ditampilkan pada ringkasan distribusi di halaman Hasil sebagai pembanding letak butir.")),
        tagList(
          tags$h6(tags$strong("Makna kategori")),
          tags$ul(
            tags$li("Kategori terendah: tebakan semu rendah, yaitu parameter tebakan berada di bawah wilayah peluang tebakan 1/k."),
            tags$li("Kategori tengah: tebakan semu sedang, berada di wilayah peluang tebakan 1/k."),
            tags$li("Kategori tertinggi: tebakan semu tinggi, berada di atas wilayah peluang tebakan 1/k.")),
          tags$p("Sebagai acuan, peluang tebakan adalah 1/k dari jumlah opsi jawaban. Input penelaahan g di bawah box ini tetap tersedia seperti sebelumnya.")))
      if (identical(gr, "b")) {
        if (identical(kb, "non_tes")) {
          makna <- tagList(
            tags$h6(tags$strong("Makna kategori")),
            tags$p("Pada konteks non-tes, nama kategori tidak lagi memakai istilah mudah, sedang, atau sulit. Karena respons responden tidak dinilai benar atau salah, letak butir dibaca sebagai posisi pada kontinum konstruk yang diukur:"),
            tags$ul(
              tags$li("Kategori terendah: butir terletak pada posisi rendah pada kontinum (sering direspons pada ujung bawah kategori)."),
              tags$li("Kategori tengah: butir terletak di sekitar tengah kontinum."),
              tags$li("Kategori tertinggi: butir terletak pada posisi tinggi pada kontinum (sering direspons pada ujung atas kategori).")),
            if (identical(jb, "poly_ordered")) tags$p("Untuk butir politomus, posisi keseluruhan butir diringkas oleh rerata ambang kategorinya dan dikategorikan menurut rerata tersebut.")
            else if (identical(jb, "campuran")) tags$p("Untuk data campuran, butir dikotomus dikategorikan dari nilai b-nya, sedangkan butir politomus dikategorikan dari rerata ambang kategorinya; nama kategori posisi berlaku sama untuk keduanya.")
            else tags$p("Untuk butir dikotomus, posisi butir dibaca dari nilai b-nya pada skala logit."))
        } else if (identical(jb, "poly_ordered")) {
          makna <- tagList(
            tags$h6(tags$strong("Makna kategori")),
            tags$p("Pada mode tes dengan data politomus, kategorisasi kesulitan memakai generalized difficulty, yaitu rerata ambang kategori setiap butir, agar setiap butir memperoleh satu kategori kesulitan:"),
            tags$ul(
              tags$li("Kategori dengan batas terendah: butir sangat mudah sampai mudah (rerata ambang jauh di bawah rata-rata kemampuan)."),
              tags$li("Kategori tengah: butir berkekuatan sedang (rerata ambang di sekitar rata-rata kemampuan)."),
              tags$li("Kategori dengan batas tertinggi: butir sulit sampai sangat sulit (rerata ambang jauh di atas rata-rata kemampuan).")),
            tags$p("Sebaran theta sampel tetap ditampilkan pada ringkasan distribusi di halaman Hasil sebagai pembanding letak butir."))
        } else if (identical(jb, "campuran")) {
          makna <- tagList(
            tags$h6(tags$strong("Makna kategori")),
            tags$p("Pada mode tes dengan data campuran, setiap butir dikategorikan dengan cara yang sesuai jenisnya: butir dikotomus dari nilai b-nya, butir politomus dari rerata ambang kategorinya (generalized difficulty). Pita batas dan nama kategori yang sama berlaku untuk kedua jenis butir:"),
            tags$ul(
              tags$li("Kategori dengan batas terendah: butir sangat mudah sampai mudah."),
              tags$li("Kategori tengah: butir berkekuatan sedang."),
              tags$li("Kategori dengan batas tertinggi: butir sulit sampai sangat sulit.")),
            tags$p("Sebaran theta sampel tetap ditampilkan pada ringkasan distribusi di halaman Hasil sebagai pembanding letak butir."))
        }
      }
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " ", ttl),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),
        tags$p(intro),
        tags$h6(tags$strong("Cara mengisi")),
        langkah,
        tags$h6(tags$strong("Batas default per jumlah batas")),
        tags$table(style = "border-collapse:collapse; width:100%; margin-top:8px;",
                   tags$thead(tags$tr(
                     tags$th(style = "padding:6px 12px; border:1px solid var(--border-light); background:var(--bg-section);", "Jumlah batas"),
                     tags$th(style = "padding:6px 12px; border:1px solid var(--border-light); background:var(--bg-section);", "Kategori yang terbentuk"),
                     tags$th(style = "padding:6px 12px; border:1px solid var(--border-light); background:var(--bg-section);", "Nilai batas default"))),
                   tags$tbody(rows_def)),
        makna
      ))
    }
    observeEvent(input$btn_bantuan_a, panduan_kategori_modal("a"))
    observeEvent(input$btn_bantuan_b, panduan_kategori_modal("b"))
    observeEvent(input$btn_bantuan_g, panduan_kategori_modal("g"))

    observeEvent(input$btn_ambang_default, {
      for (m in IRT_AMBANG_META) {
        updateNumericInput(session, paste0("ambang_", m$key),
                           value = IRT_AMBANG_DEFAULT[[m$key]])
      }
      for (gr in c("a", "b", "g")) {
        kj <- dyn_deflt_jml[[gr]]
        tryCatch(updateNumericInput(session, paste0("ambang_jml_", gr), value = kj), error = function(e) NULL)
        defs <- dyn_def[[gr]][[as.character(kj)]]
        for (i in seq_along(defs))
          tryCatch(updateNumericInput(session, paste0("ambang_", gr, "_batas_", i), value = defs[[i]]), error = function(e) NULL)
      }
      showNotification("Ambang interpretasi dikembalikan ke nilai default beracuan.",
                       type = "message", duration = 4)
    })

    # Modal bantuan: konteks instrumen (tes/non-tes), penegasan fungsi blok
    # (hanya dasar interpretasi; pengguna boleh mengganti sesuai referensi),
    # dan parameter yang relevan menurut model yang dipilih.
    observeEvent(input$help_interp_ambang, {
      l_h <- lang_now(shared)
      tt2 <- function(id_txt, en_txt) if (identical(l_h, "en")) en_txt else id_txt
      mods <- toupper(trimws(unlist(strsplit(shared$selected_models %||% character(0), "\\+"))))
      mods <- mods[nzchar(mods)]
      has_1pl <- any(mods %in% c("1PL", "RASCH", "PCM"))
      has_2pl <- any(mods %in% c("2PL", "PC2PL"))
      has_34pl <- any(mods %in% c("3PL", "4PL", "PC3PL"))
      has_poly <- any(mods %in% c("GRM", "GPCM", "PCM"))
      grs <- model_param_groups()
      tampil_a <- "a" %in% grs
      tampil_g <- "g" %in% grs
      if (length(mods) == 0L) {
        tampil_a <- TRUE; tampil_g <- TRUE
        has_1pl <- has_2pl <- has_34pl <- has_poly <- TRUE
      }
      fmt_batas <- function(gr) {
        v <- batas_cur(gr, jml_read(gr, iso = TRUE))
        paste(paste0(gr, seq_along(v), " = ", fp(v, 2, l_h)), collapse = ", ")
      }
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " ",
                        tt2("Konteks & Ambang Interpretasi", "Instrument Context & Interpretation Thresholds")),
        size = "l", easyClose = TRUE, footer = modalButton(tt2("Tutup", "Close")),
        tags$div(class = "alert alert-info",
          tags$strong(tt2("Fungsi bagian ini: ", "Purpose of this section: ")),
          tt2("hanya sebagai dasar pengambilan keputusan interpretasi (kata kategori dan kalimat penilaian pada aplikasi dan laporan). Bagian ini tidak mengubah estimasi parameter, kecocokan model, maupun skor peserta. Nilai bawaan disediakan sebagai titik awal; pengguna boleh mengganti jumlah batas maupun nilainya sesuai referensi yang digunakan.",
              "it is only the basis for interpretation decisions (category labels and evaluative statements in the app and report). This section does not change parameter estimates, model fit, or examinee scores. Default values are a starting point; users may change the number of bounds and their values according to the references they use.")),
        tags$h5(tags$strong(tt2("Konteks Instrumen (Tes vs Non-tes)", "Instrument Context (Test vs Non-test)"))),
        tags$ul(
          tags$li(tags$strong(tt2("Tes (hasil belajar): ", "Test (achievement): ")),
                  tt2("instrumen berkunci jawaban benar/salah; interpretasi memakai kosakata kemampuan, tingkat kesukaran, peluang tebakan, dan konsekuensi keputusan atas skor peserta.",
                      "an instrument with right/wrong answer keys; interpretation uses ability, item difficulty, guessing probability, and decision consequences for examinee scores.")),
          tags$li(tags$strong(tt2("Non-tes (angket/skala sikap): ", "Non-test (questionnaire/attitude scale): ")),
                  tt2("instrumen tanpa kunci benar/salah; kosakata bergeser ke responden, diskriminasi kategori, dan letak butir pada kontinum konstruk. Klaim tentang menebak, kunci jawaban, dan benar/salah tidak sah sehingga dilepas dari teks interpretasi.",
                      "an instrument without right/wrong keys; vocabulary shifts to respondents, category discrimination, and item location on the construct continuum. Guessing, answer-key, and right/wrong claims are not valid and are removed from the interpretation text."))
        ),
        tags$p(tt2("Pilihan konteks ini menentukan klaim dan kata kategori mana yang boleh muncul pada teks interpretasi di seluruh halaman dan laporan.",
                   "This context choice determines which claims and category labels may appear in interpretation text across pages and reports.")),
        tags$h5(tags$strong(tt2("Parameter yang relevan per model", "Relevant Parameters by Model"))),
        tags$ul(
          if (has_1pl) tags$li(tags$strong(tt2("1PL (Rasch) / PCM: ", "1PL (Rasch) / PCM: ")),
                  tt2("daya beda dikunci a = 1 untuk semua butir dan tebakan tidak diestimasi, jadi yang tampil hanya tingkat kesulitan/letak butir (b).",
                      "discrimination is fixed at a = 1 for all items and guessing is not estimated, so only item difficulty/location (b) is shown.")),
          if (has_2pl) tags$li(tags$strong(tt2("2PL / GRM / GPCM: ", "2PL / GRM / GPCM: ")),
                  tt2("daya beda (a) dan tingkat kesulitan/letak butir (b) yang tampil; tebakan tidak diestimasi.",
                      "discrimination (a) and difficulty/item location (b) are shown; guessing is not estimated.")),
          if (has_34pl) tags$li(tags$strong(tt2("3PL / 4PL: ", "3PL / 4PL: ")),
                  tt2("daya beda (a), tingkat kesulitan (b), dan tebakan semu (g), seperti yang ditampilkan saat ini.",
                      "discrimination (a), difficulty (b), and guessing (g) are shown, as currently displayed.")),
          if (!has_1pl && !has_2pl && !has_34pl && !has_poly)
            tags$li(tt2("Pilih model pada halaman Konfigurasi untuk melihat parameter yang relevan.",
                        "Select models on the Configuration page to see the relevant parameters."))
        ),
        tags$h5(tags$strong(tt2("Penjelasan tiap parameter (batas aktif saat ini)", "Explanation of Each Parameter (current active bounds)"))),
        tags$ul(
          if (tampil_a) tags$li(tags$strong(tt2("Daya beda / diskriminasi (a): ", "Discrimination (a): ")),
                  tt2("jumlah batas menentukan jumlah kategori simetris (batas + 1). Batas aktif: ",
                      "the number of bounds determines the number of symmetric categories (bounds + 1). Active bounds: "),
                  fmt_batas("a"),
                  tt2(". Kategori terendah berarti butir kurang mampu memisahkan peserta; kategori tertinggi berarti sangat baik memisahkan di sekitar letaknya. a \u2264 0 berarti arah respons berlawanan dengan kontinum, dan a yang sangat besar ditandai ekstrem.",
                      ". The lowest category means the item poorly separates examinees; the highest means it separates very well around its location. a \u2264 0 means the response direction is opposite to the continuum, and very large a is flagged as extreme.")),
          tags$li(tags$strong(tt2("Tingkat kesukaran / letak butir (b): ", "Difficulty / item location (b): ")),
                  tt2("batas aktif: ", "active bounds: "), fmt_batas("b"),
                  tt2(". Pada konteks tes kategori dibaca mudah sampai sulit; pada non-tes dibaca sebagai letak pada kontinum (rendah sampai tinggi). Letak butir dibaca relatif terhadap sebaran theta sampel, bukan dengan cutoff universal.",
                      ". In a test context, categories are read from easy to hard; in a non-test context, as location on the continuum (low to high). Item location is read relative to the sample theta distribution, not against a universal cutoff.")),
          if (tampil_g) tags$li(tags$strong(tt2("Tebakan semu (g): ", "Guessing (g): ")),
                  tt2("batas aktif: ", "active bounds: "), fmt_batas("g"),
                  tt2(". Hanya relevan bila model menaksir g (3PL/4PL) pada konteks tes; dibandingkan secara deskriptif terhadap peluang tebakan 1/k. Nilai g di atas ambang penelaahan diberi peringatan diagnostik.",
                      ". Relevant only when the model estimates g (3PL/4PL) in a test context; compared descriptively against the 1/k guessing probability. g values above the review boundary receive a diagnostic warning."))
        ),
        tags$div(class = "alert alert-warning", style = "margin-bottom:0;",
          tt2("Jumlah batas mengikuti pilihan \u201CJumlah batas kategori\u201D pada tiap kotak parameter; mengubah jumlah batas mengubah banyaknya kategori (batas + 1). Semua perubahan di sini hanya memengaruhi teks interpretasi dan dapat disesuaikan kembali dengan referensi yang digunakan.",
              "The number of bounds follows the \u201CNumber of category bounds\u201D field in each parameter box; changing it changes the number of categories (bounds + 1). All changes here only affect interpretation text and can be re-adjusted to the references used."))
      ))
    })

    # Sinkronkan input ambang/konteks ke shared$interp & shared$jenis_instrumen
    # secara langsung (modul lain membaca interp_cfg(shared)). Hanya berjalan
    # setelah input ambang benar-benar ada di UI.
    ambang_trigger <- shiny::debounce(reactive({
      list(input$konteks_instrumen,
           lapply(IRT_AMBANG_META, function(m) input[[paste0("ambang_", m$key)]]),
           input$ambang_jml_a, input$ambang_jml_b, input$ambang_jml_g,
           lapply(c("a", "b", "g"), function(gr)
             lapply(seq_len(dyn_max[[gr]]), function(i) input[[paste0("ambang_", gr, "_batas_", i)]])))
    }), 300)
    observe({
      req(input$konteks_instrumen)
      ambang_trigger()
      shared$jenis_instrumen <- if (identical(input$konteks_instrumen, "non_tes")) "non_tes" else "tes"
      interp_new <- list()
      for (m in IRT_AMBANG_META) {
        v <- suppressWarnings(as.numeric(input[[paste0("ambang_", m$key)]]))
        if (length(v) == 1L && is.finite(v)) interp_new[[m$key]] <- v
      }
      if (length(interp_new) > 0L) {
        interp_new$a_batas <- collect_batas("a")
        interp_new$b_batas <- collect_batas("b")
        interp_new$g_batas <- collect_batas("g")
        shared$interp <- interp_new
      }
    })

    # Simpan/muat konteks & ambang pada hook modul evaluasi (hook konfigurasi
    # tidak lagi memuat ambang setelah blok ini dipindah ke sini).
    ws_reg_save("evaluasi", function() {
      list(
        konteks_instrumen = input$konteks_instrumen,
        ambang = lapply(IRT_AMBANG_META, function(m)
          input[[paste0("ambang_", m$key)]]),
        jml = list(a = jml_read("a", iso = TRUE), b = jml_read("b", iso = TRUE),
                   g = jml_read("g", iso = TRUE)),
        a_batas = collect_batas("a"),
        b_batas = collect_batas("b"),
        g_batas = collect_batas("g")
      )
    })
    ws_reg_load("evaluasi", function(st) {
      if (is.null(st)) return(invisible(NULL))
      if (!is.null(st$konteks_instrumen))
        tryCatch(updateRadioButtons(session, "konteks_instrumen", selected = st$konteks_instrumen),
                 error = function(e) NULL)
      for (m in IRT_AMBANG_META) {
        v <- st$ambang[[m$key]]
        if (!is.null(v) && length(v) == 1L && is.finite(suppressWarnings(as.numeric(v))))
          tryCatch(updateNumericInput(session, paste0("ambang_", m$key), value = as.numeric(v)),
                   error = function(e) NULL)
      }
      for (gr in c("a", "b", "g")) {
        bv <- suppressWarnings(as.numeric(st[[paste0(gr, "_batas")]]))
        bv <- bv[is.finite(bv)]
        if (length(bv) >= 1L) {
          tryCatch(updateNumericInput(session, paste0("ambang_jml_", gr), value = length(bv)),
                   error = function(e) NULL)
          for (i in seq_along(bv))
            tryCatch(updateNumericInput(session, paste0("ambang_", gr, "_batas_", i), value = bv[i]),
                     error = function(e) NULL)
        }
      }
    })

    # ------------------------------------------------
    # Mode AI: interpretasi + chat terpisah per kartu asumsi
    # (Unidimensionalitas dan Independensi Lokal)
    # ------------------------------------------------
    observeEvent(input$btn_ai_interp_unidim, {
      l_ai <- lang_now(shared)
      if (!ai_cfg_ok(shared)) {
        showNotification(tr_text("Mode AI belum aktif / pengaturan belum lengkap. Buka Pengaturan AI (ikon robot di sidebar).", l_ai),
                         type = "warning", duration = 7)
        return()
      }
      ctx <- tryCatch(ai_context_unidim(shared), error = function(e) "")
      prompt <- paste0(
        "KONTEKS HASIL:\n", ctx, "\n\n",
        "TUGAS: Tulis interpretasi uji unidimensionalitas dalam ",
        if (identical(l_ai, "en")) "English" else "Bahasa Indonesia",
        ": paragraf mengalir yang mencakup (a) bukti per indeks untuk tiap dimensi (MAP, EVR, ECV, DETECT, dan analisis paralel bila tersedia), ",
        "(b) vonis akhir aplikasi dan dasar kombinasinya, ",
        "(c) implikasi praktisnya: apakah penskoran unidimensi per dimensi dapat dilanjutkan, atau bifaktor/MIRT perlu diuji, dan risiko distorsi parameter bila dipaksakan. ",
        "Jangan mengubah vonis aplikasi. Gunakan hanya angka pada konteks. Susun sebagai paragraf mengalir berurutan: ringkasan vonis, bukti numerik terpenting, lalu implikasi dan keterbatasan; tanpa judul atau label bagian.")
      withProgress(message = tr_text("AI menyusun interpretasi\u2026", l_ai), value = 0.4, {
        r <- tryCatch(ai_ask(shared, prompt, ctx, lang = l_ai), error = function(e)
          list(ok = FALSE, message = conditionMessage(e)))
      })
      if (isTRUE(r$ok) && !is.null(r$note)) {
        showNotification(paste0(ai_msg(l_ai, "Jawaban AI ditolak untuk laporan: ",
                                       "AI answer rejected for the report: "),
                                r$note, " ", tr_text("Minta interpretasi baru.", l_ai)),
                         type = "error", duration = 8)
      } else if (isTRUE(r$ok)) {
        shared$ai_interpretasi$unidim <- r$text
        showNotification(tr_text("Interpretasi AI selesai dan dipakai untuk laporan bagian ini.", l_ai),
                         type = "message", duration = 6)
      } else {
        showNotification(r$message, type = "error", duration = 8)
      }
    })

    ai_chat_server(input, output, session, shared, key = "unidim",
                   key_label = "Unidimensionalitas",
                   context_fn = function() tryCatch(ai_context_unidim(shared), error = function(e) ""),
                   chips = c("Apakah data layak dianalisis unidimensi?",
                             "Ringkas bukti MAP/EVR/ECV/DETECT dalam 3 kalimat",
                             "Apa rekomendasi model selanjutnya?"),
                   l_fn = function() lang_now(shared), suffix = "_unidim")

    observeEvent(input$btn_ai_interp_ld, {
      l_ai <- lang_now(shared)
      if (!ai_cfg_ok(shared)) {
        showNotification(tr_text("Mode AI belum aktif / pengaturan belum lengkap. Buka Pengaturan AI (ikon robot di sidebar).", l_ai),
                         type = "warning", duration = 7)
        return()
      }
      ctx <- tryCatch(ai_context_ld(shared), error = function(e) "")
      prompt <- paste0(
        "KONTEKS HASIL:\n", ctx, "\n\n",
        "TUGAS: Tulis interpretasi pemeriksaan independensi lokal dalam ",
        if (identical(l_ai, "en")) "English" else "Bahasa Indonesia",
        ": paragraf mengalir yang mencakup (a) gambaran umum hasil (metode, ambang, berapa pasangan melampaui kriteria), ",
        "(b) pasangan butir terindikasi dan makna substantif yang mungkin (stimulus bersama, testlet, atau keterampilan tambahan yang sama), ",
        "(c) peringatan bahwa indikasi dependensi lokal adalah diagnostik awal: telaah isi mendahului keputusan menggabung/menghapus butir. ",
        "Jangan mengubah status hasil aplikasi. Gunakan hanya angka pada konteks. Susun sebagai paragraf mengalir berurutan: ringkasan vonis, bukti numerik terpenting, lalu implikasi dan keterbatasan; tanpa judul atau label bagian.")
      withProgress(message = tr_text("AI menyusun interpretasi\u2026", l_ai), value = 0.4, {
        r <- tryCatch(ai_ask(shared, prompt, ctx, lang = l_ai), error = function(e)
          list(ok = FALSE, message = conditionMessage(e)))
      })
      if (isTRUE(r$ok) && !is.null(r$note)) {
        showNotification(paste0(ai_msg(l_ai, "Jawaban AI ditolak untuk laporan: ",
                                       "AI answer rejected for the report: "),
                                r$note, " ", tr_text("Minta interpretasi baru.", l_ai)),
                         type = "error", duration = 8)
      } else if (isTRUE(r$ok)) {
        shared$ai_interpretasi$ld <- r$text
        showNotification(tr_text("Interpretasi AI selesai dan dipakai untuk laporan bagian ini.", l_ai),
                         type = "message", duration = 6)
      } else {
        showNotification(r$message, type = "error", duration = 8)
      }
    })

    ai_chat_server(input, output, session, shared, key = "ld",
                   key_label = "Independensi Lokal",
                   context_fn = function() tryCatch(ai_context_ld(shared), error = function(e) ""),
                   chips = c("Pasangan butir mana yang paling bermasalah?",
                             "Ringkas hasil dalam 3 kalimat",
                             "Kapan butir sebaiknya digabung atau dihapus?"),
                   l_fn = function() lang_now(shared), suffix = "_ld")

    # ------------------------------------------------
    # KARTU GENERATE HASIL (dipindah dari sidebar halaman Hasil)
    # ------------------------------------------------
    output$ui_generate_badge <- renderUI({
      if (is.null(shared$active_model_name)) {
        div(class = "alert alert-danger", style = "font-size:0.82em; padding:8px 10px;",
            tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right:5px;"),
            "Model Aktif belum ditetapkan.")
      } else {
        div(class = "alert alert-success", style = "font-size:0.82em; padding:8px 10px;",
            tags$i(class = "fa-solid fa-check-circle", style = "margin-right:5px;"),
            "Model: ", tags$strong(shared$active_model_name))
      }
    })

    observeEvent(input$help_generate, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Tombol Generate Hasil"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p("Tombol ", tags$strong("Generate Hasil"), " berada di bagian bawah halaman ini, setelah hasil uji asumsi. ",
               "Klik tombol ini untuk menghitung dan menampilkan seluruh hasil analisis berbasis model yang sedang aktif; ",
               "setelah ditekan, aplikasi otomatis membuka halaman ", tags$strong("Hasil Analisis"), "."),

        tags$h6(tags$strong("Kapan tombol ini perlu ditekan?")),
        tags$ol(
          tags$li("Setelah kalibrasi model selesai pada halaman ", tags$strong("Evaluasi Model"),
                  " dan model valid telah ditetapkan sebagai model aktif."),
          tags$li("Setiap kali ", tags$strong("model diganti"), " di tabel perbandingan model, agar hasil mengikuti model terbaru."),
          tags$li("Setelah mengubah ", tags$strong("Rentang Theta"), " di sidebar halaman Hasil bila ingin kurva TIF & SEM mengikuti rentang baru.")
        ),

        tags$h6(tags$strong("Apa yang dihitung saat tombol ini ditekan?")),
        tags$ul(
          tags$li(tags$strong("Parameter butir"), " (daya beda, tingkat kesukaran, probabilitas menebak) dari model aktif."),
          tags$li(tags$strong("Uji kecocokan butir"), " (S_X\u00B2 Chi-Square, p-value, status FIT / Tidak FIT)."),
          tags$li(tags$strong("Reliabilitas marjinal"), " dan diagnostik DSS (daya beda negatif, parameter ekstrem, tebakan semu)."),
          tags$li(tags$strong("Fungsi informasi tes (TIF) & SEM"), " sesuai rentang theta yang ditetapkan, beserta interpretasi otomatisnya."),
          tags$li(tags$strong("ICC dan IIF"), " untuk butir-butir tertentu yang dipilih di panel kanan.")
        ),

        tags$h6(tags$strong("Prasyarat")),
        tags$ul(
          tags$li("Tombol hanya berfungsi bila ", tags$strong("model aktif tersedia"),
                  " \u2014 pilih model aktif pada tabel perbandingan di halaman ini terlebih dahulu."),
          tags$li("Bila tombol ditekan tanpa model aktif, aplikasi menampilkan peringatan dan tidak membuka halaman Hasil.")
        ),

        tags$div(class = "alert alert-info", style = "margin-top:8px; margin-bottom:0;",
                 tags$strong("Tips: "), "Setelah hasil muncul, gunakan menu bagian hasil di halaman Hasil (Ringkasan Mutu, Parameter, ICC, IIF, TIF) dan ",
                 "bagian EKSPOR di sidebar untuk mengunduh hasil (.xlsx / laporan PDF)."),
        tags$p("Parameter butir, ICC/IIF, TIF, dan SEM merupakan keluaran pokok evaluasi IRT", theory_citation("Embretson & Reise, 2000; Chalmers, 2012; Susanto et al., 2023"), ".")
      ))
    })

    observeEvent(input$btn_generate, {
      if (is.null(shared$active_model_obj)) {
        showNotification("Model aktif belum ditetapkan. Pilih model aktif di tabel perbandingan terlebih dahulu.",
                         type = "warning", duration = 5)
        return()
      }
      shared$generate_results_tick <- Sys.time()
      updateTabsetPanel(session = parent_session, inputId = "main_nav",
                        selected = "tab_hasil")
    }, ignoreInit = TRUE)

    # ------------------------------------------------
    # OUTPUT AREA
    # ------------------------------------------------
    output$ui_output_area <- renderUI({
      if (!rv$estimation_done) {
        return(div(
          style = "text-align:center; padding:80px 40px; color:var(--text-muted);",
          tags$i(class = "fa-solid fa-flask", style = "font-size:4em; margin-bottom:20px; color:#d1d5db;"),
          tags$br(),
          tags$span(style = "font-size:1.1em; font-weight:500;", "Belum ada hasil estimasi"),
          tags$br(),
          tags$span(style = "display:inline-block; margin-top:10px; padding:8px 16px; border-radius:8px; background:var(--accent-light); border:1.5px solid var(--accent); font-size:0.95em; font-weight:700; color:var(--accent);",
                    tags$i(class = "fa-solid fa-arrow-left", style = "margin-right:6px;"),
                    "Kembali ke halaman Konfigurasi lalu tekan 'Jalankan Pemilihan Model'.")))
      }
      
      tagList(
        div(
          class = "output-card eval-section",
          div(
            class = "output-card-header",
            style = "display:flex; justify-content:space-between; align-items:center;",
            div(style = "display:flex; align-items:center; gap:10px;",
                tags$span(class = "section-num", "1"),
                tags$span(class = "section-title",
                          tags$i(class = "fa-solid fa-table"), " PERBANDINGAN MODEL - PILIH MODEL AKTIF")),
            actionButton(ns("help_compare_interp"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
          ),
          div(
            class = "output-card-body",
            uiOutput(ns("ui_comparison_table")),
            tags$br(),
            uiOutput(ns("ui_compare_interp"))
          )
        ),
        # Pengaturan konteks & ambang interpretasi: setelah rekomendasi
        # model, di atas bagian uji asumsi (dipindah dari halaman Konfigurasi)
        uiOutput(ns("ui_ambang_card")),
        uiOutput(ns("ui_unidim_results")),
        uiOutput(ns("ui_ld_results")),
        # Kartu Generate Hasil: di bawah hasil uji asumsi, mengarahkan
        # pengguna melanjutkan ke kalibrasi/hasil analisis. Tombol memicu
        # generate di modul Hasil lalu otomatis membuka halaman Hasil.
        div(
          class = "output-card eval-section",
          div(
            class = "output-card-header",
            style = "display:flex; justify-content:space-between; align-items:center;",
            div(style = "display:flex; align-items:center; gap:10px;",
                tags$i(class = "fa-solid fa-cogs"),
                tags$span(class = "section-title", "GENERATE HASIL")),
            actionButton(ns("help_generate"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          div(
            class = "output-card-body",
            div(style = "font-size:0.86em; color:var(--text-secondary); margin-bottom:10px;",
                "Lanjutkan ke kalibrasi: klik tombol di bawah untuk menghitung seluruh hasil analisis."),
            actionButton(
              ns("btn_generate"),
              label = tagList(
                tags$i(class = "fa-solid fa-cogs", style = "margin-right:5px;"),
                "Generate Hasil"
              ),
              class = "btn btn-primary btn-block",
              style = "margin-bottom:10px;"
            ),
            uiOutput(ns("ui_generate_badge"))
          )
        )
      )
    })
    
    # ------------------------------------------------
    # Tabel Perbandingan
    # ------------------------------------------------
    output$ui_comparison_table <- renderUI({
      req(rv$comparison_df)
      df <- rv$comparison_df
      
      if (!is.null(shared$selected_models) && length(shared$selected_models) > 0) {
        df <- df[df$Model %in% shared$selected_models, , drop = FALSE]
      }
      
      if (nrow(df) == 0) {
        return(div(style = "text-align:center; padding:20px; color:var(--text-muted); font-size:0.88em;", "Tidak ada model yang dipilih."))
      }

      show_m2 <- isTRUE(shared$fit_m2)
      m2 <- rv$m2_results
      th_r <- function(txt) tags$th(style = "padding:10px 12px; text-align:right;", txt)
      fmt_m2 <- function(x, d = 3) if (is.null(x) || length(x) == 0 || !is.finite(x)) "-" else formatC(x, format = "f", digits = d)

      header <- tags$tr(
        tags$th(style = "padding:10px 12px;", "Model"),
        th_r("LogLik"),
        tags$th(style = "padding:10px 12px; text-align:right;", "AIC"),
        tags$th(style = "padding:10px 12px; text-align:right;", "BIC"),
        if (show_m2) tagList(
          th_r("M2"), th_r("p-value"), th_r("CFI"), th_r("TLI"),
          th_r("SRMR"), th_r("RMSEA")
        ),
        tags$th(style = "padding:10px 12px;", "Status"),
        tags$th(style = "padding:10px 12px; text-align:center;", "Pilih")
      )
      
      rows <- lapply(1:nrow(df), function(i) {
        row <- df[i, ]
        is_failed <- !is.finite(row$AIC) || identical(row$Status, "Gagal Konvergen")
        is_rec <- identical(row$Status, "\U00002B50 Rekomendasi")
        is_active <- !is.null(rv$active_name) && identical(row$Model, rv$active_name)
        row_bg <- if (is_failed) "background:var(--bg-section);" else if (is_active) "background:var(--success-light);" else if (is_rec) "background:#fef9e7;" else ""

        # Klik di mana saja pada baris -> model tersebut dipilih & dijadikan aktif
        click_js <- if (is_failed) NULL else sprintf(
          "var r=this.querySelector('input[type=radio]'); if(r){r.checked=true;} Shiny.setInputValue('%s','%s',{priority:'event'});",
          ns("row_click_model"), row$Model
        )

        tags$tr(
          style = paste0(row_bg, if (is_failed) " color:var(--text-muted);" else " cursor:pointer;"),
          onclick = click_js,
          tags$td(style = "padding:8px 12px; font-weight:600;", row$Model),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono); font-size:0.88em;", fmt_m2(row$LogLik, 2)),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono); font-size:0.88em;", fmt_m2(row$AIC, 2)),
          tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono); font-size:0.88em;", fmt_m2(row$BIC, 2)),
          if (show_m2) {
            g <- m2[[row$Model]]
            td_r <- function(txt) tags$td(style = "padding:8px 12px; text-align:right; font-family:var(--font-mono); font-size:0.85em;", txt)
            tagList(
              td_r(fmt_m2(if (!is.null(g)) g$M2 else NULL, 3)),
              td_r(fmt_m2(if (!is.null(g)) g$p else NULL, 4)),
              td_r(fmt_m2(if (!is.null(g)) g$CFI else NULL, 3)),
              td_r(fmt_m2(if (!is.null(g)) g$TLI else NULL, 3)),
              td_r(fmt_m2(if (!is.null(g)) g$SRMR else NULL, 3)),
              td_r(fmt_m2(if (!is.null(g)) g$RMSEA else NULL, 3))
            )
          },
          tags$td(style = "padding:8px 12px;",
                  if (is_failed) tags$span(class = "status-badge badge-misfit", "\U000026A0 Gagal Konvergen")
                  else if (is_rec && is_active) tags$span(class = "status-badge badge-warning", "\U00002B50 Rekomendasi-Aktif")
                  else if (is_active) tags$span(class = "status-badge badge-fit", "\U00002705 Aktif")
                  else if (is_rec) tags$span(class = "status-badge badge-warning", "\U00002B50 Rekomendasi") else ""
          ),
          tags$td(style = "padding:8px 12px; text-align:center;",
                  tags$input(type = "radio", name = ns("selected_active_model"), value = row$Model,
                             checked = if (is_active) "checked" else NULL,
                             disabled = if (is_failed) "disabled" else NULL,
                             style = if (is_failed) "cursor:not-allowed;" else "accent-color:var(--accent); cursor:pointer;")
          )
        )
      })
      
      tagList(
        div(style = "overflow-x:auto;",
            tags$table(style = "width:100%; border-collapse:collapse; font-size:0.9em; border:1px solid var(--border-light); border-radius:var(--radius-lg);",
                       tags$thead(style = "background:var(--bg-section); border-bottom:2px solid var(--border-medium);", header),
                       tags$tbody(rows))
        ),
        tags$script(HTML(sprintf("
          $(document).on('change', 'input[name=\"%s\"]', function() { Shiny.setInputValue('%s', $(this).val()); });
          $(document).ready(function() { setTimeout(function() { var v = $('input[name=\"%s\"]:checked').val(); if (v) Shiny.setInputValue('%s', v); }, 500); });
        ", ns("selected_active_model"), ns("selected_active_model"), ns("selected_active_model"), ns("selected_active_model"))))
      )
    })
    
  })
}