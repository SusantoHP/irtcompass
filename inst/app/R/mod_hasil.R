# ================================================================
# 3S IRT - mod_hasil.R
# Halaman Hasil Analisis \u2014 Scientific Software Style
# ================================================================

mod_hasil_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(
      class = "sci-layout",
      
      # ===========================================
      # SIDEBAR KIRI: KONTROL
      # ===========================================
      div(
        class = "sci-sidebar",
        
        # --- Rentang Skala Theta (TIF & SEM) ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
            tags$span("RENTANG THETA (TIF & SEM)"),
            actionButton(ns("help_theta_range"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          div(style = "font-size:0.8em; color:var(--text-muted); margin-bottom:8px;",
              "Atur batas theta sebelum generate agar TIF & SEM memakai rentang ini."),
          layout_columns(
            col_widths = c(6, 6),
            numericInput(ns("theta_min"), "Theta Min", value = -4.0, step = 0.5, width = "100%"),
            numericInput(ns("theta_max"), "Theta Max", value = 4.0, step = 0.5, width = "100%")
          )
        ),

        # --- Kontrol arah informasi + peta TIF multidimensi ---
        uiOutput(ns("ui_info_arah_controls")),

        # --- Ekspor ---
        conditionalPanel(
          condition = paste0("output['", ns("results_ready"), "']"),
          div(
            class = "sci-section",
            div(class = "sci-section-title", "EKSPOR"),
            downloadButton(ns("dl_params"), tagList(
              tags$i(class = "fa-solid fa-file-excel", style = "margin-right:5px;"), "Parameter (.xlsx)"),
              class = "btn btn-success btn-block", style = "margin-bottom:6px;"),
            downloadButton(ns("dl_report_pdf"), tagList(
              tags$i(class = "fa-solid fa-file-pdf", style = "margin-right:5px;"), "Laporan PDF"),
              class = "btn btn-primary btn-block")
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
          style = "justify-content:space-between; flex-wrap:wrap; row-gap:10px;",
          div(style = "display:flex; align-items:center; gap:8px;",
              tags$i(class = "fa-solid fa-chart-column"),
              "Hasil Analisis"),
          conditionalPanel(
            condition = paste0("output['", ns("results_ready"), "']"),
            uiOutput(ns("ui_hasil_nav"))
          )
        ),
        
        uiOutput(ns("ui_output_area"))
      )
    )
  )
}

# ================================================================
# SERVER
# ================================================================
mod_hasil_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    rv <- reactiveValues(
      results_ready = FALSE,
      active_result_section = "quality",
      icc_cols = 1L,
      iif_cols = 1L,
      params_df     = NULL,
      item_fit_df   = NULL,
      combined_df   = NULL,
      item_names    = NULL,
      marginal_rel  = NULL,
      warnings_dss  = list()
    )
    
    output$results_ready <- reactive({ rv$results_ready })
    outputOptions(output, "results_ready", suspendWhenHidden = FALSE)

    # ------------------------------------------------
    # Konteks interpretasi (ambang + bahasa + konteks instrumen)
    # ------------------------------------------------
    l_aktif <- current_lang(shared)

    #' Estimasi theta aktif sebagai pembanding letak butir. memakai hasil
    #' Penskoran bila sudah ada, bila belum dihitung sekilas (EAP).
    theta_aktif <- reactive({
      req(shared$active_model_obj)
      te <- shared$theta_estimates
      if (!is.null(te)) {
        kol <- grep("^Theta", names(te), value = TRUE)
        if (length(kol)) return(as.data.frame(te[, kol, drop = FALSE]))
      }
      th <- tryCatch(fscores(shared$active_model_obj), error = function(e) NULL)
      if (is.null(th)) return(NULL)
      as.data.frame(th)
    })

    #' Rentang sebaran theta per dimensi (kuintil 2,5-97,5).
    rentang_dim <- reactive({
      th <- theta_aktif()
      req(th)
      lapply(seq_len(ncol(th)), function(j) sebaran_theta(th[[j]]))
    })

    meta_butir <- reactive({
      req(shared$active_model_obj)
      interp_meta_butir(shared$active_model_obj)
    })

    # ------------------------------------------------
    # Navigasi bagian hasil
    # ------------------------------------------------
    observeEvent(input$nav_hasil_quality, { rv$active_result_section <- "quality" }, ignoreInit = TRUE)
    observeEvent(input$nav_hasil_params,  { rv$active_result_section <- "params" },  ignoreInit = TRUE)
    observeEvent(input$nav_hasil_icc,     { rv$active_result_section <- "icc" },     ignoreInit = TRUE)
    observeEvent(input$nav_hasil_iif,     { rv$active_result_section <- "iif" },     ignoreInit = TRUE)
    observeEvent(input$nav_hasil_tif,     { rv$active_result_section <- "tif" },     ignoreInit = TRUE)
    observeEvent(input$nav_hasil_mirt_tif, { rv$active_result_section <- "mirt_tif" }, ignoreInit = TRUE)
    observeEvent(input$nav_hasil_tif3d, { rv$active_result_section <- "tif3d" }, ignoreInit = TRUE)

    # ------------------------------------------------
    # Sitasi ringkas untuk modal teori halaman Hasil (pola SEMCompass:
    # sitasi sebaris di dalam teks; daftar referensi lengkap di halaman Referensi)
    # ------------------------------------------------
    theory_citation <- function(text) tags$span(style = "font-size:0.88em; color:var(--text-muted); font-style:italic;", paste0(" (", text, ")"))


    # (Kartu "GENERATE HASIL" beserta modal bantuannya dipindah ke halaman
    #  Pemilihan Model dan Pemeriksaan Asumsi, di bawah hasil uji asumsi.)

    # ------------------------------------------------
    # Bantuan: Rentang Theta
    # ------------------------------------------------
    observeEvent(input$help_theta_range, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Rentang Theta (TIF & SEM)"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),
        tags$p("Rentang theta menentukan cakupan skala kemampuan latensial yang divisualisasikan pada kurva ",
               tags$strong("Test Information Function (TIF)"), " dan ", tags$strong("Standard Error of Measurement (SEM)"),
               theory_citation("Embretson & Reise, 2000; Chalmers, 2012"), ". Pemilihan batas yang tepat membuat titik potong skor mudah dibaca."),

        tags$h6(tags$strong("Prinsip umum")),
        tags$ul(
          tags$li("Distribusi kemampuan latensial umumnya mendekati normal, sehingga rentang baku ", tags$code("[-4, 4]"),
                  " sudah cukup untuk menampilkan hampir seluruh kepadatan."),
          tags$li("Titik potong skor yang berada di luar rentang akan terpotong; perlebar batas bila perlu."),
          tags$li("Batas bawah terlalu rendah membuat TIF datar di ekor dan grafik menjadi tidak informatif."),
          tags$li("Batas terlalu sempit menyembunyikan perbedaan TIF/SEM antar butir ekstrem.")
        ),

        tags$h6(tags$strong("Data dikotomus (1PL, 2PL, 3PL, 4PL)")),
        tags$ul(
          tags$li("Gunakan ", tags$code("[-4, 4]"), " sebagai default. Informasi butir umumnya puncak pada -2 sampai 2."),
          tags$li("Butir sangat mudah atau sangat sulit dapat memiliki puncak informasi di luar rentang; persempit sumbu Y bila perlu."),
          tags$li("Perpanjang ke ", tags$code("[-5, 5]"), " bila peserta berkemampuan tinggi/rendah menjadi perhatian utama.")
        ),

        tags$h6(tags$strong("Data politomus (GRM, GPCM, PCM)")),
        tags$ul(
          tags$li("Rentang ", tags$code("[-4, 4]"), " tetap menjadi default."),
          tags$li("Butir politomus umumnya memiliki puncak informasi yang lebih melebar karena kategori respons banyak."),
          tags$li("Perpanjang ke ", tags$code("[-5, 5]"), " bila kategori ekstrem dipakai oleh peserta dengan kemampuan sangat tinggi/rendah.")
        ),

        tags$h6(tags$strong("Data campuran (dikotomus + politomus)")),
        tags$ul(
          tags$li("Rentang harus mencakup puncak informasi ", tags$strong("semua"), " komponen. Mulai dari ", tags$code("[-4, 4]"), "."),
          tags$li("Jika salah satu komponen hanya terukur pada ekor, perluas ke ", tags$code("[-5, 5]"), " atau sesuaikan manual."),
          tags$li("Pemeriksaan TIF total (bukan butir tunggal) berguna untuk melihat cakupan yang benar-benar terukur.")
        ),

        tags$h6(tags$strong("Tautan dengan konversi skor")),
        tags$ul(
          tags$li("Titik potong skor berada pada rentang theta dengan SEM yang kecil dan TIF yang besar."),
          tags$li("Jika titik potong berada di luar rentang, perlebar kedua batas secara simetris.")
        )
      ))
    })

    output$ui_hasil_nav <- renderUI({
      req(rv$results_ready)
      nav_btn <- function(id, section, label, icon, full_label) {
        active <- identical(rv$active_result_section, section)
        actionButton(
          ns(id),
          label = tagList(tags$i(class = icon), " ", label),
          title = full_label,
          class = paste("btn btn-sm", if (active) "btn-primary" else "btn-outline-primary")
        )
      }
      div(
        class = "hasil-nav",
        nav_btn("nav_hasil_quality", "quality", "Ringkasan Mutu", "fa-solid fa-shield-halved",
                "Ringkasan Mutu Pengukuran & Model Aktif"),
        nav_btn("nav_hasil_params", "params", "Parameter & Fit", "fa-solid fa-table",
                "Tabel Parameter Butir, Chi-Square, dan Status Fit"),
        nav_btn("nav_hasil_icc", "icc", "ICC", "fa-solid fa-chart-line",
                "Item Characteristic Curve (ICC)"),
        nav_btn("nav_hasil_iif", "iif", "IIF & SE", "fa-solid fa-chart-area",
                "Item Information Function (IIF) & Standard Error"),
        nav_btn("nav_hasil_tif", "tif", "TIF & SE", "fa-solid fa-chart-area",
                "Test Information Function (TIF) & Standard Error (SE)"),
      )
    })

    # ------------------------------------------------
    # Reset hasil saat model aktif berubah, agar tabel/plot
    # tidak menampilkan campuran model lama dan model baru.
    # Dilewati bila sedang memulihkan workspace (muat sesi).
    # ------------------------------------------------
    observeEvent(shared$active_model_obj, {
      if (isTRUE(shared$ws_restoring)) { shared$ws_restoring <- NULL; return(NULL) }
      rv$results_ready <- FALSE
      rv$active_result_section <- "quality"
      rv$params_df     <- NULL
      rv$item_fit_df   <- NULL
      rv$combined_df   <- NULL
      rv$item_names    <- NULL
      rv$marginal_rel  <- NULL
      rv$warnings_dss  <- list()
      shared$item_params  <- NULL
      shared$item_fit     <- NULL
      shared$marginal_rel <- NULL
    }, ignoreNULL = TRUE)

    # ------------------------------------------------
    # WORKSPACE hook: simpan/muat status modul Hasil
    # ------------------------------------------------
    ws_reg_save("hasil", function() list(
      combined_df  = rv$combined_df,
      params_df    = rv$params_df,
      item_fit_df  = rv$item_fit_df,
      item_names   = rv$item_names,
      marginal_rel = rv$marginal_rel,
      icc_cols     = rv$icc_cols,
      iif_cols     = rv$iif_cols,
      results_ready = rv$results_ready
    ))
    ws_reg_load("hasil", function(st) {
      rv$combined_df   <- st$combined_df
      rv$params_df     <- st$params_df
      rv$item_fit_df   <- st$item_fit_df
      rv$item_names    <- st$item_names
      rv$marginal_rel  <- st$marginal_rel
      rv$icc_cols      <- st$icc_cols
      rv$iif_cols      <- st$iif_cols
      rv$results_ready <- isTRUE(st$results_ready)
    })
    
    # ------------------------------------------------
    # Generate
    # Dipicu oleh tombol "Generate Hasil" di halaman Evaluasi Model
    # (shared$generate_results_tick) maupun input$btn_generate bila ada.
    # ------------------------------------------------
    run_generate <- function() {
      req(shared$active_model_obj)
      mod <- shared$active_model_obj
      
      withProgress(message = "Menghitung hasil...", value = 0, {
        tryCatch({
          
          # Ambang interpretasi aktif (dapat diubah di Konfigurasi)
          cfg_gen   <- interp_cfg(shared)
          konteks_g <- interp_konteks(shared)
          
          # === PARAMETER ===
          incProgress(0.2, detail = "Parameter butir...")
          
          # PERBAIKAN: tryCatch untuk MIRT. Jika IRTpars=TRUE gagal, gunakan FALSE.
          coefs <- tryCatch({
            coef(mod, simplify = TRUE, IRTpars = TRUE)
          }, error = function(e) {
            coef(mod, simplify = TRUE, IRTpars = FALSE)
          })
          
          params <- as.data.frame(coefs$items)
          params$Item <- rownames(params)
          params <- params[, c("Item", setdiff(names(params), "Item"))]
          params <- params[, colSums(is.na(params)) < nrow(params)]
          rv$params_df <- params
          rv$item_names <- params$Item
          
          # === ITEM FIT ===
          incProgress(0.3, detail = "Uji kecocokan butir (S_X2)...")
          fit_result <- tryCatch(itemfit(mod, fit_stats = "S_X2"),
                                 error = function(e) tryCatch(itemfit(mod), error = function(e2) NULL))
          
          if (!is.null(fit_result)) {
            fit_df <- as.data.frame(fit_result)
            
            # Map Item column properly!
            if ("item" %in% names(fit_df)) {
              fit_df$Item <- as.character(fit_df$item)
            } else if ("itemname" %in% names(fit_df)) {
              fit_df$Item <- as.character(fit_df$itemname)
            } else if (nrow(fit_df) == nrow(params)) {
              fit_df$Item <- params$Item
            } else {
              fit_df$Item <- rownames(fit_df)
            }
            
            p_col <- NULL
            for (pc in c("p.S_X2", "p.X2", "p.G2", "p", "p.value", "Pr", "PV1")) {
              if (pc %in% names(fit_df)) { p_col <- pc; break }
            }
            stat_col <- NULL
            for (sc in c("S_X2", "X2", "G2", "Zh", "stat")) {
              if (sc %in% names(fit_df)) { stat_col <- sc; break }
            }
            
            if (!is.null(stat_col)) {
              fit_df$ChiSquare <- round(as.numeric(fit_df[[stat_col]]), 3)
            } else {
              fit_df$ChiSquare <- NA
            }
            
            if (!is.null(p_col)) {
              fit_df$p_value <- round(as.numeric(fit_df[[p_col]]), 4)
              alpha_aktif <- interp_fit_alpha(cfg_gen, nrow(fit_df))
              fit_df$Status <- ifelse(!is.na(fit_df$p_value) & fit_df$p_value > alpha_aktif, "\U00002705 FIT", "\U0000274C Tidak FIT")
            } else {
              fit_df$p_value <- NA
              fit_df$Status <- "Belum Ada Data"
            }
            rv$item_fit_df <- fit_df
          } else {
            showNotification("Uji kecocokan butir (itemfit) tidak tersedia untuk model ini; kolom Chi-Square, p-value, dan Status dilewati.",
                             type = "warning", duration = 8)
          }
          
          # === GABUNGAN (PARAMETER + CHISQUARE + P_VALUE + STATUS) ===
          incProgress(0.15, detail = "Menyusun tabel parameter & fit...")
          combined <- params
          if (!is.null(rv$item_fit_df)) {
            fit_cols <- rv$item_fit_df[, c("Item", intersect(c("ChiSquare","p_value","Status"), names(rv$item_fit_df))), drop = FALSE]
            if (nrow(fit_cols) == nrow(combined) && !all(fit_cols$Item %in% combined$Item)) {
              combined$ChiSquare <- fit_cols$ChiSquare
              combined$p_value   <- fit_cols$p_value
              combined$Status    <- fit_cols$Status
            } else {
              combined <- merge(combined, fit_cols, by = "Item", all.x = TRUE)
            }
          }
          rv$combined_df <- combined

          # === MARGINAL RELIABILITY & DSS CHECKS ===
          incProgress(0.1, detail = "Menghitung reliabilitas marjinal & diagnostik...")
          rxx_val <- tryCatch({
            val <- mirt::marginal_rxx(mod)
            if (length(val) == 1 && is.numeric(val) && !is.nan(val)) round(as.numeric(val), 4) else NULL
          }, error = function(e) NULL)
          rv$marginal_rel <- rxx_val

          # Deteksi Heywood case / parameter ekstrim (ambang dari Konfigurasi)
          dss_warn <- list()
          lim_a   <- th_val(cfg_gen, "a_tidak_wajar")
          lim_g   <- th_val(cfg_gen, "g_perhatian")
          a_cols <- grep("^a[0-9]*$", names(params), value = TRUE)
          if (length(a_cols) > 0) {
            for (ac in a_cols) {
              hi_a <- params$Item[!is.na(params[[ac]]) & params[[ac]] > lim_a]
              neg_a <- params$Item[!is.na(params[[ac]]) & params[[ac]] <= 0.0]
              if (length(hi_a) > 0) {
                dss_warn$high_a <- paste0("Daya beda sangat tinggi (a > ", lim_a, ") terdeteksi pada butir: ", paste(hi_a, collapse = ", "))
              }
              if (length(neg_a) > 0) {
                dss_warn$neg_a <- paste0("Daya beda negatif atau nol (a \u2264 0) terdeteksi pada butir: ", paste(neg_a, collapse = ", "))
              }
            }
          }
          if ("g" %in% names(params)) {
            hi_g <- params$Item[!is.na(params$g) & params$g > lim_g]
            if (length(hi_g) > 0) {
              dss_warn$high_g <- paste0("Parameter tebakan semu yang memerlukan penelaahan (g > ", lim_g, ") terdeteksi pada butir: ", paste(hi_g, collapse = ", "))
            }
          }
          rv$warnings_dss <- dss_warn
          
          shared$item_params <- params
          shared$item_fit <- rv$item_fit_df
          shared$marginal_rel <- rxx_val
          # Bekukan konteks interpretasi untuk laporan PDF: ambang selalu
          # mengikuti konfigurasi yang dipakai saat Generate ini dijalankan,
          # meskipun ambang diubah setelahnya. Bahasa PDF tetap mengikuti
          # bahasa aktif saat unduh.
          shared$interp_snapshot <- list(
            cfg = cfg_gen, konteks = interp_konteks(shared),
            model_name = shared$active_model_name %||% "-",
            alpha_fit = th_val(cfg_gen, "alpha_fit"),
            disimpan = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
          rv$active_result_section <- "quality"
          rv$results_ready <- TRUE
          
          incProgress(0.3, detail = "Selesai!")
          showNotification("Hasil analisis berhasil dihitung!", type = "message", duration = 3)
          tryCatch({
            ws_autosave(shared, "hasil")
            shared$sesi_autosave_tick <- Sys.time()
          }, error = function(e) NULL)
        }, error = function(e) {
          showNotification(paste0("Error Generate: ", e$message), type = "error", duration = 5)
        })
      })
    }

    observeEvent(input$btn_generate, { run_generate() }, ignoreInit = TRUE)
    observeEvent(shared$generate_results_tick, { run_generate() }, ignoreInit = TRUE)
    
    # ------------------------------------------------
    # Output Area (Panel Kanan)
    # ------------------------------------------------
    output$ui_output_area <- renderUI({
      if (is.null(shared$active_model_name)) {
        return(div(
          style = "text-align:center; padding:80px 40px; color:var(--text-muted);",
          tags$i(class = "fa-solid fa-chart-column", style = "font-size:4em; margin-bottom:20px; color:#d1d5db;"),
          tags$br(),
          tags$span(style = "font-size:1.1em; font-weight:500;", "Model Aktif belum ditetapkan"),
          tags$br(),
          tags$span(style = "font-size:0.88em;", "Kembali ke halaman Pemilihan Model untuk memilih model aktif.")))
      }
      
      if (!rv$results_ready) {
        return(div(
          style = "text-align:center; padding:80px 40px; color:var(--text-muted);",
          tags$i(class = "fa-solid fa-cogs", style = "font-size:4em; margin-bottom:20px; color:#d1d5db;"),
          tags$br(),
          tags$span(style = "font-size:1.1em; font-weight:500;", "Tekan 'Generate Hasil' di halaman Pemilihan Model dan Pemeriksaan Asumsi untuk memulai kalkulasi"),
          tags$br(),
          tags$span(style = "font-size:0.88em;", paste0("Model Aktif: ", shared$active_model_name))))
      }
      
      # Interpretasi & badge reliabilitas (tier ambang dari Konfigurasi)
      cfg_ui   <- interp_cfg(shared)
      l_ui     <- current_lang(shared)()
      # Radio di dalam renderUI ini dibuat ulang pada setiap render;
      # selected WAJIB mengikuti nilai input terakhir, jika tidak browser
      # me-reset pilihan pengguna (mis. switch 3D mental kembali ke 2D).
      icc_view_sel <- input$icc_view_mode %||% "2d"
      if (!icc_view_sel %in% c("2d", "3d")) icc_view_sel <- "2d"
      iif_view_sel <- input$iif_view_mode %||% "2d"
      if (!iif_view_sel %in% c("2d", "3d")) iif_view_sel <- "2d"
      iif_mode_sel <- input$iif_surf_mode %||% "iif_ise"
      if (!iif_mode_sel %in% c("iif", "ise", "iif_ise")) iif_mode_sel <- "iif_ise"
      tif_mode_sel <- input$tif_surf_mode %||% "tif_se"
      if (!tif_mode_sel %in% c("tif", "tse", "tif_se")) tif_mode_sel <- "tif_se"
      icc_item_sel <- suppressWarnings(as.integer(input$icc_surf_item %||% 1L))
      if (length(icc_item_sel) != 1L || is.na(icc_item_sel) || icc_item_sel < 1L ||
          icc_item_sel > max(1L, length(rv$item_names))) icc_item_sel <- 1L
      iif_item_sel <- suppressWarnings(as.integer(input$iif_surf_item %||% 1L))
      if (length(iif_item_sel) != 1L || is.na(iif_item_sel) || iif_item_sel < 1L ||
          iif_item_sel > max(1L, length(rv$item_names))) iif_item_sel <- 1L
      rel_ui <- if (!is.null(rv$marginal_rel)) {
        val <- rv$marginal_rel
        tier <- kelas_rel(val, cfg_ui)
        kat <- switch(tier,
          consequensial = list(label = tr_text("Sangat tinggi (keputusan berakibat serius)", l_ui), bg = "#dcfce7", color = "#166534"),
          individu      = list(label = tr_text("Tinggi (keputusan individual)", l_ui), bg = "#dcfce7", color = "#166534"),
          riset         = list(label = tr_text("Memadai untuk penelitian", l_ui), bg = "#e0f2fe", color = "#075985"),
          list(label = tr_text("Di bawah acuan", l_ui), bg = "#fee2e2", color = "#991b1b"))
        div(
          style = paste0("text-align:center; padding:12px; background:", kat$bg, "; border-radius:var(--radius); border-left:4px solid ", kat$color, ";"),
          tags$span(style = "font-size:0.8em; color:var(--text-muted); font-weight:600; text-transform:uppercase;", "Reliabilitas Marjinal (Empirical)"), tags$br(),
          tags$span(style = paste0("font-size:1.6em; font-weight:800; color:", kat$color, ";"), format(val, nsmall = 4)), tags$br(),
          tags$span(style = paste0("font-size:0.82em; font-weight:600; color:", kat$color, ";"), kat$label), tags$br(),
          tags$span(style = "font-size:0.74em; color:var(--text-muted);",
                    paste0(tr_text("Acuan", l_ui), ": >= ", sprintf("%.2f", th_val(cfg_ui, "rel_riset")), " ",
                           tr_text("riset", l_ui), "; >= ", sprintf("%.2f", th_val(cfg_ui, "rel_individu")), " ",
                           tr_text("individual", l_ui), "; >= ", sprintf("%.2f", th_val(cfg_ui, "rel_tinggi")), " ",
                           tr_text("keputusan serius", l_ui)))
        )
      } else {
        div(
          style = "text-align:center; padding:12px; background:var(--bg-section); border-radius:var(--radius); border-left:4px solid var(--border-medium);",
          tags$span(style = "font-size:0.8em; color:var(--text-muted); font-weight:600; text-transform:uppercase;", "Reliabilitas Marjinal"), tags$br(),
          tags$span(style = "font-size:1.1em; color:var(--text-muted);", "Tidak Terhitung / Multidimensi Khusus")
        )
      }

      # Kalimat interpretasi reliabilitas (tier ambang dari Konfigurasi)
      rel_status <- local({
        rxx_s <- if (is.null(rv$marginal_rel)) NA_real_ else rv$marginal_rel
        if (length(rxx_s) != 1L || !is.finite(rxx_s)) "belum_diuji"
        else {
          k_s <- kelas_rel(rxx_s, cfg_ui)
          if (k_s %in% c("consequensial", "individu")) "baik"
          else if (identical(k_s, "riset")) "perhatian" else "belum"
        }
      })
      rel_interp_ui <- div(
        style = "margin-top:12px; padding:14px 16px; border:1px solid var(--border-light); border-radius:var(--radius); font-size:0.86em; line-height:1.65; background:var(--bg-panel);",
        tags$strong(tags$i(class = "fa-solid fa-language", style = "margin-right:6px;"),
                    tr_text("Interpretasi Reliabilitas", l_ui)),
        " ", vonis_badge(rel_status, l_ui),
        div(interp_rel_text(if (is.null(rv$marginal_rel)) NA_real_ else rv$marginal_rel, cfg_ui, l_ui))
      )

      # Peringatan DSS (Heywood Cases / Parameter Ekstrim)
      dss_alerts <- if (length(rv$warnings_dss) > 0) {        div(
          class = "alert alert-warning",
          style = "margin-top:12px; font-size:0.86em; line-height:1.6; border-left:4px solid var(--warning);",
          tags$strong(tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right:6px; color:var(--warning);"), "Peringatan DSS (Diagnostik Parameter):"), tags$br(),
          tags$ul(
            style = "margin-bottom:6px; padding-left:20px;",
            lapply(rv$warnings_dss, function(w) tags$li(w))
          ),
          tags$span(style = "color:var(--text-secondary);",
                    "Pengaktifan prior parameter pada halaman Konfigurasi atau penggunaan model dengan kompleksitas yang lebih rendah (misalnya 2PL alih-alih 3PL) patut dipertimbangkan guna menghindari overfitting dan instabilitas estimasi.")
        )
      } else {
        NULL
      }

      show_sec <- function(sec) identical(rv$active_result_section, sec)
      cfg_arah <- if (!is.null(shared$active_model_obj)) info_arah_cfg() else NULL
      l_hasil  <- l_aktif()

      # Switch ON/OFF peta kontur yang rapi dan seragam di kepala kartu
      # permukaan 3D (ICC, IIF & ISE, TIF & SE). Nilai dibaca secara
      # terisolasi agar toggle tidak memicu render ulang seluruh panel.
      map_switch_ui <- function(id, lbl) {
        v <- shiny::isolate(input[[id]])
        if (is.null(v)) v <- TRUE
        div(
          style = "display:flex; align-items:center; gap:8px; padding:3px 8px 3px 10px; border:1px solid var(--border-light); border-radius:8px; background:var(--bg-panel);",
          tags$span(style = "font-size:0.78em; font-weight:600; color:var(--text-label); white-space:nowrap;", lbl),
          shinyWidgets::switchInput(
            ns(id), label = NULL, value = isTRUE(v),
            onLabel = "ON", offLabel = "OFF",
            onStatus = "success", offStatus = "danger",
            size = "small", width = "auto"
          )
        )
      }
      arah_baris <- if (!is.null(cfg_arah) && !is.null(cfg_arah$subjudul)) {
        div(class = "alert alert-secondary", style = "font-size:0.8em; padding:6px 10px; margin-bottom:10px;",
            tags$strong(tr_text("Arah baca: ", l_hasil)), cfg_arah$arah_label,
            if (cfg_arah$arah == "faktor") paste0(" (Theta", cfg_arah$faktor, ")"),
            " ", tr_text("dapat diganti di panel kiri.", l_hasil))
      } else NULL

      tagList(
        # === MODEL & RELIABILITAS INFO ===
        if (show_sec("quality")) div(
          class = "output-card hasil-target",
          id = ns("hasil_quality"),
          div(class = "output-card-header",
              tags$i(class = "fa-solid fa-shield-halved"),
              "Ringkasan Mutu Pengukuran & Model Aktif"),
          div(class = "output-card-body",
              layout_columns(
                col_widths = c(6, 6),
                div(
                  style = "text-align:center; padding:12px; background:var(--success-light); border-radius:var(--radius); border-left:4px solid var(--success);",
                  tags$span(style = "font-size:0.8em; color:var(--text-muted); font-weight:600; text-transform:uppercase;", "Model Aktif"), tags$br(),
                  tags$span(style = "font-size:1.6em; font-weight:800; color:var(--success);", shared$active_model_name), tags$br(),
                  tags$span(style = "font-size:0.82em; color:var(--text-secondary);", "Siap untuk interpretasi & penskoran")
                ),
                rel_ui
              ),
              rel_interp_ui,
              dss_alerts,
              local({
                chk <- asumsi_checklist(shared, cfg_ui, l_ui)
                div(style = "margin-top:12px; padding:14px 16px; border:1px solid var(--border-light); border-radius:var(--radius); background:var(--bg-panel);",
                    tags$strong(tags$i(class = "fa-solid fa-list-check", style = "margin-right:6px;"),
                                tr_text("Checklist Asumsi & Kualitas", l_ui)),
                    tags$table(style = "width:100%; border-collapse:collapse; font-size:0.86em; margin-top:8px;",
                               tags$thead(tags$tr(
                                 tags$th(style = "text-align:left; padding:6px 8px; border-bottom:2px solid var(--border-medium);", tr_text("Pemeriksaan", l_ui)),
                                 tags$th(style = "text-align:left; padding:6px 8px; border-bottom:2px solid var(--border-medium);", tr_text("Status", l_ui)),
                                 tags$th(style = "text-align:left; padding:6px 8px; border-bottom:2px solid var(--border-medium);", tr_text("Keterangan", l_ui)))),
                               tags$tbody(lapply(seq_len(nrow(chk)), function(i) tags$tr(
                                 tags$td(style = "padding:6px 8px; border-bottom:1px solid var(--border-light);", chk$Pemeriksaan[i]),
                                 tags$td(style = "padding:6px 8px; border-bottom:1px solid var(--border-light);", vonis_badge(chk$Status[i], l_ui)),
                                 tags$td(style = "padding:6px 8px; border-bottom:1px solid var(--border-light); color:var(--text-secondary);", chk$Keterangan[i]))))))
              })
          )
        ),
        
        # === PARAMETER BUTIR & FIT ===
        if (show_sec("params")) div(
          class = "output-card hasil-target",
          id = ns("hasil_params"),
          div(class = "output-card-header",
              tags$i(class = "fa-solid fa-table"),
              "Tabel Parameter Butir, Chi-Square, dan Status Fit"),
          div(class = "output-card-body",
              div(style = "overflow-x:auto;", DTOutput(ns("tbl_params"))),
              tags$br(),
              uiOutput(ns("ui_item_fit_summary")),
              tags$br(),
              uiOutput(ns("ui_interp_params")))
        ),
        
        # === ICC ===
        if (show_sec("icc") && !is.null(shared$active_model_obj) &&
            get_model_nfact(shared$active_model_obj) >= 2L) div(
          class = "alert alert-secondary",
          style = "font-size:0.82em; padding:8px 12px; margin-bottom:10px;",
          radioButtons(ns("icc_view_mode"), label = tr_text("Tampilan ICC", l_hasil),
                       choices = c("2D" = "2d", "3D" = "3d"),
                       selected = icc_view_sel, inline = TRUE, width = "100%")
        ),
        if (show_sec("icc") &&
            !identical(input$icc_view_mode %||% "2d", "3d")) {
          ncols_icc <- as.integer(rv$icc_cols %||% 1L)
          n_items_icc <- max(1L, length(rv$item_names))
          nrows_icc <- max(1L, ceiling(n_items_icc / ncols_icc))
          h_icc <- paste0(nrows_icc * 240 + 60, "px")
          div(
            class = "output-card hasil-target",
            id = ns("hasil_icc"),
            div(
              class = "output-card-header",
              style = "display:flex; justify-content:space-between; align-items:center; gap:10px; flex-wrap:wrap;",
              tags$span(style = "display:flex; align-items:center; gap:8px;",
                        tags$i(class = "fa-solid fa-chart-line"),
                        "Item Characteristic Curve (ICC)"),
              div(
                style = "display:flex; gap:4px; flex-wrap:wrap; align-items:center;",
                lapply(1:7, function(n) {
                  active <- identical(ncols_icc, as.integer(n))
                  actionButton(
                    ns(paste0("icc_cols_", n)),
                    label = as.character(n),
                    class = paste("btn btn-sm", if (active) "btn-primary" else "btn-outline-primary"),
                    style = "padding:2px 10px; line-height:1.4; min-width:32px;"
                  )
                }),
                actionButton(ns("help_icc_cols"), guide_icon(), title = "Bantuan",
                             class = "btn btn-sm btn-outline-secondary",
                             style = "padding:2px 8px; line-height:1.4; margin-left:4px;")
              )
            ),
            div(
              class = "output-card-body",
              plotOutput(ns("plot_icc"), height = h_icc)
            )
          )
        },

        # === ICC SURFACE MULTIDIMENSI (per butir terpilih) ===
        if (show_sec("icc") && !is.null(shared$active_model_obj) &&
            get_model_nfact(shared$active_model_obj) >= 2L &&
            identical(input$icc_view_mode %||% "2d", "3d")) div(
          class = "output-card hasil-target",
          id = ns("hasil_icc_surf"),
          div(class = "output-card-header",
              style = "display:flex; justify-content:space-between; align-items:center; gap:10px; flex-wrap:wrap;",
              tags$span(style = "display:flex; align-items:center; gap:8px;",
                        tags$i(class = "fa-solid fa-cube"),
                        tr_text("Permukaan ICC per Butir (Multidimensi)", l_hasil)),
              div(
                style = "display:flex; gap:8px; flex-wrap:wrap; align-items:center;",
                map_switch_ui("icc_surf_contour", tr_text("Peta Kontur", l_hasil)),
                selectInput(ns("icc_surf_item"), label = NULL,
                            choices = stats::setNames(seq_along(rv$item_names), rv$item_names),
                            selected = icc_item_sel, width = "180px"),
                actionButton(ns("help_icc_surf"), guide_icon(), title = "Bantuan",
                             class = "btn btn-sm btn-outline-secondary",
                             style = "padding:2px 8px; line-height:1.4;")
              )),
          div(class = "output-card-body",
              if (get_model_nfact(shared$active_model_obj) <= 7L) tagList(
                plotly::plotlyOutput(ns("plot_icc_surf"), height = "560px"),
                conditionalPanel(
                  condition = sprintf("input['%s'] == true", ns("icc_surf_contour")),
                  plotly::plotlyOutput(ns("plot_icc_contour"), height = "460px")
                ),
                tags$br(),
                uiOutput(ns("ui_icc_surf_settings"))
              ) else div(class = "alert alert-warning", style = "margin-bottom:0;",
                         tr_text("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi.", l_hasil)))
        ),

        # === IIF + SE ===
        if (show_sec("iif") && !is.null(shared$active_model_obj) &&
            get_model_nfact(shared$active_model_obj) >= 2L) div(
          class = "alert alert-secondary",
          style = "font-size:0.82em; padding:8px 12px; margin-bottom:10px;",
          radioButtons(ns("iif_view_mode"), label = tr_text("Tampilan IIF & SE", l_hasil),
                       choices = c("2D" = "2d", "3D" = "3d"),
                       selected = iif_view_sel, inline = TRUE, width = "100%")
        ),
        if (show_sec("iif") &&
            !identical(input$iif_view_mode %||% "2d", "3d")) {
          ncols_iif <- as.integer(rv$iif_cols %||% 1L)
          n_items_iif <- max(1L, length(rv$item_names))
          nrows_iif <- max(1L, ceiling(n_items_iif / ncols_iif))
          h_iif <- paste0(nrows_iif * 240 + 60, "px")
          div(
            class = "output-card hasil-target",
            id = ns("hasil_iif"),
            div(
              class = "output-card-header",
              style = "display:flex; justify-content:space-between; align-items:center; gap:10px; flex-wrap:wrap;",
              tags$span(style = "display:flex; align-items:center; gap:8px;",
                        tags$i(class = "fa-solid fa-chart-area"),
                        "Item Information Function (IIF) & Standard Error"),
              div(
                style = "display:flex; gap:4px; flex-wrap:wrap; align-items:center;",
                lapply(1:7, function(n) {
                  active <- identical(ncols_iif, as.integer(n))
                  actionButton(
                    ns(paste0("iif_cols_", n)),
                    label = as.character(n),
                    class = paste("btn btn-sm", if (active) "btn-primary" else "btn-outline-primary"),
                    style = "padding:2px 10px; line-height:1.4; min-width:32px;"
                  )
                }),
                actionButton(ns("help_iif_cols"), guide_icon(), title = "Bantuan",
                             class = "btn btn-sm btn-outline-secondary",
                             style = "padding:2px 8px; line-height:1.4; margin-left:4px;")
              )
            ),
            div(
              class = "output-card-body",
              arah_baris,
              plotOutput(ns("plot_iif"), height = h_iif)
            )
          )
        },

        # === IIF & ISE SURFACE MULTIDIMENSI (per butir terpilih) ===
        if (show_sec("iif") && !is.null(shared$active_model_obj) &&
            get_model_nfact(shared$active_model_obj) >= 2L &&
            identical(input$iif_view_mode %||% "2d", "3d")) div(
          class = "output-card hasil-target",
          id = ns("hasil_iif_surf"),
          div(class = "output-card-header",
              style = "display:flex; justify-content:space-between; align-items:center; gap:10px; flex-wrap:wrap;",
              tags$span(style = "display:flex; align-items:center; gap:8px;",
                        tags$i(class = "fa-solid fa-cube"),
                        tr_text("IIF & ISE per Butir (Multidimensi)", l_hasil)),
              div(
                style = "display:flex; gap:8px; flex-wrap:wrap; align-items:center;",
                map_switch_ui("iif_surf_contour", tr_text("Peta Kontur", l_hasil)),
                selectInput(ns("iif_surf_item"), label = NULL,
                            choices = stats::setNames(seq_along(rv$item_names), rv$item_names),
                            selected = iif_item_sel, width = "180px"),
                actionButton(ns("help_iif_surf"), guide_icon(), title = "Bantuan",
                             class = "btn btn-sm btn-outline-secondary",
                             style = "padding:2px 8px; line-height:1.4;")
              )),
          div(class = "output-card-body",
              if (get_model_nfact(shared$active_model_obj) <= 7L) tagList(
                radioButtons(ns("iif_surf_mode"), label = NULL,
                             choices = c("IIF saja" = "iif", "ISE saja" = "ise",
                                         "IIF & ISE" = "iif_ise"),
                             selected = iif_mode_sel, inline = TRUE, width = "100%"),
                plotly::plotlyOutput(ns("plot_iif_surf"), height = "560px"),
                conditionalPanel(
                  condition = sprintf("input['%s'] == true", ns("iif_surf_contour")),
                  plotly::plotlyOutput(ns("plot_iif_contour"), height = "460px")
                ),
                tags$br(),
                uiOutput(ns("ui_iif_surf_settings"))
              ) else div(class = "alert alert-warning", style = "margin-bottom:0;",
                         tr_text("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi.", l_hasil)))
        ),

        # === TIF & SE ===
        # Unidimensi: kurva TIF & SE direksional 2D (dengan titik potong).
        # Multidimensi (2-7 faktor): permukaan 3D kondisional dengan radio
        # mode di atas gambar dan pengaturan di bawah gambar (pola Rmd);
        # tombol nav lama Peta TIF / TIF 3D dilebur ke halaman ini.
        if (show_sec("tif")) div(
          class = "output-card hasil-target",
          id = ns("hasil_tif"),
          div(class = "output-card-header",
              style = "display:flex; justify-content:space-between; align-items:center; gap:10px; flex-wrap:wrap;",
              tags$span(style = "display:flex; align-items:center; gap:8px;",
                        tags$i(class = "fa-solid fa-chart-area"),
                        if (is.null(shared$active_model_obj) ||
                            get_model_nfact(shared$active_model_obj) < 2L)
                          "Test Information Function (TIF) & SE (dengan Titik Potong)"
                        else
                          tr_text("Test Information Function (TIF) & SE (Multidimensi)", l_hasil)),
              if (!is.null(shared$active_model_obj) &&
                  get_model_nfact(shared$active_model_obj) >= 2L &&
                  get_model_nfact(shared$active_model_obj) <= 7L)
                map_switch_ui("tif_surf_contour", tr_text("Peta Kontur", l_hasil))),
          div(class = "output-card-body",
              if (is.null(shared$active_model_obj) ||
                  get_model_nfact(shared$active_model_obj) < 2L) tagList(
                arah_baris,
                plotOutput(ns("plot_tif"), height = "420px")
              ) else if (get_model_nfact(shared$active_model_obj) <= 7L) tagList(
                radioButtons(ns("tif_surf_mode"), label = NULL,
                             choices = c("TIF saja" = "tif", "TSE saja" = "tse",
                                         "TIF & TSE" = "tif_se"),
                             selected = tif_mode_sel, inline = TRUE, width = "100%"),
                plotly::plotlyOutput(ns("plot_tif_surf"), height = "580px"),
                conditionalPanel(
                  condition = sprintf("input['%s'] == true", ns("tif_surf_contour")),
                  plotly::plotlyOutput(ns("plot_tif_contour"), height = "460px")
                ),
                tags$br(),
                uiOutput(ns("ui_tif_surf_settings")),
                uiOutput(ns("ui_tif_surf_interp"))
              ) else div(class = "alert alert-warning", style = "margin-bottom:0;",
                         tr_text("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi.", l_hasil)))
        ),
        
        # === INTERPRETASI TIF ===
        if (show_sec("tif") &&
            (is.null(shared$active_model_obj) ||
             get_model_nfact(shared$active_model_obj) < 2L)) div(
          class = "output-card",
          div(class = "output-card-header",
              tags$i(class = "fa-solid fa-lightbulb"),
              "Interpretasi Fungsi Informasi Tes (TIF)"),
          div(class = "output-card-body", uiOutput(ns("ui_tif_interpretasi")))
        )
      )
    })
    
    # ------------------------------------------------
    # Tabel Parameter & Fit
    # ------------------------------------------------
    output$tbl_params <- renderDT({
      req(rv$combined_df)
      df <- rv$combined_df
      num_cols <- sapply(df, is.numeric)
      df[num_cols] <- lapply(df[num_cols], function(x) round(x, 3))
      
      tbl <- datatable(df,
                       options = list(pageLength = 15, scrollX = TRUE, dom = "frtip",
                                      language = list(search = "Cari:")),
                       rownames = FALSE, class = "display compact stripe hover",
                       style = "bootstrap5", filter = "top"
      )
      if ("Status" %in% names(df)) {
        tbl <- tbl %>%
          formatStyle("Status",
                      backgroundColor = styleEqual(
                        c("\U00002705 FIT", "\U0000274C Tidak FIT"), c("#dcfce7", "#fef2f2")),
                      color = styleEqual(
                        c("\U00002705 FIT", "\U0000274C Tidak FIT"), c("#15803d", "#b91c1c")),
                      fontWeight = "bold")
      }
      tbl
    })
    
    # ------------------------------------------------
    # Penjelasan & Interpretasi Item Fit (Requirement 4)
    # ------------------------------------------------
    output$ui_item_fit_summary <- renderUI({
      req(rv$combined_df)
      df <- rv$combined_df
      
      if (!"Status" %in% names(df)) {
        return(div(style = "color:var(--text-muted); font-size:0.88em;", "Item fit tidak tersedia."))
      }
      
      n_total <- nrow(df)
      n_fit <- sum(df$Status == "\U00002705 FIT", na.rm = TRUE)
      n_misfit <- sum(df$Status == "\U0000274C Tidak FIT", na.rm = TRUE)
      misfit_items <- df$Item[df$Status == "\U0000274C Tidak FIT"]

      # Ambang aktif (dapat diubah di Konfigurasi) untuk kalimat di bawah
      cfg_fit <- interp_cfg(shared)
      l_fit <- l_aktif()
      trf <- function(x) tr_text(x, l_fit)
      txt_alfa <- interp_alfa_label(cfg_fit, n_total, l_fit)
      batas_a_rendah <- format(cfg_fit$a_batas[1] %||% th_val(cfg_fit, "a_sangat_rendah"), nsmall = 2)
      n_min <- format(th_val(cfg_fit, "n_total_min"), nsmall = 0, trim = TRUE)
      
      tagList(
        layout_columns(col_widths = c(4, 4, 4),
                       div(class = "metric-box",
                           div(class = "metric-value", n_total),
                           div(class = "metric-label", "Total Butir")),
                       div(class = "metric-box",
                           div(class = "metric-value", style = "color:var(--success);", n_fit),
                           div(class = "metric-label", "FIT")),
                       div(class = "metric-box",
                           div(class = "metric-value", style = "color:var(--danger);", n_misfit),
                           div(class = "metric-label", "Tidak FIT"))
        ),
        tags$br(),
        
        if (n_misfit == 0) {
          div(class = "alert alert-success", style = "padding:16px; font-size:0.9em; line-height:1.6;",
              div(style = "font-weight:700; font-size:1.05em; margin-bottom:6px;",
                  tags$i(class = "fa-solid fa-circle-check", style = "margin-right:6px;"),
                  "Seluruh Butir Memenuhi Kriteria Kecocokan Model (FIT)", " ", vonis_badge("baik", l_fit)),
              div("Berdasarkan uji kecocokan butir (S-X2, ", txt_alfa, "), seluruh ", tags$strong(paste0(n_total, " ", trf("butir"))),
                  " ", trf("memenuhi kriteria kecocokan model. Instrumen dengan demikian dapat digunakan untuk penskoran tanpa penghapusan atau revisi butir pada sesi ini.")))
        } else {
          div(
            style = "padding:18px; border-radius:var(--radius-lg); background:var(--warning-light); border-left:4px solid var(--warning); font-size:0.88em; line-height:1.7; color:var(--text-primary);",
            div(style = "font-weight:700; font-size:1.02em; color:var(--warning); margin-bottom:8px;",
                tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right:6px;"),
                paste0("Sebanyak ", n_misfit, " butir belum memenuhi kriteria kecocokan (FIT): ", paste(misfit_items, collapse = ", "), "."), " ", vonis_badge("perhatian", l_fit)),
            local({
              mag <- interp_misfit_magnitudes(df, l_fit)
              if (!is.null(mag)) div(style = "margin-bottom:10px;", mag) else NULL
            }),
            p(style = "margin-bottom:10px;",
              "Status ", tags$strong("Tidak FIT"), " pada suatu butir tidak merupakan perintah otomatis untuk menghapus butir yang bersangkutan. Keputusan untuk mempertahankan, merevisi, atau menghapus butir perlu mempertimbangkan bukti psikometrik dan teoretis berikut."),
            
            div(style = "background:var(--bg-panel); padding:12px 14px; border-radius:var(--radius); border:1px solid var(--border-light); margin-bottom:10px;",
                tags$strong("Pertimbangan untuk Mempertahankan Butir:"),
                tags$ul(style = "margin-top:4px; margin-bottom:0; padding-left:20px;",
                  tags$li(tags$strong("Cakupan blueprint dan validitas isi: "), "apabila butir mengukur indikator esensial yang tidak terwakili oleh butir lain, penghapusannya dapat merusak cakupan domain yang dispesifikasikan dalam blueprint tes."),
                  tags$li(tags$strong("Sensitivitas sampel besar: "), "pada sampel yang besar (N > ", n_min, "), statistik chi-square cenderung sangat sensitif dan dapat menghasilkan nilai-p di bawah alpha meskipun deviasi kurva butir secara praktis sangat kecil."),
                  tags$li(tags$strong("Peluang revisi kualitatif: "), "butir yang misfit seringkali dapat diperbaiki melalui penyempurnaan redaksi, penyesuaian distraktor, atau perbaikan kunci jawaban tanpa harus dibuang.")
                )
            ),
            
            div(style = "background:var(--bg-panel); padding:12px 14px; border-radius:var(--radius); border:1px solid var(--border-light);",
                tags$strong("Pertimbangan untuk Merevisi atau Menghapus Butir:"),
                tags$ul(style = "margin-top:4px; margin-bottom:0; padding-left:20px;",
                  tags$li(tags$strong("Daya beda yang buruk atau negatif: "), "apabila nilai daya beda (a) berada di bawah batas kategori pertama (a < ", batas_a_rendah, ") atau negatif, butir tidak mampu membedakan peserta dengan kemampuan tinggi dan rendah secara memadai. Batas ini dapat diubah pada halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi)."),
                  tags$li(tags$strong("Ambiguitas atau kunci ganda: "), "apabila setelah penelaahan kualitatif butir terbukti membingungkan, memiliki lebih dari satu kunci jawaban yang dapat dibenarkan, atau menimbulkan dependensi lokal yang parah.")
                )
            ),
            
            div(style = "margin-top:10px; font-weight:600; color:var(--warning);",
                "Dengan demikian, penelaahan substansi materi butir dilakukan terlebih dahulu sebelum keputusan akhir mengenai retensi atau penghapusan butir ditetapkan.")
          )
        }
      )
    })
    
    # ------------------------------------------------
    # Interpretasi parameter per butir (ambang aktif + konteks)
    # ------------------------------------------------
    # Versi data murni (tanpa UI): dipakai oleh laporan HTML agar Rmd
    # tidak perlu mengetahui fungsi interpretasi internal.
    report_item_narratives <- reactive({
      req(rv$params_df, shared$active_model_obj)
      cfg <- interp_cfg(shared)
      l   <- l_aktif()
      t   <- ik_terms(interp_konteks(shared))
      nf  <- get_model_nfact(shared$active_model_obj)

      rows <- interp_uraikan_params(rv$params_df, nfact = nf)
      if (length(rows) == 0L) return(NULL)

      meta <- tryCatch(meta_butir(), error = function(e) NULL)
      frek_all <- tryCatch(interp_frek_kategori(shared$raw_data), error = function(e) NULL)
      rd <- tryCatch(rentang_dim(), error = function(e) NULL)
      if (is.null(rd) || length(rd) == 0) rd <- list(sebaran_theta(NULL))
      alfa_eff <- interp_fit_alpha(cfg, length(rows))

      fitp <- NULL
      if (!is.null(rv$item_fit_df) && all(c("Item", "p_value") %in% names(rv$item_fit_df))) {
        fitp <- stats::setNames(as.numeric(rv$item_fit_df$p_value),
                                as.character(rv$item_fit_df$Item))
      }
      label_dim <- paste0("F", seq_len(max(1L, nf)))

      lapply(seq_along(rows), function(i) {
        r  <- rows[[i]]
        pv <- if (!is.null(fitp) && r$item %in% names(fitp)) fitp[[r$item]] else NA_real_
        st <- if (is.finite(pv)) (if (pv > alfa_eff) "FIT" else "Tidak FIT") else NA_character_
        mm <- if (!is.null(meta) && i <= nrow(meta)) meta[i, ] else NULL
        if (!is.null(mm) && isTRUE(mm$nominal)) {
          interp_nominal_text(r$item, l)
        } else {
          interp_baris_item(r, cfg, l, t, rentang = rd, fit = st, alpha_eff = alfa_eff,
                            model_kumulatif = if (!is.null(mm)) isTRUE(mm$kumulatif) else TRUE,
                            frek = if (!is.null(frek_all) && i <= length(frek_all)) frek_all[[i]] else NULL,
                            label_dim = if (nf > 1) label_dim else NULL)
        }
      })
    })

    output$ui_interp_params <- renderUI({
      req(rv$params_df, shared$active_model_obj)
      cfg <- interp_cfg(shared)
      l   <- l_aktif()
      t   <- ik_terms(interp_konteks(shared))
      tr1 <- function(x) tr_text(x, l)
      nf  <- get_model_nfact(shared$active_model_obj)

      # Mode AI: teks interpretasi dari AI menggantikan narasi rule-based
      ai_txt <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$hasil %||% NULL else NULL
      # Tombol interpretasi AI & chat hanya tampil saat Mode AI ON.
      toolbar <- if (isTRUE(shared$ai_mode)) div(
        style = "display:flex; justify-content:flex-end; gap:8px; margin: 10px 0 4px 0;",
        actionButton(ns("btn_ai_interp"),
                     tagList(tags$i(class = "fa-solid fa-robot", style = "margin-right:5px;"),
                             tr1("Interpretasi AI")),
                     class = "btn btn-outline-primary btn-sm"),
        actionButton(ns("ai_chat_open"),
                     tagList(tags$i(class = "fa-solid fa-comments", style = "margin-right:5px;"),
                             tr1("Chat")),
                     class = "btn btn-outline-secondary btn-sm")) else NULL
      chk_lampiran <- div(style = "margin-top:8px;",
                          checkboxInput(ns("pdf_lampiran_butir"),
                                        label = tr1("Sertakan interpretasi per-butir lengkap sebagai lampiran pada laporan PDF"),
                                        value = isTRUE(shared$pdf_lampiran_butir %||% FALSE)))

      if (!is.null(ai_txt) && nzchar(ai_txt)) {
        return(div(
          class = "alert alert-light",
          style = "padding:16px; font-size:0.88em; line-height:1.7; border:1px solid var(--border-light);",
          div(style = "font-weight:700; margin-bottom:6px; display:flex; justify-content:space-between; align-items:center;",
              span(tags$i(class = "fa-solid fa-robot", style = "margin-right:6px;"), tr1("Interpretasi Parameter Butir (AI)"),
                   span(style = "font-weight:400; font-size:0.75em; color:var(--text-muted); margin-left:8px;",
                        paste0("model: ", shared$ai_cfg$model %||% "-")))),
          div(style = "font-size:0.95em; white-space:pre-wrap;", ai_txt),
          chk_lampiran,
          toolbar
        ))
      }

      rows <- interp_uraikan_params(rv$params_df, nfact = nf)
      req(length(rows) > 0)

      meta <- tryCatch(meta_butir(), error = function(e) NULL)
      frek_all <- tryCatch(interp_frek_kategori(shared$raw_data), error = function(e) NULL)
      rd <- tryCatch(rentang_dim(), error = function(e) NULL)
      if (is.null(rd) || length(rd) == 0) rd <- list(sebaran_theta(NULL))
      alfa_eff <- interp_fit_alpha(cfg, length(rows))

      fitp <- NULL
      if (!is.null(rv$item_fit_df) && all(c("Item", "p_value") %in% names(rv$item_fit_df))) {
        fitp <- stats::setNames(as.numeric(rv$item_fit_df$p_value),
                                as.character(rv$item_fit_df$Item))
      }
      label_dim <- paste0("F", seq_len(max(1L, nf)))

      kartu <- lapply(seq_along(rows), function(i) {
        r  <- rows[[i]]
        pv <- if (!is.null(fitp) && r$item %in% names(fitp)) fitp[[r$item]] else NA_real_
        st <- if (is.finite(pv)) (if (pv > alfa_eff) "FIT" else "Tidak FIT") else NA_character_
        mm <- if (!is.null(meta) && i <= nrow(meta)) meta[i, ] else NULL
        isi <- if (!is.null(mm) && isTRUE(mm$nominal)) {
          interp_nominal_text(r$item, l)
        } else {
          interp_baris_item(r, cfg, l, t, rentang = rd, fit = st, alpha_eff = alfa_eff,
                            model_kumulatif = if (!is.null(mm)) isTRUE(mm$kumulatif) else TRUE,
                            frek = if (!is.null(frek_all) && i <= length(frek_all)) frek_all[[i]] else NULL,
                            label_dim = if (nf > 1) label_dim else NULL)
        }
        div(style = "padding:10px 12px; border:1px solid var(--border-light); border-radius:var(--radius); margin-bottom:8px; font-size:0.86em; line-height:1.6; background:var(--bg-panel); color:var(--text-primary);",
            tags$strong(r$item),
            lapply(as.character(isi), function(s) div(s)))
      })

      ka <- vapply(rows, function(r) kelas_a(r$a[1], cfg), character(1))
      kb <- vapply(seq_along(rows), function(i)
        kelas_b(suppressWarnings(mean(rows[[i]]$b[is.finite(rows[[i]]$b)])), cfg, rd[[min(i, length(rd))]]), character(1))

      div(
        class = "alert alert-light",
        style = "padding:16px; font-size:0.88em; line-height:1.6; border:1px solid var(--border-light);",
        div(style = "font-weight:700; margin-bottom:6px;",
            tags$i(class = "fa-solid fa-language", style = "margin-right:6px;"),
            tr1("Interpretasi Parameter Butir")),
        div(style = "font-size:0.92em; color:var(--text-secondary); margin-bottom:10px;",
            tr1("Teks di bawah disusun dari ambang yang aktif di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi); mengganti ambang atau konteks instrumen langsung mengubah teks ini tanpa menghitung ulang estimasi."),
            " ", tr1("Konteks aktif"), ": ",
            tags$strong(if (identical(t$konteks, "non_tes")) tr1("Non-tes (angket/skala)") else tr1("Tes (hasil belajar)"))),
        div(style = "margin-bottom:10px;",
            interp_item_counts_text(ka, cfg, l, t$a_label), tags$br(),
            interp_b_counts_text(kb, rd[[1]], cfg, l, t$konteks)),
        div(style = "max-height:420px; overflow-y:auto; padding-right:4px;", kartu),
        chk_lampiran,
        toolbar
      )
    })

    # Pilihan lampiran per-butir pada laporan PDF (persist ke shared sesi)
    observeEvent(input$pdf_lampiran_butir, {
      shared$pdf_lampiran_butir <- isTRUE(input$pdf_lampiran_butir)
    }, ignoreInit = TRUE)

    # ------------------------------------------------
    # Mode AI: hasilkan interpretasi + chat (bagian Hasil)
    # ------------------------------------------------
    observeEvent(input$btn_ai_interp, {
      l <- l_aktif()
      if (!ai_cfg_ok(shared)) {
        showNotification(tr_text("Mode AI belum aktif / pengaturan belum lengkap. Buka Pengaturan AI (ikon robot di sidebar).", l),
                         type = "warning", duration = 7)
        return()
      }
      ctx <- tryCatch(ai_context_hasil(shared), error = function(e) "")
      prompt <- paste0(
        "KONTEKS HASIL:\n", ctx, "\n\n",
        "TUGAS: Tulis interpretasi hasil analisis IRT untuk bagian Parameter Butir dalam ",
        if (identical(l, "en")) "English" else "Bahasa Indonesia",
        ": paragraf mengalir yang mencakup (a) gambaran umum distribusi daya beda dan kesukaran butir, ",
        "(b) butir yang bermasalah (tidak FIT, diskriminasi ekstrem/rendah) beserta alasan statistiknya, ",
        "(c) implikasi praktis untuk perbaikan instrumen. Jangan mengubah status FIT yang diberikan. ",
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
        shared$ai_interpretasi$hasil <- r$text
        showNotification(tr_text("Interpretasi AI selesai dan dipakai untuk laporan bagian ini.", l),
                         type = "message", duration = 6)
      } else {
        showNotification(r$message, type = "error", duration = 8)
      }
    })

    ai_chat_server(input, output, session, shared, key = "hasil",
                   key_label = "Hasil Analisis",
                   context_fn = function() tryCatch(ai_context_hasil(shared), error = function(e) ""),
                   chips = c("Butir mana yang paling bermasalah dan mengapa?",
                             "Ringkas hasil dalam 3 kalimat",
                             "Saran tindak lanjut perbaikan instrumen"),
                   l_fn = l_aktif)


    # ------------------------------------------------
    # ICC grid columns
    # ------------------------------------------------
    lapply(1:7, function(n) {
      observeEvent(input[[paste0("icc_cols_", n)]], {
        rv$icc_cols <- as.integer(n)
      }, ignoreInit = TRUE)
    })

    # Panduan pemilihan jumlah kolom grafik (ICC & IIF), dwibahasa dinamis
    panduan_cols_modal <- function(jenis = c("icc", "iif")) {
      jenis <- match.arg(jenis)
      l_p <- lang_now(shared)
      tt2 <- function(id_txt, en_txt) if (identical(l_p, "en")) en_txt else id_txt
      judul <- if (identical(jenis, "icc"))
        tt2("Cara Menampilkan Grafik ICC", "How to Display ICC Graphs")
      else
        tt2("Cara Menampilkan Grafik IIF & SE", "How to Display IIF & SE Graphs")
      nama_grafik <- if (identical(jenis, "icc"))
        tt2("kurva karakteristik butir (ICC)", "item characteristic curves (ICC)")
      else
        tt2("kurva informasi butir dan galat baku (IIF & SE)", "item information curves and standard errors (IIF & SE)")
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " ", judul),
        size = "l", easyClose = TRUE, footer = modalButton(tt2("Tutup", "Close")),
        tags$p(tt2(
          paste0("Tombol angka 1 sampai 7 di sisi kanan judul mengatur banyaknya ", nama_grafik,
                 " yang ditampilkan berdampingan dalam satu baris (jumlah kolom grid). "),
          paste0("The numbered buttons 1 to 7 at the right of the title control how many ", nama_grafik,
                 " are displayed side by side in one row (the number of grid columns). "))),
        tags$h6(tags$strong(tt2("Cara menggunakan", "How to use"))),
        tags$ul(
          tags$li(tt2("Pilih salah satu angka; grafik langsung disusun ulang tanpa perhitungan ulang estimasi.",
                      "Pick a number; the graph is rearranged immediately without re-estimation.")),
          tags$li(tt2("Angka kecil (1-2): setiap butir tampil besar dan terperinci, cocok untuk menelaah kurva satu butir secara saksama.",
                      "Small numbers (1-2): each item is shown large and detailed, suitable for examining one item curve closely.")),
          tags$li(tt2("Angka besar (5-7): seluruh butir terlihat sekaligus dalam tata letak ringkas, cocok untuk gambaran umum pola antar butir.",
                      "Large numbers (5-7): all items are visible at once in a compact layout, suitable for an overall picture across items.")),
          tags$li(tt2("Tinggi area grafik menyesuaikan otomatis agar setiap butir tetap berukuran sama.",
                      "The graph area height adjusts automatically so every item keeps the same size."))),
        tags$p(style = "margin-bottom:0;",
               tt2("Pengaturan ini hanya mengubah tata letak tampilan dan tersimpan pada sesi analisis; tidak memengaruhi parameter, kecocokan, maupun isi laporan.",
                   "This setting only changes the display layout and is stored with the analysis session; it does not affect parameters, fit, or report content."))
      ))
    }
    observeEvent(input$help_icc_cols, panduan_cols_modal("icc"))
    observeEvent(input$help_iif_cols, panduan_cols_modal("iif"))

    # Panduan kartu permukaan multidimensi (ICC / IIF & ISE), dwibahasa
    panduan_surf_modal <- function(jenis = c("icc", "iif")) {
      jenis <- match.arg(jenis)
      l_p <- lang_now(shared)
      tt2 <- function(id_txt, en_txt) if (identical(l_p, "en")) en_txt else id_txt
      is_icc <- identical(jenis, "icc")
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " ",
                        tt2(if (is_icc) "Permukaan ICC Multidimensi" else "Permukaan IIF & ISE Multidimensi",
                            if (is_icc) "Multidimensional ICC Surface" else "Multidimensional IIF & ISE Surface")),
        size = "l", easyClose = TRUE, footer = modalButton(tt2("Tutup", "Close")),
        tags$p(tt2("Halaman ini memiliki dua tampilan untuk model multidimensi: kurva 2D (semua butir) dan permukaan 3D (satu butir terpilih). Switch \"Tampilan\" di atas kartu memilih salah satunya \u2014 hanya tampilan terpilih yang ditampilkan.",
                   "This page has two views for multidimensional models: 2D curves (all items) and a 3D surface (one selected item). The \"View\" switch above the cards selects one of them \u2014 only the selected view is displayed.")),
        tags$h6(tags$strong(tt2("Switch kontur & pilih butir di kepala kartu", "Contour switch & item picker in the card header"))),
        tags$p(tt2("Di sisi kanan judul ada switch \"Peta Kontur\" untuk menampilkan atau menyembunyikan peta kontur 2D di bawah surface, dan dropdown pilih butir untuk memilih butir yang digambar pada permukaan. Keduanya menggantikan pengaturan yang sebelumnya berada di bawah gambar.",
                   "At the right of the title there is a \"Contour Map\" switch to show or hide the 2D contour map below the surface, and an item dropdown to choose the item drawn on the surface. Both replace controls that were previously below the figure.")),
        tags$h6(tags$strong(tt2("Pengaturan di bawah gambar", "Settings below the figure"))),
        tags$ul(
          tags$li(tt2("Sumbu X dan Y adalah dua faktor yang menjadi bidang permukaan; faktor lainnya dikunci pada nilai slider faktor beku.",
                     "Axes X and Y are the two factors forming the surface plane; the remaining factors are held at their frozen-slider values.")),
          tags$li(tt2("Batas theta per faktor dan resolusi grid menentukan rentang dan kerapatan permukaan.",
                     "Theta bounds per factor and grid resolution determine the surface range and density.")),
          if (is_icc)
            tags$li(tt2("Untuk butir politomus, setiap kategori digambar sebagai permukaan probabilitas tersendiri pada bidang yang sama.",
                       "For polytomous items, each category is drawn as its own probability surface on the same plane."))
          else
            tags$li(tt2("Gunakan radio mode di atas gambar untuk memilih IIF saja, ISE saja, atau keduanya (dual surface).",
                       "Use the mode radio above the figure to choose IIF only, ISE only, or both (dual surface).")),
          tags$li(tt2("Aktifkan switch Peta Kontur (ON/OFF) di kepala kartu untuk melihat bidang yang sama sebagai kontur 2D di bawah permukaan 3D.",
                     "Turn on the Contour Map ON/OFF switch in the card header to see the same plane as a 2D contour below the 3D surface."))
        ),
        tags$p(style = "margin-bottom:0;",
               tt2("Pengaturan permukaan hanya mengubah tampilan kartu ini (dan gambar permukaan pada PDF mengikuti pengaturan yang sama); parameter dan kecocokan model tidak berubah.",
                   "Surface settings only change this card's display (and the surface figures in the PDF follow the same settings); model parameters and fit are unaffected."))
      ))
    }
    observeEvent(input$help_icc_surf, panduan_surf_modal("icc"))
    observeEvent(input$help_iif_surf, panduan_surf_modal("iif"))

    
    # ------------------------------------------------
    # MIRT Helper Functions
    # ------------------------------------------------
    build_theta_matrix <- function(mod, grid_seq, arah = NULL, faktor = 1L) {
      nf <- get_model_nfact(mod)
      if (nf == 1) {
        matrix(grid_seq, ncol = 1)
      } else if (identical(arah, "faktor")) {
        th <- matrix(0, nrow = length(grid_seq), ncol = nf)
        th[, min(max(as.integer(faktor), 1L), nf)] <- grid_seq
        th
      } else {
        matrix(rep(grid_seq, nf), ncol = nf)
      }
    }

    # ICC MIRT: variasikan dimensi dengan loading terkuat, dimensi lain = 0
    build_icc_theta <- function(item_obj, grid_seq, nf) {
      if (nf == 1) return(matrix(grid_seq, ncol = 1))
      pn <- tryCatch(item_obj@parnames, error = function(e) NULL)
      pv <- tryCatch(item_obj@par, error = function(e) NULL)
      a_idx <- if (!is.null(pn)) grep("^a[0-9]+$", pn) else integer(0)
      nd <- 1L
      if (length(a_idx) > 0 && !is.null(pv)) {
        vals <- abs(pv[a_idx])
        vals[!is.finite(vals)] <- 0
        nd <- which.max(vals)
        nd <- min(nd, nf)
      }
      th <- matrix(0, nrow = length(grid_seq), ncol = nf)
      th[, nd] <- grid_seq
      th
    }

    # Argumen `degrees` pada mirt adalah sudut antara sumbu baca dan tiap faktor
    # laten; bobot informasi tiap faktor adalah kuadrat kosinus sudutnya. Hanya
    # vektor kosinus berpanjang 1 yang menghasilkan angka berskala banding,
    # sedangkan rep(45, nf) adalah default bawaan mirt (itemplot, plot_mixture)
    # yang membesar seiring nf. Kedua konvensi disediakan lewat pilihan arah.
    arah_degrees <- function(nf, arah, faktor = 1L) {
      if (nf <= 1L) return(NULL)
      if (identical(arah, "mirt45")) return(rep(45, nf))
      if (identical(arah, "faktor")) {
        dg <- rep(90, nf)
        dg[min(max(as.integer(faktor), 1L), nf)] <- 0
        return(dg)
      }
      rep(acos(1 / sqrt(nf)) * 180 / pi, nf)
    }

    # Sudut untuk peta kondisional: 45 derajat pada dua sumbu yang dipetakan
    # (vektor satuan pada bidang itu), 90 derajat pada sumbu yang dikunci.
    arah_degrees_peta <- function(nf, axis_x, axis_y) {
      dg <- rep(90, nf)
      dg[c(axis_x, axis_y)] <- 45
      dg
    }

    ARAH_INFO_LABEL <- c(
      satuan = "Diagonal satuan (semua faktor bergerak bersama)",
      mirt45 = "Konvensi mirt 45\u00B0 (khusus 2 faktor)",
      faktor = "Satu faktor saja (kondisional pada faktor lain = 0)"
    )

    info_arah_cfg <- reactive({
      mod <- shared$active_model_obj
      req(mod)
      nf <- get_model_nfact(mod)
      l  <- l_aktif()
      arah <- input$info_arah
      if (length(arah) != 1L || is.na(arah) || !nzchar(arah) ||
          !arah %in% names(ARAH_INFO_LABEL)) arah <- "satuan"
      # Konvensi 45 derajat hanya berupa vektor satuan untuk 2 faktor.
      # Untuk 3+ faktor, cos^2(45) + ... > 1 sehingga informasi terinflasi.
      if (nf > 2L && identical(arah, "mirt45")) arah <- "satuan"
      if (nf <= 1L) arah <- "unidim"
      f <- suppressWarnings(as.integer(input$info_faktor %||% 1L))
      if (length(f) != 1L || is.na(f) || f < 1L || f > nf) f <- 1L
      label_id <- if (arah == "unidim") "" else tr_text(ARAH_INFO_LABEL[[arah]], l)
      subjudul <- if (arah == "unidim") NULL else {
        extras <- if (arah == "faktor") paste0(" (", paste0("Theta", f), ")") else ""
        paste0(tr_text("Arah baca: ", l), label_id, extras)
      }
      list(nf = nf, arah = arah, faktor = f,
           faktor_label = paste0("Theta", f),
           degrees = arah_degrees(nf, arah, f),
           arah_label = label_id, subjudul = subjudul)
    })

    calc_item_info <- function(item_obj, theta_mat, nf, degrees = NULL) {
      if (nf == 1) {
        iteminfo(item_obj, theta_mat)
      } else {
        iteminfo(item_obj, theta_mat, degrees = degrees %||% rep(45, nf))
      }
    }

    calc_test_info <- function(mod, theta_mat, nf, degrees = NULL) {
      if (nf == 1) {
        testinfo(mod, theta_mat)
      } else {
        # Informasi skalar MIRT bersifat direksional. Default rep(45, nf)
        # dipertahankan bila arah tidak diberikan (mis. jalur lama).
        testinfo(mod, theta_mat, degrees = degrees %||% rep(45, nf))
      }
    }

    # ------------------------------------------------
    # Helper: label strip ICC = nama butir + parameter
    # ------------------------------------------------
    make_icc_label <- function(item_name, p_df) {
      if (is.null(p_df) || nrow(p_df) == 0) return(item_name)
      prow <- p_df[p_df$Item == item_name, ]
      if (nrow(prow) == 0) return(item_name)
      pn <- setdiff(names(prow), "Item")
      parts <- character(0)
      for (col in pn) {
        v <- prow[[col]]
        if (length(v) == 1L && is.numeric(v) && is.finite(v)) {
          parts <- c(parts, sprintf("%s = %.2f", col, v))
        }
      }
      if (length(parts) == 0) item_name
      else paste0(item_name, "\n", paste(parts, collapse = ", "))
    }

    # ------------------------------------------------
    # Helper: facet ICC (dipakai UI + PDF)
    # ------------------------------------------------
    build_icc_facet <- function(mod, items, params_df, ncols, title = NULL) {
      ncols <- min(max(as.integer(ncols) %||% 1L, 1L), 7L)
      ncols <- min(ncols, length(items))
      if (length(items) == 0) return(NULL)
      grid_theta <- seq(-4, 4, by = 0.05)
      nf <- get_model_nfact(mod)
      df_list <- vector("list", length(items))
      item_labels <- character(length(items))
      has_multi_cat <- FALSE
      for (i in seq_along(items)) {
        item_obj <- extract.item(mod, i)
        theta_mat <- build_icc_theta(item_obj, grid_theta, nf)
        probs <- probtrace(item_obj, theta_mat)
        n_cats <- ncol(probs)
        if (n_cats == 2L) {
          df_list[[i]] <- data.frame(ItemIdx = i, Theta = grid_theta,
                                     Probability = probs[, n_cats], Category = "P1",
                                     stringsAsFactors = FALSE)
        } else {
          has_multi_cat <- TRUE
          df_list[[i]] <- do.call(rbind, lapply(seq_len(n_cats), function(k) {
            data.frame(ItemIdx = i, Theta = grid_theta,
                       Probability = probs[, k], Category = paste0("P", k - 1),
                       stringsAsFactors = FALSE)
          }))
        }
        item_labels[i] <- make_icc_label(items[i], params_df)
      }
      df_plot <- do.call(rbind, df_list)
      df_plot$Item <- factor(items[df_plot$ItemIdx], levels = items)
      names(item_labels) <- items
      # Urutkan kategori secara numerik (P0, P1, P2, ...) dan sediakan
      # palet yang cukup untuk semua kategori (politomus bisa >8 kategori,
      # atau gabungan dikotomus + politomus dalam satu grid).
      kat_levels <- unique(df_plot$Category)
      kat_levels <- kat_levels[order(as.integer(sub("^P", "", kat_levels)))]
      df_plot$Category <- factor(df_plot$Category, levels = kat_levels)
      colors <- c("#4a90d9", "#d93025", "#34a853", "#ea8600",
                  "#8b5cf6", "#06b6d4", "#f59e0b", "#ec4899")
      icc_palette <- function(n) {
        if (n <= 0L) return(character(0))
        if (n <= length(colors)) return(colors[seq_len(n)])
        grDevices::colorRampPalette(colors)(n)
      }
      base_size <- if (ncols == 1L) 13 else if (ncols <= 3L) 11 else 9
      p <- ggplot(df_plot, aes(x = Theta, y = Probability, color = Category)) +
        geom_line(linewidth = if (ncols <= 2L) 1.2 else 0.9) +
        facet_wrap(~ Item, ncol = ncols,
                   labeller = labeller(Item = item_labels)) +
        scale_x_continuous(breaks = seq(-4, 4, 2), limits = c(-4, 4)) +
        scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1)) +
        labs(x = expression(theta), y = "P(\U000003B8)") +
        theme_bw(base_size = base_size) +
        theme(panel.grid.minor = element_blank(),
              panel.border = element_rect(color = "#e5e7eb", fill = NA, linewidth = 0.5),
              axis.text = element_text(color = "#4b5563"),
              strip.background = element_rect(fill = "#eef2ff", color = NA),
              strip.text = element_text(face = "bold", size = base_size - 1, hjust = 0.05),
              legend.position = if (has_multi_cat) "bottom" else "none",
              legend.title = element_blank(),
              plot.margin = margin(6, 6, 6, 6))
      if (length(kat_levels) > 1L) {
        p <- p + scale_color_manual(values = stats::setNames(icc_palette(length(kat_levels)), kat_levels))
        if (has_multi_cat) {
          p <- p + guides(color = ggplot2::guide_legend(nrow = if (length(kat_levels) <= 8L) 1L else 2L))
        }
      } else {
        p <- p + scale_color_manual(values = stats::setNames(colors[1], kat_levels)) +
          guides(color = "none")
      }
      if (!is.null(title)) p <- p + labs(title = title) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5))
      p
    }

    # ------------------------------------------------
    # Helper: facet IIF + SE (dipakai UI + PDF)
    # ------------------------------------------------
    build_iif_facet <- function(mod, items, params_df, ncols, title = NULL, cfg = NULL) {
      ncols <- min(max(as.integer(ncols) %||% 1L, 1L), 7L)
      ncols <- min(ncols, length(items))
      if (length(items) == 0) return(NULL)
      grid_theta <- seq(-4, 4, by = 0.05)
      nf <- get_model_nfact(mod)
      theta_mat <- build_theta_matrix(mod, grid_theta, cfg$arah, cfg$faktor)
      dg <- cfg$degrees
      df_list <- vector("list", length(items))
      item_labels <- character(length(items))
      se_theta <- numeric(length(items))
      min_se   <- numeric(length(items))
      max_info <- numeric(length(items))
      for (i in seq_along(items)) {
        item_obj <- extract.item(mod, i)
        info <- as.numeric(calc_item_info(item_obj, theta_mat, nf, dg))
        se <- 1 / sqrt(pmax(info, 0.001))
        df_list[[i]] <- data.frame(
          ItemIdx = i,
          Theta = rep(grid_theta, 2),
          Value = c(info, se),
          Type = rep(c("Information", "Standard Error"), each = length(grid_theta)),
          stringsAsFactors = FALSE)
        se_safe <- se
        se_safe[!is.finite(se_safe)] <- Inf
        pk <- which.min(se_safe)
        se_theta[i] <- grid_theta[pk]
        min_se[i]   <- if (is.finite(se[pk])) se[pk] else NA_real_
        info_safe <- info
        info_safe[!is.finite(info_safe)] <- -Inf
        max_info[i] <- if (any(is.finite(info))) max(info, na.rm = TRUE) else NA_real_
        item_labels[i] <- paste0(
          make_icc_label(items[i], params_df),
          "\n",
          sprintf("SE min = %.3f  |  Info maks = %.3f", min_se[i], max_info[i])
        )
      }
      df_plot <- do.call(rbind, df_list)
      df_plot$Item <- factor(items[df_plot$ItemIdx], levels = items)
      names(item_labels) <- items
      peaks <- data.frame(Item = factor(items, levels = items),
                          SETheta = se_theta, MinSE = min_se,
                          stringsAsFactors = FALSE)
      base_size <- if (ncols == 1L) 13 else if (ncols <= 3L) 11 else 9
      p <- ggplot(df_plot, aes(x = Theta, y = Value, color = Type, linetype = Type)) +
        geom_line(linewidth = if (ncols <= 2L) 1.2 else 0.9) +
        geom_vline(data = peaks, aes(xintercept = SETheta),
                   color = "#16a34a", linetype = 3, linewidth = 0.5, inherit.aes = FALSE) +
        geom_point(data = peaks, aes(x = SETheta, y = MinSE),
                   color = "#16a34a", shape = 17, size = 2.5, inherit.aes = FALSE) +
        facet_wrap(~ Item, ncol = ncols, scales = "free_y",
                   labeller = labeller(Item = item_labels)) +
        scale_color_manual(values = c("Information" = "#4a90d9", "Standard Error" = "#d93025")) +
        scale_linetype_manual(values = c("Information" = "solid", "Standard Error" = "dashed")) +
        scale_x_continuous(breaks = seq(-4, 4, 2), limits = c(-4, 4)) +
        labs(x = expression(theta), y = tr_text("Nilai", isolate(l_aktif())),
             color = "", linetype = "") +
        theme_bw(base_size = base_size) +
        theme(panel.grid.minor = element_blank(),
              panel.border = element_rect(color = "#e5e7eb", fill = NA, linewidth = 0.5),
              axis.text = element_text(color = "#4b5563"),
              strip.background = element_rect(fill = "#eef2ff", color = NA),
              strip.text = element_text(face = "bold", size = base_size - 1, hjust = 0.05),
              legend.position = "bottom",
              legend.title = element_blank(),
              plot.margin = margin(6, 6, 6, 6))
      if (!is.null(title)) p <- p + labs(title = title) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5))
      p
    }

    # ------------------------------------------------
    # Helper: TIF + SEM plot (dipakai UI + PDF)
    # ------------------------------------------------
    build_tif_plot <- function(mod, t_min, t_max, cfg = NULL) {
      if (t_min >= t_max) t_min <- t_max - 1.0
      grid_seq <- seq(t_min, t_max, by = 0.02)
      nf <- get_model_nfact(mod)
      theta_mat <- build_theta_matrix(mod, grid_seq, cfg$arah, cfg$faktor)
      ti <- calc_test_info(mod, theta_mat, nf, cfg$degrees)
      ts <- 1 / sqrt(pmax(ti, 0.001))
      df_plot <- data.frame(
        Theta = rep(grid_seq, 2),
        Value = c(ti, ts),
        Type = rep(c("Test Information (TIF)", "Standard Error (SE)"),
                   each = length(grid_seq)))
      high_idx <- which(ti >= 1.0)
      # Label titik potong ditaruh di pita teratas panel: di sana kedua kurva
      # sedang rendah, jadi tidak menutupi kurva maupun saling tabrakan.
      ymax_kurva <- max(c(ti, ts), na.rm = TRUE)
      p <- ggplot(df_plot, aes(x = Theta, y = Value, color = Type, linetype = Type)) +
        geom_line(linewidth = 1.3) +
        scale_color_manual(values = c("Test Information (TIF)" = "#1e1e2e",
                                       "Standard Error (SE)" = "#d93025")) +
        scale_linetype_manual(values = c("Test Information (TIF)" = "solid",
                                          "Standard Error (SE)" = "dashed")) +
        scale_x_continuous(breaks = seq(floor(t_min), ceiling(t_max), 1), limits = c(t_min, t_max)) +
        labs(title = tr_text("Test Information Function (TIF) & SE (Titik Potong)",
                             isolate(l_aktif())),
             subtitle = cfg$subjudul,
             x = expression(theta), y = tr_text("Nilai Skala (TIF / SEM)", isolate(l_aktif())),
             color = "", linetype = "") +
        theme_minimal(base_size = 13) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5, color = "#1e1e2e"),
              legend.position = "bottom", panel.grid.minor = element_blank())
      if (length(high_idx) > 0) {
        t1 <- grid_seq[min(high_idx)]
        t2 <- grid_seq[max(high_idx)]
        df_pts <- data.frame(
          Theta = c(t1, t2), Value = c(1.0, 1.0),
          Label = c(paste0("\u03B81 = ", round(t1, 2)),
                    paste0("\u03B82 = ", round(t2, 2))))
        p <- p +
          geom_hline(yintercept = 1.0, linetype = "dotted", color = "#9ca3af", linewidth = 0.8) +
          geom_vline(xintercept = c(t1, t2), linetype = "dashed", color = "#8b5cf6", linewidth = 0.9) +
          geom_point(data = df_pts, aes(x = Theta, y = Value),
                     color = "#d93025", size = 4.5, inherit.aes = FALSE) +
          geom_label(data = df_pts,
                     aes(x = Theta, y = ymax_kurva * 0.93, label = Label),
                     color = "#8b5cf6", fill = "white", label.size = 0,
                     fontface = "bold", size = 4.5, inherit.aes = FALSE)
      }
      if (nf >= 2L && !is.null(cfg$subjudul)) {
        p <- p + labs(caption = tr_text(
          "TIF model multidimensi bersifat direksional: angka hanya bermakna bersama arah baca yang dipakai.",
          isolate(l_aktif())))
      }
      p
    }

    # ------------------------------------------------
    # Peta TIF multidimensi: informasi kondisional pada dua sumbu pilihan,
    # faktor lainnya dikunci pada nilai tertentu. Informasi skalar MIRT bersifat
    # direksional, jadi bidang baca memakai 45 derajat pada kedua sumbu yang
    # dipetakan dan 90 derajat pada sumbu terkunci (vektor satuan di bidang itu).
    # Teks label diteruskan dari pemanggil karena grafik dirender sebagai gambar
    # sehingga tidak terjangkau jembatan i18n di sisi DOM.
    # ------------------------------------------------
    build_mirt_theta_grid <- function(nf, axis_x, axis_y, fixed_theta,
                                      theta_min, theta_max, resolution = 40L) {
      if (nf < 2L) stop("Peta TIF multidimensi membutuhkan minimal dua faktor.")
      axis_x <- as.integer(axis_x)
      axis_y <- as.integer(axis_y)
      if (!axis_x %in% seq_len(nf) || !axis_y %in% seq_len(nf) || axis_x == axis_y) {
        stop("Pilih dua faktor sumbu yang berbeda dan valid.")
      }
      resolution <- min(max(as.integer(resolution), 20L), 80L)
      if (!is.finite(theta_min) || !is.finite(theta_max) || theta_min >= theta_max) {
        stop("Rentang theta tidak valid.")
      }
      fixed_theta <- as.numeric(fixed_theta)
      if (length(fixed_theta) != nf) fixed_theta <- rep(0, nf)
      fixed_theta[!is.finite(fixed_theta)] <- 0

      theta_seq <- seq(theta_min, theta_max, length.out = resolution)
      grid <- expand.grid(
        ThetaX = theta_seq,
        ThetaY = theta_seq,
        KEEP.OUT.ATTRS = FALSE,
        stringsAsFactors = FALSE
      )
      theta_mat <- matrix(rep(fixed_theta, each = nrow(grid)),
                          nrow = nrow(grid), ncol = nf)
      theta_mat[, axis_x] <- grid$ThetaX
      theta_mat[, axis_y] <- grid$ThetaY
      colnames(theta_mat) <- paste0("Theta", seq_len(nf))

      list(grid = grid, theta_mat = theta_mat, theta_seq = theta_seq,
           axis_x = axis_x, axis_y = axis_y, fixed_theta = fixed_theta,
           resolution = resolution)
    }

    build_mirt_tif_data <- function(mod, axis_x, axis_y, fixed_theta,
                                    theta_min, theta_max, resolution = 40L) {
      nf <- get_model_nfact(mod)
      spec <- build_mirt_theta_grid(nf, axis_x, axis_y, fixed_theta,
                                    theta_min, theta_max, resolution)
      info <- as.numeric(calc_test_info(mod, spec$theta_mat, nf,
                                       arah_degrees_peta(nf, spec$axis_x, spec$axis_y)))
      info[!is.finite(info)] <- NA_real_
      out <- data.frame(ThetaX = spec$grid$ThetaX, ThetaY = spec$grid$ThetaY,
                        Information = info, stringsAsFactors = FALSE)
      attr(out, "axis_x") <- spec$axis_x
      attr(out, "axis_y") <- spec$axis_y
      attr(out, "fixed_theta") <- spec$fixed_theta
      attr(out, "nfact") <- nf
      attr(out, "resolution") <- spec$resolution
      out
    }

    mirt_tif_subtitle <- function(nf, axis_x, axis_y, fixed_theta, l = "id",
                                  ringkas = FALSE) {
      remaining <- setdiff(seq_len(nf), c(axis_x, axis_y))
      condition_text <- if (length(remaining) == 0L) {
        tr_text("Tidak ada dimensi lain yang dikunci", l)
      } else {
        paste(
          paste0("Theta", remaining, " = ",
                 formatC(fixed_theta[remaining], format = "f", digits = 2)),
          collapse = "; "
        )
      }
      kepala <- paste0(tr_text("Bidang", l), " Theta", axis_x, " x Theta", axis_y, " | ",
                       condition_text)
      if (ringkas) return(kepala)
      paste0(kepala, " | ",
             tr_text("informasi direksional: 45 derajat pada dua sumbu yang dipetakan, 90 derajat pada sumbu terkunci", l))
    }

    build_mirt_tif_heatmap <- function(mod, axis_x, axis_y, fixed_theta,
                                       theta_min, theta_max, resolution = 40L,
                                       l = "id") {
      df <- build_mirt_tif_data(mod, axis_x, axis_y, fixed_theta,
                                theta_min, theta_max, resolution)
      nf <- attr(df, "nfact")
      if (!any(is.finite(df$Information))) {
        stop("Informasi tes tidak dapat dihitung pada grid ini.")
      }
      subtitle <- mirt_tif_subtitle(nf, attr(df, "axis_x"), attr(df, "axis_y"),
                                    attr(df, "fixed_theta"), l, ringkas = TRUE)
      ggplot(df, aes(x = ThetaX, y = ThetaY, fill = Information)) +
        geom_raster(interpolate = TRUE) +
        geom_contour(data = df, aes(x = ThetaX, y = ThetaY, z = Information),
                     color = "white", alpha = 0.62, linewidth = 0.28,
                     na.rm = TRUE, inherit.aes = FALSE) +
        scale_fill_gradientn(
          colors = c("#0b1f3a", "#1769aa", "#20a39e", "#f6bd60", "#e63946"),
          na.value = "transparent"
        ) +
        coord_equal(expand = FALSE) +
        labs(
          title = tr_text("Peta TIF Multidimensi (K-Faktor)", l),
          subtitle = subtitle,
          x = paste0("Theta", attr(df, "axis_x")),
          y = paste0("Theta", attr(df, "axis_y")),
          fill = tr_text("Informasi", l)
        ) +
        theme_minimal(base_size = 13) +
        theme(
          plot.title = element_text(face = "bold", hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5, size = 9, color = "#4b5563"),
          panel.grid = element_blank(),
          legend.position = "bottom"
        )
    }

    # SEM = 1/sqrt(I) pada grid dan arah baca yang sama dengan Peta TIF.
    build_mirt_sem_data <- function(mod, axis_x, axis_y, fixed_theta,
                                    theta_min, theta_max, resolution = 40L) {
      nf <- get_model_nfact(mod)
      spec <- build_mirt_theta_grid(nf, axis_x, axis_y, fixed_theta,
                                    theta_min, theta_max, resolution)
      info <- as.numeric(calc_test_info(mod, spec$theta_mat, nf,
                                        arah_degrees_peta(nf, spec$axis_x, spec$axis_y)))
      sem <- rep(NA_real_, length(info))
      ok <- is.finite(info) & info > 1e-8
      sem[ok] <- 1 / sqrt(pmax(info[ok], 1e-8))
      out <- data.frame(ThetaX = spec$grid$ThetaX, ThetaY = spec$grid$ThetaY,
                        SEM = sem, stringsAsFactors = FALSE)
      attr(out, "axis_x") <- spec$axis_x
      attr(out, "axis_y") <- spec$axis_y
      attr(out, "fixed_theta") <- spec$fixed_theta
      attr(out, "nfact") <- nf
      out
    }

    build_mirt_sem_heatmap <- function(mod, axis_x, axis_y, fixed_theta,
                                       theta_min, theta_max, resolution = 40L,
                                       l = "id") {
      df <- build_mirt_sem_data(mod, axis_x, axis_y, fixed_theta,
                                theta_min, theta_max, resolution)
      if (!any(is.finite(df$SEM))) {
        stop("SEM tidak dapat dihitung pada grid ini.")
      }
      subtitle <- mirt_tif_subtitle(attr(df, "nfact"), attr(df, "axis_x"),
                                    attr(df, "axis_y"), attr(df, "fixed_theta"), l, ringkas = TRUE)
      ggplot(df, aes(x = ThetaX, y = ThetaY, fill = SEM)) +
        geom_raster(interpolate = TRUE) +
        geom_contour(data = df, aes(x = ThetaX, y = ThetaY, z = SEM),
                     color = "white", alpha = 0.62, linewidth = 0.28,
                     na.rm = TRUE, inherit.aes = FALSE) +
        scale_fill_gradientn(
          colors = c("#0b1f3a", "#1769aa", "#20a39e", "#f6bd60", "#e63946"),
          na.value = "transparent"
        ) +
        coord_equal(expand = FALSE) +
        labs(
          title = tr_text("Peta SEM Multidimensi (K-Faktor)", l),
          subtitle = subtitle,
          x = paste0("Theta", attr(df, "axis_x")),
          y = paste0("Theta", attr(df, "axis_y")),
          fill = tr_text("SEM", l)
        ) +
        theme_minimal(base_size = 13) +
        theme(
          plot.title = element_text(face = "bold", hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5, size = 9, color = "#4b5563"),
          panel.grid = element_blank(),
          legend.position = "bottom"
        )
    }

    # ------------------------------------------------
    # Permukaan multidimensi terpadu (ICC / IIF & ISE / TIF & TSE)
    # Pola contoh_data/ICC,IIF, SE, dan TIF.Rmd: surface 3D pada dua sumbu
    # faktor pilihan, faktor lain dibekukan, kontur 2D opsional di bawah.
    # Dinamis untuk 2-7 faktor; faktor dibaca dari model aktif.
    # ------------------------------------------------
    surf_vec2mat <- function(v, nx, ny) t(matrix(v, nrow = nx, ncol = ny))
    build_surface_grid <- function(nf, ax, ay, fixed_theta, ranges, resolution) {
      xs <- seq(ranges[[ax]][1], ranges[[ax]][2], length.out = resolution)
      ys <- seq(ranges[[ay]][1], ranges[[ay]][2], length.out = resolution)
      grid <- expand.grid(X = xs, Y = ys, KEEP.OUT.ATTRS = FALSE)
      theta <- matrix(rep(fixed_theta, each = nrow(grid)),
                      nrow = nrow(grid), ncol = nf)
      theta[, ax] <- grid$X
      theta[, ay] <- grid$Y
      list(xs = xs, ys = ys, theta = theta)
    }
    # Nilai permukaan mentah untuk satu jenis; icc mengembalikan satu
    # vektor per kategori (dikotomus: hanya P(X=1); politomus: semua kategori).
    surface_raw <- function(kind, mod, item_idx, theta_mat, nf, degrees) {
      if (kind == "icc") {
        it <- extract.item(mod, item_idx)
        pt <- as.matrix(probtrace(it, theta_mat))
        if (ncol(pt) == 2L) {
          list(vecs = list(pt[, 2]), labels = "P(X=1)")
        } else {
          list(vecs = lapply(seq_len(ncol(pt)), function(k) pt[, k]),
               labels = paste0("P(X=", seq_len(ncol(pt)) - 1L, ")"))
        }
      } else if (kind == "iif") {
        it <- extract.item(mod, item_idx)
        list(vecs = list(as.numeric(iteminfo(it, theta_mat, degrees = degrees))),
             labels = "IIF")
      } else if (kind == "ise") {
        it <- extract.item(mod, item_idx)
        iv <- as.numeric(iteminfo(it, theta_mat, degrees = degrees))
        list(vecs = list(pmin(1 / sqrt(pmax(iv, 1e-4)), 10)), labels = "ISE")
      } else if (kind == "tif") {
        list(vecs = list(as.numeric(calc_test_info(mod, theta_mat, nf, degrees))),
             labels = "TIF")
      } else if (kind == "tse") {
        tv <- as.numeric(calc_test_info(mod, theta_mat, nf, degrees))
        list(vecs = list(1 / sqrt(pmax(tv, 1e-5))), labels = "TSE")
      } else stop("Jenis permukaan tidak dikenal: ", kind)
    }
    surf_slice_txt <- function(cfg, l) {
      if (!length(cfg$remaining)) return(tr_text("tidak ada faktor tetap", l))
      paste(paste0(cfg$fnames[cfg$remaining], " = ",
                   formatC(cfg$fixed_theta[cfg$remaining], format = "f", digits = 2)),
            collapse = ", ")
    }
    build_surf_plotly <- function(cfg, kind, l) {
      sg <- build_surface_grid(cfg$nf, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$ranges, cfg$resolution)
      nx <- length(sg$xs); ny <- length(sg$ys)
      slice_txt <- surf_slice_txt(cfg, l)
      xlab <- cfg$fnames[cfg$axis_x]; ylab <- cfg$fnames[cfg$axis_y]
      item_name <- if (!is.null(cfg$item_idx) && !is.null(rv$item_names) &&
                       length(rv$item_names) >= cfg$item_idx)
        rv$item_names[cfg$item_idx] else ""
      red_cs <- list(c(0.0, "#ffcccc"), c(0.3, "#ff6666"),
                     c(0.7, "#cc0000"), c(1.0, "#660000"))
      n01 <- function(v) (v - min(v, na.rm = TRUE)) / (max(v, na.rm = TRUE) - min(v, na.rm = TRUE) + 1e-9)
      dual <- cfg$mode %in% c("iif_ise", "tif_se")
      if (dual) {
        k_info <- if (cfg$mode == "iif_ise") "iif" else "tif"
        k_err <- if (cfg$mode == "iif_ise") "ise" else "tse"
        info_raw <- surface_raw(k_info, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
        err_raw <- surface_raw(k_err, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
        lbl_i <- if (cfg$mode == "iif_ise") paste0("IIF ", item_name) else "TIF (Informasi Tes)"
        lbl_e <- if (cfg$mode == "iif_ise") paste0("ISE ", item_name) else "SE (Error Tes)"
        judul <- paste0("Dual ", item_name, ": ", lbl_i, " vs ", lbl_e)
        return(plotly::plot_ly(x = sg$xs, y = sg$ys) %>%
          plotly::add_surface(
            z = surf_vec2mat(n01(info_raw), nx, ny),
            customdata = surf_vec2mat(info_raw, nx, ny), name = lbl_i,
            colorscale = "Viridis", opacity = 0.85, showscale = FALSE,
            hovertemplate = paste0("<b>", lbl_i, "</b><br>", xlab, ": %{x:.2f} | ", ylab,
                                   ": %{y:.2f}<br>Nilai Asli: %{customdata:.3f}<extra></extra>")) %>%
          plotly::add_surface(
            z = surf_vec2mat(n01(err_raw), nx, ny),
            customdata = surf_vec2mat(err_raw, nx, ny), name = lbl_e,
            colorscale = red_cs, opacity = 0.72, showscale = FALSE,
            hovertemplate = paste0("<b>", lbl_e, "</b><br>", xlab, ": %{x:.2f} | ", ylab,
                                   ": %{y:.2f}<br>Nilai Asli: %{customdata:.3f}<extra></extra>")) %>%
          plotly::layout(
            title = list(text = paste0("<b>3D Surface - ", judul, "</b><br><sup>Sumbu: (",
                                       xlab, ", ", ylab, ") | Beku: ", slice_txt, "</sup>"),
                         font = list(size = 12)),
            scene = list(xaxis = list(title = xlab), yaxis = list(title = ylab),
                         zaxis = list(title = tr_text("Skala Relatif (0 - 1)", l),
                                      range = c(-0.05, 1.05)))))
      }
      sv <- surface_raw(kind, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)
      is_err <- kind %in% c("ise", "tse")
      p <- plotly::plot_ly(x = sg$xs, y = sg$ys)
      palettes <- c("Viridis", "Plasma", "Inferno", "Turbo", "Cividis", "Magma", "Jet")
      for (k in seq_along(sv$vecs)) {
        z <- surf_vec2mat(sv$vecs[[k]], nx, ny)
        p <- plotly::add_surface(
          p, z = z, name = sv$labels[k],
          colorscale = if (is_err) red_cs else palettes[((k - 1L) %% length(palettes)) + 1L],
          opacity = 0.9, showscale = (k == 1L),
          colorbar = if (k == 1L) list(title = sv$labels[1]) else NULL,
          hovertemplate = paste0("<b>", sv$labels[k], "</b><br>", xlab, ": %{x:.2f} | ", ylab,
                                 ": %{y:.2f}<br>Z: %{z:.3f}<extra></extra>"))
      }
      z_title <- switch(kind,
        icc = if (length(sv$labels) == 1L) sv$labels[1] else tr_text("Probabilitas kategori", l),
        iif = "IIF", ise = tr_text("ISE (Error)", l),
        tif = "TIF", tse = tr_text("SE (Error)", l), kind)
      main_t <- switch(kind,
        icc = paste0("ICC ", item_name),
        iif = paste0("IIF ", item_name),
        ise = paste0("ISE ", item_name),
        tif = tr_text("TIF Level Tes", l),
        tse = tr_text("Standard Error Tes (SE)", l), kind)
      p %>% plotly::layout(
        title = list(text = paste0("<b>3D Surface - ", main_t, " | Sumbu: (", xlab, ", ", ylab,
                                   ") | Beku: ", slice_txt, "</b>"), font = list(size = 12)),
        scene = list(xaxis = list(title = xlab), yaxis = list(title = ylab),
                     zaxis = list(title = z_title,
                                  range = if (kind == "icc") c(0, 1) else NULL)))
    }
    build_surf_contour_plotly <- function(cfg, kind, l) {
      sg <- build_surface_grid(cfg$nf, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$ranges, cfg$resolution)
      nx <- length(sg$xs); ny <- length(sg$ys)
      xlab <- cfg$fnames[cfg$axis_x]; ylab <- cfg$fnames[cfg$axis_y]
      slice_txt <- surf_slice_txt(cfg, l)
      item_name <- if (!is.null(cfg$item_idx) && !is.null(rv$item_names) &&
                       length(rv$item_names) >= cfg$item_idx)
        rv$item_names[cfg$item_idx] else ""
      red_cs <- list(c(0, "#ff4d4d"), c(1, "#ff0000"))
      dual <- cfg$mode %in% c("iif_ise", "tif_se")
      if (dual) {
        k_info <- if (cfg$mode == "iif_ise") "iif" else "tif"
        k_err <- if (cfg$mode == "iif_ise") "ise" else "tse"
        info_raw <- surface_raw(k_info, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
        err_raw <- surface_raw(k_err, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
        lbl_i <- if (cfg$mode == "iif_ise") paste0("IIF ", item_name) else "TIF (Informasi Tes)"
        lbl_e <- if (cfg$mode == "iif_ise") paste0("ISE ", item_name) else "SE (Error Tes)"
        m_info <- surf_vec2mat(info_raw, nx, ny); m_err <- surf_vec2mat(err_raw, nx, ny)
        if (identical(cfg$dual_style, "overlay")) {
          return(plotly::plot_ly(x = sg$xs, y = sg$ys) %>%
            plotly::add_contour(
              z = m_info, name = lbl_i, colorscale = "Viridis",
              contours = list(showlabels = TRUE, labelfont = list(size = 10, color = "white")),
              colorbar = list(title = lbl_i, x = 1.02)) %>%
            plotly::add_contour(
              z = m_err, name = paste0("Garis ", lbl_e),
              contours = list(coloring = "lines", showlabels = TRUE,
                              labelfont = list(size = 11, color = "#ffcccc")),
              line = list(width = 2.5, dash = "solid"), colorscale = red_cs,
              showscale = FALSE) %>%
            plotly::layout(
              title = list(text = paste0("<b>Peta Kontur 2D Overlay - Dual ", lbl_i, " vs ", lbl_e,
                                         "</b><br><sup>Warna Dasar: ", lbl_i, " | Garis Merah: ", lbl_e,
                                         " | Beku: ", slice_txt, "</sup>"), font = list(size = 12)),
              xaxis = list(title = xlab), yaxis = list(title = ylab)))
        }
        p_info <- plotly::plot_ly(
          x = sg$xs, y = sg$ys, z = m_info, type = "contour", name = lbl_i,
          colorscale = "Viridis",
          contours = list(showlabels = TRUE, labelfont = list(size = 10, color = "white")),
          colorbar = list(title = lbl_i, x = 0.45, len = 0.85)) %>%
          plotly::layout(xaxis = list(title = paste0(xlab, " (Informasi)")), yaxis = list(title = ylab))
        p_err <- plotly::plot_ly(
          x = sg$xs, y = sg$ys, z = m_err, type = "contour", name = lbl_e,
          colorscale = red_cs,
          contours = list(showlabels = TRUE, labelfont = list(size = 10, color = "white")),
          colorbar = list(title = lbl_e, x = 1.02, len = 0.85)) %>%
          plotly::layout(xaxis = list(title = paste0(xlab, " (Error - Merah)")), yaxis = list(title = ylab))
        return(plotly::subplot(p_info, p_err, nrows = 1, shareY = TRUE, titleX = TRUE, margin = 0.07) %>%
          plotly::layout(
            title = list(text = paste0("<b>Peta Kontur 2D Sejajar - Dual ", lbl_i, " vs ", lbl_e,
                                       "</b><br><sup>Kiri: ", lbl_i, " | Kanan: ", lbl_e,
                                       " | Beku: ", slice_txt, "</sup>"), font = list(size = 12))))
      }
      sv <- surface_raw(kind, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)
      palettes <- c("Viridis", "Plasma", "Inferno", "Turbo", "Cividis", "Magma", "Jet")
      p <- plotly::plot_ly(x = sg$xs, y = sg$ys)
      for (k in seq_along(sv$vecs)) {
        single <- length(sv$vecs) == 1L
        p <- plotly::add_contour(
          p, z = surf_vec2mat(sv$vecs[[k]], nx, ny), name = sv$labels[k],
          colorscale = palettes[((k - 1L) %% length(palettes)) + 1L],
          contours = if (single) list(showlabels = TRUE, labelfont = list(size = 11, color = "white"))
                     else list(coloring = "lines", showlabels = TRUE, labelfont = list(size = 10)),
          colorbar = if (k == 1L) list(title = sv$labels[1]) else NULL,
          showscale = (k == 1L))
      }
      main_t <- if (kind == "icc") paste0("ICC ", item_name) else if (kind == "iif") paste0("IIF ", item_name) else if (kind == "ise") paste0("ISE ", item_name) else if (kind == "tif") tr_text("TIF Level Tes", l) else tr_text("SE Tes", l)
      p %>% plotly::layout(
        title = list(text = paste0("<b>Peta Kontur 2D - ", main_t, "</b><br><sup>Sumbu: (",
                                   xlab, ", ", ylab, ") | Beku: ", slice_txt, "</sup>"),
                     font = list(size = 12)),
        xaxis = list(title = xlab), yaxis = list(title = ylab))
    }
    # Panel-panel permukaan statis untuk PDF (satu panel per kategori ICC
    # politomus, atau panel info & error untuk mode ganda).
    build_surface_panels <- function(kind, cfg) {
      sg <- build_surface_grid(cfg$nf, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$ranges, cfg$resolution)
      nx <- length(sg$xs); ny <- length(sg$ys)
      mk_df <- function(v) data.frame(
        x = rep(sg$xs, times = ny), y = rep(sg$ys, each = nx), z = v,
        stringsAsFactors = FALSE)
      item_name <- if (!is.null(cfg$item_idx) && !is.null(rv$item_names) &&
                       length(rv$item_names) >= cfg$item_idx)
        rv$item_names[cfg$item_idx] else ""
      if (cfg$mode %in% c("iif_ise", "tif_se") && kind %in% c("iif_ise", "tif_se")) {
        k_info <- if (kind == "iif_ise") "iif" else "tif"
        k_err <- if (kind == "iif_ise") "ise" else "tse"
        info_v <- surface_raw(k_info, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
        err_v <- surface_raw(k_err, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
        lbl_i <- if (kind == "iif_ise") paste0("IIF ", item_name) else "TIF (Informasi Tes)"
        lbl_e <- if (kind == "iif_ise") paste0("ISE ", item_name) else "SE (Error Tes)"
        return(list(
          list(df = mk_df(info_v), title = lbl_i, zlab = lbl_i),
          list(df = mk_df(err_v), title = lbl_e, zlab = lbl_e)))
      }
      sv <- surface_raw(kind, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)
      lapply(seq_along(sv$vecs), function(k)
        list(df = mk_df(sv$vecs[[k]]), title = sv$labels[k], zlab = sv$labels[k]))
    }
    build_surf_png <- function(kind, cfg, l) {
      panels <- build_surface_panels(kind, cfg)
      if (!requireNamespace("lattice", quietly = TRUE) ||
          !requireNamespace("png", quietly = TRUE)) {
        return(grid::textGrob(
          tr_text("Permukaan 3D tidak tersedia (paket lattice/png tidak terpasang)", l),
          gp = grid::gpar(fontsize = 11, col = "#6b7280")))
      }
      n_p <- length(panels)
      ncol_p <- min(n_p, 3L); nrow_p <- ceiling(n_p / ncol_p)
      f_png <- tempfile(fileext = ".png")
      grDevices::png(f_png, width = 750 * ncol_p, height = 750 * nrow_p, res = 140)
      tryCatch({
        grid::grid.newpage()
        grid::pushViewport(grid::viewport(
          layout = grid::grid.layout(nrow_p, ncol_p)))
        for (i in seq_len(n_p)) {
          pn <- panels[[i]]
          pn$df$z[!is.finite(pn$df$z)] <- NA_real_
          wf <- lattice::wireframe(
            z ~ x * y, data = pn$df, drape = TRUE,
            colorkey = list(space = "right", labels = list(fontsize = 8),
                            title = list(label = pn$zlab, fontsize = 9)),
            scales = list(arrows = FALSE, fontsize = 9),
            xlab = list(label = cfg$fnames[cfg$axis_x], fontsize = 10),
            ylab = list(label = cfg$fnames[cfg$axis_y], fontsize = 10),
            zlab = list(label = pn$zlab, fontsize = 10),
            main = list(label = pn$title, fontsize = 11, fontface = "bold"),
            screen = list(z = 32, y = -52),
            par.settings = list(axis.line = list(col = "grey60")))
          print(wf, split = c(((i - 1L) %% ncol_p) + 1L, ceiling(i / ncol_p),
                              ncol_p, nrow_p), newpage = FALSE)
        }
        grid::popViewport()
      }, finally = {
        grDevices::dev.off()
      })
      on.exit(unlink(f_png), add = TRUE)
      grid::rasterGrob(png::readPNG(f_png), interpolate = TRUE)
    }
    build_surf_contour_gg <- function(kind, cfg, l, what = "single") {
      sg <- build_surface_grid(cfg$nf, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$ranges, cfg$resolution)
      nx <- length(sg$xs); ny <- length(sg$ys)
      mk_long <- function(v, var) data.frame(
        ThetaX = rep(sg$xs, times = ny), ThetaY = rep(sg$ys, each = nx),
        Value = v, Var = var, stringsAsFactors = FALSE)
      pal_info <- c("#0b1f3a", "#1769aa", "#20a39e", "#f6bd60", "#e63946")
      pal_err <- c("#ffcccc", "#ff6666", "#cc0000", "#660000")
      xlab <- cfg$fnames[cfg$axis_x]; ylab <- cfg$fnames[cfg$axis_y]
      slice_txt <- surf_slice_txt(cfg, l)
      item_name <- if (!is.null(cfg$item_idx) && !is.null(rv$item_names) &&
                       length(rv$item_names) >= cfg$item_idx)
        rv$item_names[cfg$item_idx] else ""
      base_theme <- theme_minimal(base_size = 12) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5),
              plot.subtitle = element_text(hjust = 0.5, size = 9, color = "#4b5563"),
              panel.grid = element_blank(), legend.position = "bottom")
      subt <- paste0(xlab, " x ", ylab, " | ", tr_text("beku", l), ": ", slice_txt)
      if (identical(kind, "icc")) {
        sv <- surface_raw("icc", cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)
        df <- do.call(rbind, lapply(seq_along(sv$vecs),
                                    function(k) mk_long(sv$vecs[[k]], sv$labels[k])))
        return(ggplot2::ggplot(df, ggplot2::aes(x = ThetaX, y = ThetaY, fill = Value)) +
          ggplot2::geom_raster(interpolate = TRUE) +
          ggplot2::geom_contour(ggplot2::aes(z = Value), color = "white",
                                alpha = 0.55, linewidth = 0.3, na.rm = TRUE) +
          ggplot2::facet_wrap(~Var) +
          ggplot2::scale_fill_gradientn(colors = pal_info, limits = c(0, 1),
                                        na.value = "transparent") +
          ggplot2::coord_equal(expand = FALSE) +
          ggplot2::labs(title = paste0(tr_text("Peta Kontur ICC", l), " ", item_name),
                        subtitle = subt, x = xlab, y = ylab,
                        fill = tr_text("Probabilitas", l)) + base_theme)
      }
      dual <- cfg$mode %in% c("iif_ise", "tif_se") && kind %in% c("iif_ise", "tif_se")
      if (dual && identical(what, "overlay")) {
        k_info <- if (kind == "iif_ise") "iif" else "tif"
        k_err <- if (kind == "iif_ise") "ise" else "tse"
        df_i <- mk_long(surface_raw(k_info, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]], "info")
        df_e <- mk_long(surface_raw(k_err, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]], "err")
        lbl_i <- if (kind == "iif_ise") paste0("IIF ", item_name) else "TIF (Informasi Tes)"
        lbl_e <- if (kind == "iif_ise") paste0("ISE ", item_name) else "SE (Error Tes)"
        return(ggplot2::ggplot(df_i, ggplot2::aes(x = ThetaX, y = ThetaY, fill = Value)) +
          ggplot2::geom_raster(interpolate = TRUE) +
          ggplot2::geom_contour(data = df_e, ggplot2::aes(z = Value),
                                color = "#ff0000", linewidth = 0.7, na.rm = TRUE) +
          ggplot2::scale_fill_gradientn(colors = pal_info, na.value = "transparent") +
          ggplot2::coord_equal(expand = FALSE) +
          ggplot2::labs(title = paste0(tr_text("Peta Kontur 2D Overlay - ", l), lbl_i, " vs ", lbl_e),
                        subtitle = paste0(subt, " | ", tr_text("Garis merah: ", l), lbl_e),
                        x = xlab, y = ylab, fill = lbl_i) + base_theme)
      }
      k_use <- if (dual) {
        if (identical(what, "err")) {
          if (kind == "iif_ise") "ise" else "tse"
        } else if (kind == "iif_ise") "iif" else "tif"
      } else kind
      v <- surface_raw(k_use, cfg$mod, cfg$item_idx, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
      df <- mk_long(v, k_use)
      is_err <- k_use %in% c("ise", "tse")
      ttl <- switch(k_use,
        iif = paste0(tr_text("Peta Kontur IIF", l), " ", item_name),
        ise = paste0(tr_text("Peta Kontur ISE", l), " ", item_name),
        tif = tr_text("Peta Kontur TIF", l),
        tse = tr_text("Peta Kontur SE Tes", l), k_use)
      ggplot2::ggplot(df, ggplot2::aes(x = ThetaX, y = ThetaY, fill = Value)) +
        ggplot2::geom_raster(interpolate = TRUE) +
        ggplot2::geom_contour(ggplot2::aes(z = Value), color = "white",
                              alpha = 0.6, linewidth = 0.3, na.rm = TRUE) +
        ggplot2::scale_fill_gradientn(
          colors = if (is_err) pal_err else pal_info,
          na.value = "transparent") +
        ggplot2::coord_equal(expand = FALSE) +
        ggplot2::labs(title = ttl, subtitle = subt, x = xlab, y = ylab,
                      fill = toupper(k_use)) + base_theme
    }
    make_surf_config <- function(prefix, with_item, default_mode, valid_modes) {
      reactive({
        mod <- shared$active_model_obj
        req(mod)
        nf <- get_model_nfact(mod)
        if (nf < 2L || nf > 7L) return(NULL)
        fnames <- tif3d_factor_names(mod)
        getv <- function(id, default) {
          v <- input[[id]]
          if (is.null(v) || length(v) != 1L || is.na(v)) default else v
        }
        ax <- suppressWarnings(as.integer(getv(paste0(prefix, "_x"), 1L)))
        ay <- suppressWarnings(as.integer(getv(paste0(prefix, "_y"), min(2L, nf))))
        if (length(ax) != 1L || is.na(ax) || !ax %in% seq_len(nf)) ax <- 1L
        if (length(ay) != 1L || is.na(ay) || !ay %in% seq_len(nf) || ay == ax)
          ay <- setdiff(seq_len(nf), ax)[1]
        ranges <- lapply(seq_len(nf), function(j) {
          lo <- suppressWarnings(as.numeric(getv(paste0(prefix, "_min_", j), -3)))
          hi <- suppressWarnings(as.numeric(getv(paste0(prefix, "_max_", j), 3)))
          if (length(lo) != 1L || length(hi) != 1L || !is.finite(lo) || !is.finite(hi) || lo >= hi)
            c(-3, 3) else c(lo, hi)
        })
        remaining <- setdiff(seq_len(nf), c(ax, ay))
        fixed_theta <- numeric(nf)
        for (j in remaining) {
          v <- suppressWarnings(as.numeric(getv(paste0(prefix, "_fixed_", j), 0)))
          if (length(v) != 1L || !is.finite(v)) v <- 0
          fixed_theta[j] <- min(max(v, ranges[[j]][1]), ranges[[j]][2])
        }
        n_items_tot <- length(rv$item_names %||% colnames(mod@Data$data))
        item_idx <- 1L
        if (with_item) {
          item_idx <- suppressWarnings(as.integer(getv(paste0(prefix, "_item"), 1L)))
          if (length(item_idx) != 1L || is.na(item_idx) || item_idx < 1L ||
              item_idx > max(1L, n_items_tot)) item_idx <- 1L
        }
        mode <- getv(paste0(prefix, "_mode"), default_mode)
        if (length(mode) != 1L || !(mode %in% valid_modes)) mode <- default_mode
        res <- suppressWarnings(as.integer(getv(paste0(prefix, "_res"), 25L)))
        if (length(res) != 1L || is.na(res)) res <- 25L
        list(mod = mod, nf = nf, fnames = fnames, axis_x = ax, axis_y = ay,
             remaining = remaining, fixed_theta = fixed_theta, ranges = ranges,
             resolution = min(max(res, 15L), 45L), item_idx = item_idx,
             mode = mode,
             contour = isTRUE(getv(paste0(prefix, "_contour"), TRUE)),
             dual_style = if (identical(getv(paste0(prefix, "_dual_style"), "side"), "overlay")) "overlay" else "side",
             degrees = arah_degrees_peta(nf, ax, ay))
      })
    }
    icc_surf_config <- make_surf_config("icc_surf", TRUE, "icc", "icc")
    iif_surf_config <- make_surf_config("iif_surf", TRUE, "iif_ise", c("iif", "ise", "iif_ise"))
    tif_surf_config <- make_surf_config("tif_surf", FALSE, "tif_se", c("tif", "tse", "tif_se"))
    surf_settings_ui <- function(prefix, with_item, with_dual, with_contour = TRUE) {
      renderUI({
        mod <- shared$active_model_obj
        if (is.null(mod)) return(NULL)
        nf <- get_model_nfact(mod)
        if (nf < 2L) return(NULL)
        l <- l_aktif()
        if (nf > 7L) {
          return(div(class = "alert alert-warning", style = "margin-bottom:0;",
                     tr_text("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi.", l)))
        }
        fnames <- tif3d_factor_names(mod)
        getv <- function(id, default) {
          v <- input[[id]]
          if (is.null(v) || length(v) != 1L) default else v
        }
        ax <- suppressWarnings(as.integer(getv(paste0(prefix, "_x"), 1L)))
        ay <- suppressWarnings(as.integer(getv(paste0(prefix, "_y"), min(2L, nf))))
        if (length(ax) != 1L || is.na(ax) || !ax %in% seq_len(nf)) ax <- 1L
        if (length(ay) != 1L || is.na(ay) || !ay %in% seq_len(nf) || ay == ax)
          ay <- setdiff(seq_len(nf), ax)[1]
        remaining <- setdiff(seq_len(nf), c(ax, ay))
        faktor_choices <- stats::setNames(seq_len(nf), fnames)
        item_names_all <- rv$item_names %||% colnames(mod@Data$data)
        item_cur <- suppressWarnings(as.integer(getv(paste0(prefix, "_item"), 1L)))
        if (length(item_cur) != 1L || is.na(item_cur) || item_cur < 1L ||
            item_cur > max(1L, length(item_names_all))) item_cur <- 1L
        rng_j <- function(j) {
          lo <- suppressWarnings(as.numeric(getv(paste0(prefix, "_min_", j), -3)))
          hi <- suppressWarnings(as.numeric(getv(paste0(prefix, "_max_", j), 3)))
          if (length(lo) != 1L || length(hi) != 1L || !is.finite(lo) || !is.finite(hi) || lo >= hi)
            c(-3, 3) else c(lo, hi)
        }
        tagList(
          div(style = "border-top:1px solid var(--border-light); margin-top:10px; padding-top:10px;",
              tags$label(style = "font-size:0.82em; font-weight:600; color:var(--text-label);",
                         tr_text("Pengaturan permukaan (di bawah gambar)", l))),
          layout_columns(col_widths = c(6, 6),
            selectInput(ns(paste0(prefix, "_x")), tr_text("Sumbu X", l),
                        choices = faktor_choices, selected = ax, width = "100%"),
            selectInput(ns(paste0(prefix, "_y")), tr_text("Sumbu Y", l),
                        choices = faktor_choices, selected = ay, width = "100%")),
          if (with_item) selectInput(ns(paste0(prefix, "_item")), tr_text("Pilih butir", l),
                                     choices = stats::setNames(seq_along(item_names_all), item_names_all),
                                     selected = item_cur, width = "100%"),
          if (with_contour) checkboxInput(ns(paste0(prefix, "_contour")),
                        tr_text("Tampilkan peta kontur 2D di bawah grafik 3D", l),
                        value = isTRUE(getv(paste0(prefix, "_contour"), TRUE))),
          if (with_dual) conditionalPanel(
            condition = sprintf("input['%s'] == true && (input['%s'] == 'iif_ise' || input['%s'] == 'tif_se')",
                                ns(paste0(prefix, "_contour")),
                                ns(paste0(prefix, "_mode")), ns(paste0(prefix, "_mode"))),
            radioButtons(ns(paste0(prefix, "_dual_style")),
                         tr_text("Gaya kontur gabungan (dual)", l),
                         choices = c("Sejajar kiri-kanan (info vs error)" = "side",
                                     "Tumpuk/overlay (warna info + garis merah error)" = "overlay"),
                         selected = if (identical(getv(paste0(prefix, "_dual_style"), "side"), "overlay")) "overlay" else "side",
                         inline = TRUE, width = "100%")),
          tags$label(style = "font-size:0.82em; font-weight:600; color:var(--text-label);",
                     tr_text("Batas theta per faktor", l)),
          lapply(seq_len(nf), function(j) {
            rj <- rng_j(j)
            layout_columns(col_widths = c(4, 4, 4),
              tags$strong(fnames[j]),
              numericInput(ns(paste0(prefix, "_min_", j)), "Min", value = rj[1], step = 0.5, width = "100%"),
              numericInput(ns(paste0(prefix, "_max_", j)), "Max", value = rj[2], step = 0.5, width = "100%"))
          }),
          tags$label(style = "font-size:0.82em; font-weight:600; color:var(--text-label);",
                     tr_text("Nilai faktor beku", l)),
          if (!length(remaining)) {
            div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:8px;",
                tr_text("Model dua faktor: tidak ada faktor lain yang dikunci.", l))
          } else {
            lapply(remaining, function(j) {
              rj <- rng_j(j)
              cur <- suppressWarnings(as.numeric(getv(paste0(prefix, "_fixed_", j), 0)))
              if (length(cur) != 1L || !is.finite(cur)) cur <- 0
              cur <- min(max(cur, rj[1]), rj[2])
              sliderInput(ns(paste0(prefix, "_fixed_", j)),
                          label = paste0(fnames[j], " (", rj[1], " s/d ", rj[2], "):"),
                          min = rj[1], max = rj[2], value = cur, step = 0.1, width = "100%")
            })
          },
          sliderInput(ns(paste0(prefix, "_res")), tr_text("Resolusi grid", l),
                      min = 15, max = 45,
                      value = { v <- suppressWarnings(as.integer(getv(paste0(prefix, "_res"), 25L)))
                                if (length(v) != 1L || is.na(v)) 25L else min(max(v, 15L), 45L) },
                      step = 5, width = "100%"),
          div(class = "alert alert-info", style = "font-size:0.75em; padding:8px 10px; margin:8px 0 0;",
              tr_text("Arah baca permukaan: 45 derajat pada dua sumbu aktif dan 90 derajat pada faktor tetap.", l),
              theory_citation("Chalmers, 2012; Reckase, 2009"))
        )
      })
    }
    output$ui_icc_surf_settings <- surf_settings_ui("icc_surf", FALSE, FALSE, FALSE)
    output$ui_iif_surf_settings <- surf_settings_ui("iif_surf", FALSE, TRUE, FALSE)
    output$ui_tif_surf_settings <- surf_settings_ui("tif_surf", FALSE, TRUE, FALSE)
    surf_empty_plotly <- function(msg, l) {
      plotly::plot_ly() %>% plotly::layout(title = list(text = msg, font = list(size = 13)))
    }
    output$plot_icc_surf <- plotly::renderPlotly({
      cfg <- icc_surf_config(); req(!is.null(cfg))
      l <- l_aktif()
      tryCatch(build_surf_plotly(cfg, "icc", l),
               error = function(e) surf_empty_plotly(paste0(tr_text("Permukaan ICC belum dapat dihitung: ", l), e$message), l))
    })
    output$plot_icc_contour <- plotly::renderPlotly({
      cfg <- icc_surf_config(); req(!is.null(cfg), isTRUE(cfg$contour))
      l <- l_aktif()
      tryCatch(build_surf_contour_plotly(cfg, "icc", l),
               error = function(e) surf_empty_plotly(paste0(tr_text("Kontur ICC belum dapat dihitung: ", l), e$message), l))
    })
    output$plot_iif_surf <- plotly::renderPlotly({
      cfg <- iif_surf_config(); req(!is.null(cfg))
      l <- l_aktif()
      tryCatch(build_surf_plotly(cfg, cfg$mode, l),
               error = function(e) surf_empty_plotly(paste0(tr_text("Permukaan IIF/ISE belum dapat dihitung: ", l), e$message), l))
    })
    output$plot_iif_contour <- plotly::renderPlotly({
      cfg <- iif_surf_config(); req(!is.null(cfg), isTRUE(cfg$contour))
      l <- l_aktif()
      tryCatch(build_surf_contour_plotly(cfg, cfg$mode, l),
               error = function(e) surf_empty_plotly(paste0(tr_text("Kontur IIF/ISE belum dapat dihitung: ", l), e$message), l))
    })
    output$plot_tif_surf <- plotly::renderPlotly({
      cfg <- tif_surf_config(); req(!is.null(cfg))
      l <- l_aktif()
      tryCatch(build_surf_plotly(cfg, cfg$mode, l),
               error = function(e) surf_empty_plotly(paste0(tr_text("Permukaan TIF/SE belum dapat dihitung: ", l), e$message), l))
    })
    output$plot_tif_contour <- plotly::renderPlotly({
      cfg <- tif_surf_config(); req(!is.null(cfg), isTRUE(cfg$contour))
      l <- l_aktif()
      tryCatch(build_surf_contour_plotly(cfg, cfg$mode, l),
               error = function(e) surf_empty_plotly(paste0(tr_text("Kontur TIF/SE belum dapat dihitung: ", l), e$message), l))
    })
    output$ui_tif_surf_interp <- renderUI({
      cfg <- tif_surf_config(); req(!is.null(cfg))
      l <- l_aktif()
      sg <- build_surface_grid(cfg$nf, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$ranges, cfg$resolution)
      info_raw <- surface_raw("tif", cfg$mod, NULL, sg$theta, cfg$nf, cfg$degrees)$vecs[[1]]
      df <- data.frame(ThetaX = rep(sg$xs, times = length(sg$ys)),
                       ThetaY = rep(sg$ys, each = length(sg$xs)),
                       Information = info_raw, stringsAsFactors = FALSE)
      attr(df, "axis_x") <- cfg$axis_x; attr(df, "axis_y") <- cfg$axis_y
      attr(df, "fixed_theta") <- cfg$fixed_theta; attr(df, "nfact") <- cfg$nf
      txt <- interp_mirt_map_text(df, interp_cfg(shared), l)
      if (!length(txt)) return(NULL)
      div(style = "margin-top:10px; font-size:0.88em; line-height:1.6; border:1px solid var(--border-light); border-radius:var(--radius); padding:12px 14px; background:var(--bg-panel);",
          lapply(txt, function(s) tags$p(style = "margin-bottom:6px;", s)))
    })

    # Permukaan TIF 3D statis untuk PDF: data yang sama persis dengan
    # surface interaktif plot_tif3d (build_tif3d_data), digambar dengan
    # lattice::wireframe ke PNG lalu dikembalikan sebagai raster agar
    # mesin grid PDF dapat menggambarnya dalam viewport gambar.
    build_mirt_tif_3d_pdf <- function(cfg, l = "id") {
      d <- build_tif3d_data(cfg)
      if (is.null(d) || !any(is.finite(d$z)))
        stop("Data permukaan TIF 3D tidak tersedia.")
      if (!requireNamespace("lattice", quietly = TRUE) ||
          !requireNamespace("png", quietly = TRUE)) {
        return(grid::textGrob(
          tr_text("Permukaan TIF 3D tidak tersedia (paket lattice/png tidak terpasang)", l),
          gp = grid::gpar(fontsize = 11, col = "#6b7280")))
      }
      fixed_txt <- if (length(cfg$remaining)) {
        paste(paste0(cfg$fnames[cfg$remaining], " = ",
                     formatC(cfg$fixed_theta[cfg$remaining], format = "f", digits = 2)),
              collapse = ", ")
      } else {
        tr_text("tidak ada faktor tetap", l)
      }
      title3d <- paste0(tr_text("Peta TIF 3D", l), " | ", d$xlab, " \u00D7 ", d$ylab,
                        " | ", tr_text("tetap", l), ": ", fixed_txt)
      df3 <- data.frame(
        x = rep(d$x, times = length(d$y)),
        y = rep(d$y, each = length(d$x)),
        z = as.vector(t(d$z)),
        stringsAsFactors = FALSE)
      df3$z[!is.finite(df3$z)] <- NA_real_
      f_png <- tempfile(fileext = ".png")
      grDevices::png(f_png, width = 1100, height = 820, res = 150)
      tryCatch({
        wf <- lattice::wireframe(
          z ~ x * y, data = df3, drape = TRUE,
          colorkey = list(space = "right", labels = list(fontsize = 8),
                          title = list(label = tr_text("Informasi", l), fontsize = 10)),
          scales = list(arrows = FALSE, fontsize = 9),
          xlab = list(label = d$xlab, fontsize = 11),
          ylab = list(label = d$ylab, fontsize = 11),
          zlab = list(label = tr_text("Informasi", l), fontsize = 11),
          main = list(label = title3d, fontsize = 12, fontface = "bold"),
          screen = list(z = 32, y = -52),
          par.settings = list(axis.line = list(col = "grey60")))
        print(wf)
      }, finally = {
        grDevices::dev.off()
      })
      on.exit(unlink(f_png), add = TRUE)
      img <- png::readPNG(f_png)
      grid::rasterGrob(img, interpolate = TRUE)
    }

    # ------------------------------------------------
    # Plot ICC (semua butir sekaligus, grid ncols)
    # ------------------------------------------------
    output$plot_icc <- renderPlot({
      req(shared$active_model_obj, rv$item_names)
      build_icc_facet(shared$active_model_obj, rv$item_names, rv$params_df, rv$icc_cols %||% 1L)
    })
    
    # ------------------------------------------------
    # IIF grid columns
    # ------------------------------------------------
    lapply(1:7, function(n) {
      observeEvent(input[[paste0("iif_cols_", n)]], {
        rv$iif_cols <- as.integer(n)
      }, ignoreInit = TRUE)
    })
    
    # ------------------------------------------------
    # Plot IIF + SE (semua butir sekaligus, grid ncols)
    # ------------------------------------------------
    output$plot_iif <- renderPlot({
      req(shared$active_model_obj, rv$item_names)
      build_iif_facet(shared$active_model_obj, rv$item_names, rv$params_df,
                      rv$iif_cols %||% 1L, cfg = info_arah_cfg())
    })
    
    # ------------------------------------------------
    # Plot TIF + SEM (dengan titik potong & skala terpadu)
    # ------------------------------------------------
    output$plot_tif <- renderPlot({
      req(shared$active_model_obj)
      t_min <- if (!is.null(input$theta_min)) input$theta_min else -4.0
      t_max <- if (!is.null(input$theta_max)) input$theta_max else 4.0
      build_tif_plot(shared$active_model_obj, t_min, t_max, cfg = info_arah_cfg())
    })

    # ------------------------------------------------
    # Kontrol arah baca + peta TIF multidimensi
    # ------------------------------------------------
    output$ui_info_arah_controls <- renderUI({
      mod <- shared$active_model_obj
      if (is.null(mod)) return(NULL)
      nf <- get_model_nfact(mod)
      if (nf < 2L) return(NULL)
      l <- l_aktif()
      faktor_choices <- stats::setNames(seq_len(nf), paste0("Theta", seq_len(nf)))
      arah_keys <- names(ARAH_INFO_LABEL)
      # Mode 45 derajat hanya sah sebagai vektor satuan pada model 2 faktor.
      if (nf > 2L) arah_keys <- setdiff(arah_keys, "mirt45")
      arah_choices <- stats::setNames(
        arah_keys,
        vapply(arah_keys, function(k) tr_text(ARAH_INFO_LABEL[[k]], l), character(1))
      )
      selected_arah <- input$info_arah
      if (length(selected_arah) != 1L || is.na(selected_arah) ||
          !selected_arah %in% arah_keys) {
        selected_arah <- "satuan"
      }
      tagList(
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
            tags$span(tagList(tags$i(class = "fa-solid fa-vector-square"), " ", tr_text("ARAH BACA INFORMASI (MIRT)", l))),
            actionButton(ns("help_info_arah"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:8px;",
              paste0(tr_text("Model aktif memiliki ", l), nf, " ",
                     tr_text("faktor. Informasi skalar MIRT bersifat direksional: arah baca menentukan angka informasi yang ditampilkan.", l))),
          selectInput(ns("info_arah"), tr_text("Arah baca", l),
                      choices = arah_choices, selected = selected_arah, width = "100%"),
          if (nf > 2L) div(style = "font-size:0.75em; color:var(--text-muted); margin:-4px 0 8px; line-height:1.45;",
              tr_text("Mode 45\u00B0 hanya tersedia untuk model 2 faktor; pada model 3 faktor atau lebih, gunakan Diagonal satuan agar bobot tiap faktor tetap membentuk vektor satuan.", l)),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'faktor'", ns("info_arah")),
            selectInput(ns("info_faktor"), tr_text("Faktor yang dibaca", l),
                        choices = faktor_choices, selected = 1, width = "100%")
          )
        )
      )
    })

    output$ui_mirt_peta_controls <- renderUI({
      mod <- shared$active_model_obj
      if (is.null(mod)) return(NULL)
      nf <- get_model_nfact(mod)
      if (nf < 2L) return(NULL)
      l <- l_aktif()
      faktor_choices <- stats::setNames(seq_len(nf), paste0("Theta", seq_len(nf)))
      axis_x <- suppressWarnings(as.integer(input$mirt_peta_x %||% 1L))
      axis_y <- suppressWarnings(as.integer(input$mirt_peta_y %||% 2L))
      if (length(axis_x) != 1L || is.na(axis_x) || !axis_x %in% seq_len(nf)) axis_x <- 1L
      if (length(axis_y) != 1L || is.na(axis_y) ||
          !axis_y %in% seq_len(nf) || axis_y == axis_x) axis_y <- setdiff(seq_len(nf), axis_x)[1]
      remaining <- setdiff(seq_len(nf), c(axis_x, axis_y))
      tagList(
        div(style = "border-top:1px solid var(--border-light); margin-top:10px; padding-top:8px;",
            tags$label(style = "font-size:0.82em; font-weight:600;",
                       tr_text("Bidang peta informasi", l)),
            layout_columns(
              col_widths = c(6, 6),
              selectInput(ns("mirt_peta_x"), tr_text("Sumbu X", l),
                          choices = faktor_choices, selected = axis_x, width = "100%"),
              selectInput(ns("mirt_peta_y"), tr_text("Sumbu Y", l),
                          choices = faktor_choices, selected = axis_y, width = "100%")
            ),
            selectInput(ns("mirt_peta_res"), tr_text("Resolusi grid", l),
                        choices = stats::setNames(
                          c("25", "40", "60"),
                          c(tr_text("Cepat (25 x 25)", l), tr_text("Normal (40 x 40)", l),
                            tr_text("Detail (60 x 60)", l))),
                        selected = "40", width = "100%"),
            radioButtons(ns("mirt_peta_mode"), tr_text("Tampilan peta", l),
                         choiceValues = c("tif", "sem", "both"),
                         choiceNames = list(
                           tr_text("TIF saja", l),
                           tr_text("SEM saja", l),
                           tr_text("TIF + SEM", l)
                         ),
                         selected = "both", inline = TRUE, width = "100%"),
            if (length(remaining) == 0L) {
              div(style = "font-size:0.78em; color:var(--text-muted);",
                  tr_text("Model dua faktor: tidak ada dimensi lain yang dikunci.", l))
            } else {
              tagList(
                tags$label(style = "font-size:0.82em; font-weight:600;",
                           tr_text("Nilai tetap faktor lain", l)),
                lapply(remaining, function(j) {
                  numericInput(ns(paste0("mirt_peta_fixed_", j)), paste0("Theta", j),
                               value = 0, step = 0.25, width = "100%")
                })
              )
            }),
        div(class = "alert alert-info", style = "font-size:0.75em; padding:8px 10px; margin:8px 0 0;",
            tr_text("Peta menampilkan informasi tes kondisional pada dua faktor pilihan; pilih TIF, SEM, atau keduanya. SEM = 1/sqrt(I) pada arah baca yang sama dengan peta TIF.", l))
      )
    })

    mirt_peta_config <- reactive({
      mod <- shared$active_model_obj
      req(mod)
      nf <- get_model_nfact(mod)
      if (nf < 2L) return(NULL)
      axis_x <- suppressWarnings(as.integer(input$mirt_peta_x %||% 1L))
      axis_y <- suppressWarnings(as.integer(input$mirt_peta_y %||% 2L))
      if (length(axis_x) != 1L || is.na(axis_x) || !axis_x %in% seq_len(nf)) axis_x <- 1L
      if (length(axis_y) != 1L || is.na(axis_y) ||
          !axis_y %in% seq_len(nf) || axis_y == axis_x) {
        axis_y <- setdiff(seq_len(nf), axis_x)[1]
      }
      fixed_theta <- numeric(nf)
      for (j in setdiff(seq_len(nf), c(axis_x, axis_y))) {
        value <- suppressWarnings(as.numeric(input[[paste0("mirt_peta_fixed_", j)]] %||% 0))
        fixed_theta[j] <- if (length(value) == 1L && is.finite(value)) value else 0
      }
      t_min <- suppressWarnings(as.numeric(input$theta_min %||% -4))
      t_max <- suppressWarnings(as.numeric(input$theta_max %||% 4))
      if (length(t_min) != 1L || !is.finite(t_min)) t_min <- -4
      if (length(t_max) != 1L || !is.finite(t_max) || t_max <= t_min) t_max <- t_min + 1
      res <- suppressWarnings(as.integer(input$mirt_peta_res %||% 40L))
      if (length(res) != 1L || is.na(res)) res <- 40L
      list(mod = mod, nf = nf, axis_x = axis_x, axis_y = axis_y,
           fixed_theta = fixed_theta, theta_min = t_min, theta_max = t_max,
           resolution = min(max(res, 20L), 80L))
    })

    output$plot_mirt_tif <- renderPlot({
      mode <- input$mirt_peta_mode %||% "tif"
      req(mode != "sem")
      cfg <- mirt_peta_config()
      req(!is.null(cfg))
      l <- l_aktif()
      tryCatch(
        build_mirt_tif_heatmap(cfg$mod, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$theta_min, cfg$theta_max, cfg$resolution, l),
        error = function(e) {
          plot.new()
          text(0.5, 0.55, tr_text("Peta TIF multidimensi belum dapat dihitung", l), cex = 1.1)
          text(0.5, 0.45, e$message, cex = 0.85)
        }
      )
    })

    output$plot_mirt_sem <- renderPlot({
      mode <- input$mirt_peta_mode %||% "tif"
      req(mode != "tif")
      cfg <- mirt_peta_config()
      req(!is.null(cfg))
      l <- l_aktif()
      tryCatch(
        build_mirt_sem_heatmap(cfg$mod, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                               cfg$theta_min, cfg$theta_max, cfg$resolution, l),
        error = function(e) {
          plot.new()
          text(0.5, 0.55, tr_text("Peta SEM multidimensi belum dapat dihitung", l), cex = 1.1)
          text(0.5, 0.45, e$message, cex = 0.85)
        }
      )
    })

    output$ui_mirt_tif_caption <- renderUI({
      cfg <- mirt_peta_config()
      req(!is.null(cfg))
      l <- l_aktif()
      mode <- input$mirt_peta_mode %||% "tif"
      cara_sem <- tr_text("SEM = 1/sqrt(I) pada bidang dan arah baca yang sama dengan peta TIF.", l)
      isi <- switch(mode,
        "sem" = paste0(tr_text("Peta SEM", l), ": ", cara_sem),
        "both" = paste0(tr_text("Kiri: peta TIF; kanan: peta SEM", l), " (", cara_sem, ")"),
        paste0(tr_text("Peta TIF", l), ". ", tr_text("Pilih 'TIF + SEM' di panel kiri untuk melihat peta SEM di sampingnya.", l))
      )
      div(class = "alert alert-secondary", style = "font-size:0.86em; margin-bottom:0;",
          tags$strong(tr_text("Cara baca: ", l)),
          mirt_tif_subtitle(cfg$nf, cfg$axis_x, cfg$axis_y, cfg$fixed_theta, l), ". ",
          isi, " ",
          tr_text("Ganti sumbu X/Y untuk memeriksa pasangan faktor lain; seluruh jumlah faktor didukung dinamis.", l))
    })

    output$ui_mirt_map_interp <- renderUI({
      cfg <- mirt_peta_config()
      req(!is.null(cfg))
      l <- l_aktif()
      df <- tryCatch(
        build_mirt_tif_data(cfg$mod, cfg$axis_x, cfg$axis_y, cfg$fixed_theta,
                            cfg$theta_min, cfg$theta_max, cfg$resolution),
        error = function(e) NULL)
      if (is.null(df)) return(NULL)
      txt <- interp_mirt_map_text(df, interp_cfg(shared), l)
      if (!length(txt)) return(NULL)
      div(style = "margin-top:10px; font-size:0.88em; line-height:1.6; border:1px solid var(--border-light); border-radius:var(--radius); padding:12px 14px; background:var(--bg-panel);",
          lapply(txt, function(s) tags$p(style = "margin-bottom:6px;", s)))
    })

    # ------------------------------------------------
    # TIF 3D interaktif (CFA, EFA struktur sederhana, bifaktor)
    # ------------------------------------------------
    tif3d_factor_names <- function(mod) {
      nf <- get_model_nfact(mod)
      nm <- tryCatch(as.character(extract.mirt(mod, "factorNames")),
                     error = function(e) NULL)
      if (is.null(nm) || length(nm) != nf || any(!nzchar(nm))) {
        nm <- paste0("F", seq_len(nf))
      }
      nm
    }

    tif3d_is_bifactor <- function(mod = NULL) {
      if (identical(shared$jenis_analisis, "bifaktor")) return(TRUE)
      syn <- shared$model_syntax
      if (!is.null(syn) && is.character(syn) && length(syn) == 1L &&
          grepl("(^|\\n)\\s*G\\s*=", syn)) return(TRUE)
      if (!is.null(mod)) {
        nm <- tif3d_factor_names(mod)
        if (length(nm) >= 2L && grepl("^G", nm[1]) &&
            all(grepl("^S", nm[-1]))) return(TRUE)
      }
      FALSE
    }

    output$ui_tif3d_controls <- renderUI({
      mod <- shared$active_model_obj
      if (is.null(mod)) return(NULL)
      nf <- get_model_nfact(mod)
      if (nf < 2L) return(NULL)
      l <- l_aktif()
      fnames <- tif3d_factor_names(mod)
      idx_choices <- stats::setNames(seq_len(nf), fnames)
      is_bif <- tif3d_is_bifactor(mod)

      tagList(
        div(class = "sci-section",
          div(class = "sci-section-title",
              tags$span(tagList(tags$i(class = "fa-solid fa-cube"), " ",
                                tr_text("PETA TIF 3D (MIRT)", l)))),
          div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:8px;",
              tr_text("Surface informasi tes interaktif. Pilih dua faktor aktif; faktor lain dikunci dan nilainya diatur slider.", l)),
          if (identical(shared$jenis_analisis, "exploratory")) {
            cross_loading <- local({
              if (is.null(rv$params_df) || nrow(rv$params_df) == 0L) return(FALSE)
              a_cols <- grep("^a[0-9]*$", names(rv$params_df), value = TRUE)
              if (length(a_cols) < 2L) return(FALSE)
              am <- abs(as.matrix(rv$params_df[, a_cols, drop = FALSE]))
              any(apply(am, 1, function(z) sum(z > 0.3, na.rm = TRUE) > 1),
                  na.rm = TRUE)
            })
            div(class = "alert alert-warning", style = "font-size:0.75em; padding:8px 10px; margin-bottom:8px;",
                tr_text("Untuk EFA, tampilan ini paling sesuai untuk struktur sederhana tanpa cross-loading. Bila ada cross-loading, tafsirkan arah bidang dengan hati-hati.", l))
            if (isTRUE(cross_loading)) {
              div(class = "alert alert-warning", style = "font-size:0.75em; padding:8px 10px; margin-bottom:8px;",
                  tr_text("Terdeteksi butir dengan lebih dari satu loading |a| > 0.30. Surface tetap dihitung, tetapi tafsir arah bidang perlu lebih hati-hati.", l))
            }
          },
          if (is_bif) {
            js <- 2:nf
            pair_choices <- stats::setNames(
              paste0("1|", js),
              paste0(fnames[1], " \u00D7 ", fnames[js])
            )
            pair_sel <- input$tif3d_pair
            if (length(pair_sel) != 1L || !pair_sel %in% unname(pair_choices)) {
              pair_sel <- unname(pair_choices[1])
            }
            parts <- suppressWarnings(as.integer(strsplit(pair_sel, "|", fixed = TRUE)[[1]]))
            ax <- if (length(parts) >= 1L && is.finite(parts[1])) parts[1] else 1L
            ay <- if (length(parts) >= 2L && is.finite(parts[2])) parts[2] else min(2L, nf)
            selectInput(ns("tif3d_pair"), tr_text("Pasangan aktif", l),
                        choices = pair_choices, selected = pair_sel, width = "100%")
          } else {
            x_sel <- suppressWarnings(as.integer(input$tif3d_x %||% 1L))
            y_sel <- suppressWarnings(as.integer(input$tif3d_y %||% min(2L, nf)))
            if (length(x_sel) != 1L || is.na(x_sel) || !x_sel %in% seq_len(nf)) x_sel <- 1L
            if (length(y_sel) != 1L || is.na(y_sel) ||
                !y_sel %in% seq_len(nf) || y_sel == x_sel) {
              y_sel <- setdiff(seq_len(nf), x_sel)[1]
            }
            ax <- x_sel; ay <- y_sel
            layout_columns(
              col_widths = c(6, 6),
              selectInput(ns("tif3d_x"), tr_text("Faktor X", l),
                          choices = idx_choices, selected = x_sel, width = "100%"),
              selectInput(ns("tif3d_y"), tr_text("Faktor Y", l),
                          choices = idx_choices, selected = y_sel, width = "100%")
            )
          },
          local({
            remaining <- setdiff(seq_len(nf), c(ax, ay))
            if (length(remaining) == 0L) {
              div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:8px;",
                  tr_text("Model dua faktor: tidak ada faktor lain yang dikunci.", l))
            } else {
              tagList(
                tags$label(style = "font-size:0.82em; font-weight:600; color:var(--text-label);",
                           tr_text("Nilai faktor tetap", l)),
                lapply(remaining, function(j) {
                  sliderInput(ns(paste0("tif3d_fixed_", j)),
                              label = paste0(fnames[j], " (", tr_text("tetap", l), ")"),
                              min = -3, max = 3, value = 0, step = 0.25, width = "100%")
                })
              )
            }
          }),
          selectInput(ns("tif3d_res"), tr_text("Resolusi grid", l),
                      choices = stats::setNames(
                        c("15", "25", "35", "45"),
                        c("15 \u00D7 15", "25 \u00D7 25", "35 \u00D7 35", "45 \u00D7 45")),
                      selected = "25", width = "100%"),
          checkboxInput(ns("tif3d_contour"), tr_text("Tampilkan kontur", l),
                        value = TRUE),
          div(class = "alert alert-info", style = "font-size:0.75em; padding:8px 10px; margin:8px 0 0;",
              tr_text("Arah baca: 45\u00B0 pada dua faktor aktif dan 90\u00B0 pada faktor tetap. Menggeser slider langsung memperbarui surface.", l))
        )
      )
    })

    tif3d_config <- reactive({
      mod <- shared$active_model_obj
      req(mod)
      nf <- get_model_nfact(mod)
      if (nf < 2L) return(NULL)
      fnames <- tif3d_factor_names(mod)
      is_bif <- tif3d_is_bifactor(mod)

      if (is_bif) {
        pair <- input$tif3d_pair
        if (length(pair) != 1L || is.na(pair) || !nzchar(pair)) {
          pair <- paste0("1|", min(2L, nf))
        }
        parts <- suppressWarnings(as.integer(strsplit(pair, "|", fixed = TRUE)[[1]]))
        ax <- if (length(parts) >= 1L && is.finite(parts[1])) parts[1] else 1L
        ay <- if (length(parts) >= 2L && is.finite(parts[2])) parts[2] else min(2L, nf)
      } else {
        ax <- suppressWarnings(as.integer(input$tif3d_x %||% 1L))
        ay <- suppressWarnings(as.integer(input$tif3d_y %||% min(2L, nf)))
      }
      if (length(ax) != 1L || is.na(ax) || !ax %in% seq_len(nf)) ax <- 1L
      if (length(ay) != 1L || is.na(ay) ||
          !ay %in% seq_len(nf) || ay == ax) {
        ay <- setdiff(seq_len(nf), ax)[1]
      }

      remaining <- setdiff(seq_len(nf), c(ax, ay))
      fixed_theta <- numeric(nf)
      for (j in remaining) {
        v <- suppressWarnings(as.numeric(input[[paste0("tif3d_fixed_", j)]] %||% 0))
        fixed_theta[j] <- if (length(v) == 1L && is.finite(v)) v else 0
      }

      t_min <- suppressWarnings(as.numeric(input$theta_min %||% -4))
      t_max <- suppressWarnings(as.numeric(input$theta_max %||% 4))
      if (length(t_min) != 1L || !is.finite(t_min)) t_min <- -4
      if (length(t_max) != 1L || !is.finite(t_max) || t_max <= t_min) t_max <- t_min + 1
      res <- suppressWarnings(as.integer(input$tif3d_res %||% 25L))
      if (length(res) != 1L || is.na(res)) res <- 25L

      list(mod = mod, nf = nf, fnames = fnames, is_bif = is_bif,
           axis_x = ax, axis_y = ay, remaining = remaining,
           fixed_theta = fixed_theta, theta_min = t_min, theta_max = t_max,
           resolution = min(max(res, 12L), 50L),
           degrees = arah_degrees_peta(nf, ax, ay),
           contour = isTRUE(input$tif3d_contour))
    })

    build_tif3d_data <- function(cfg) {
      n <- cfg$resolution
      xs <- seq(cfg$theta_min, cfg$theta_max, length.out = n)
      grid <- expand.grid(X = xs, Y = xs, KEEP.OUT.ATTRS = FALSE)
      theta <- matrix(rep(cfg$fixed_theta, each = nrow(grid)),
                      nrow = nrow(grid), ncol = cfg$nf)
      theta[, cfg$axis_x] <- grid$X
      theta[, cfg$axis_y] <- grid$Y
      info <- as.numeric(calc_test_info(cfg$mod, theta, cfg$nf, cfg$degrees))
      info[!is.finite(info)] <- NA_real_
      list(x = xs, y = xs,
           z = matrix(info, nrow = n, ncol = n, byrow = TRUE),
           xlab = cfg$fnames[cfg$axis_x],
           ylab = cfg$fnames[cfg$axis_y])
    }

    output$plot_tif3d <- plotly::renderPlotly({
      cfg <- tif3d_config()
      req(cfg)
      l <- l_aktif()
      d <- tryCatch(build_tif3d_data(cfg), error = function(e) NULL)
      if (is.null(d) || !any(is.finite(d$z))) {
        return(plotly::plot_ly() %>%
                 plotly::layout(title = tr_text("Peta TIF 3D belum dapat dihitung", l)))
      }
      zr <- range(d$z, na.rm = TRUE)
      if (!all(is.finite(zr)) || zr[1] == zr[2]) zr <- c(0, 1)
      fixed_txt <- if (length(cfg$remaining)) {
        paste(paste0(cfg$fnames[cfg$remaining], " = ",
                     formatC(cfg$fixed_theta[cfg$remaining], format = "f", digits = 2)),
              collapse = ", ")
      } else {
        tr_text("tidak ada faktor tetap", l)
      }
      title <- paste0("TIF 3D | ", d$xlab, " \u00D7 ", d$ylab, " | ",
                      tr_text("tetap", l), ": ", fixed_txt)
      p <- plotly::plot_ly(
        x = d$x, y = d$y, z = d$z,
        type = "surface", colorscale = "Viridis",
        cmin = zr[1], cmax = zr[2],
        colorbar = list(title = tr_text("Informasi", l)),
        contours = if (isTRUE(cfg$contour)) list(
          z = list(show = TRUE, usecolormap = TRUE, project = list(z = TRUE))
        ) else NULL
      )
      p %>% plotly::layout(
        title = list(text = title, font = list(size = 13)),
        scene = list(
          xaxis = list(title = d$xlab),
          yaxis = list(title = d$ylab),
          zaxis = list(title = tr_text("Informasi", l),
                       range = c(zr[1], zr[2] * 1.05)),
          camera = list(eye = list(x = 1.5, y = -1.5, z = 1.2))
        ),
        margin = list(l = 0, r = 0, t = 40, b = 0)
      )
    })

    # ------------------------------------------------
    # Bantuan: arah baca informasi MIRT
    # ------------------------------------------------
    observeEvent(input$help_info_arah, {
      l <- l_aktif()
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-vector-square"), " ",
                        tr_text("Arah Baca Informasi (MIRT)", l)),
        size = "l", easyClose = TRUE, footer = modalButton(tr_text("Tutup", l)),
        tags$p(tr_text("Pada model multidimensi, informasi butir dan tes adalah sebuah matriks, bukan satu angka. Saat app menampilkan satu kurva, app memilih sebuah arah baca dan merangkum matriks itu menjadi angka skalar.", l)),
        tags$h6(tags$strong(tr_text("Prinsip umum", l))),
        tags$ul(
          tags$li(tr_text("Secara teknis arah dituliskan sebagai vektor sudut; bobot tiap faktor adalah kuadrat kosinus sudutnya, sehingga hanya arah dengan vektor kosinus satuan yang menghasilkan angka berskala banding.", l)),
          tags$li(tr_text("Diagonal satuan: semua faktor bergerak bersama dan setiap faktor diberi bobot yang sama (sudut arccos(1/sqrt(k))). Ini arah paling netral untuk melaporkan satu kurva TIF multidimensi.", l)),
          tags$li(tr_text("Konvensi mirt 45\u00B0 hanya berlaku untuk model 2 faktor, karena pada model dengan 3 faktor atau lebih jumlah kuadrat kosinusnya melebihi 1 sehingga angka informasi menjadi lebih besar daripada arah satuan. Untuk model 3+ faktor, gunakan Diagonal satuan.", l)),
          tags$li(tr_text("Satu faktor saja: faktor dipilih dibaca, faktor lain dikunci pada nol. Ini yang dipakai bila pertanyaan analisisnya presisi per dimensi, mis. hanya faktor umum pada model bifaktor.", l))
        ),
        tags$h6(tags$strong(tr_text("Model bifaktor", l))),
        tags$ul(
          tags$li(tr_text("Pada sintaks bifaktor keluaran app, faktor umum G didefinisikan lebih dahulu sehingga menjadi Theta1, lalu faktor spesifik S1, S2, dst. menjadi Theta2, Theta3, ...", l)),
          tags$li(tr_text("Untuk melaporkan presisi faktor umum, pilih arah 'satu faktor saja' dengan faktor Theta1, atau baca peta Theta1 x ThetaJ bila ingin melihat interaksi umum-spesifik.", l)),
          tags$li(tr_text("Faktor pada model bifaktor dibaca ortogonal, sehingga informasi arah satu faktor tidak tercampur informasi faktor lain.", l))
        ),
        tags$h6(tags$strong(tr_text("Peta TIF multidimensi", l))),
        tags$ul(
          tags$li(tr_text("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0).", l)),
          tags$li(tr_text("Bidang peta memakai 45 derajat pada kedua sumbu yang dipetakan dan 90 derajat pada sumbu terkunci, sehingga tetap vektor satuan di bidang tersebut.", l)),
          tags$li(tr_text("Resolusi grid menentukan biaya hitung: 60 x 60 berarti 3600 evaluasi informasi tes, jadi model dengan banyak faktor/butir butuh waktu lebih lama.", l))
        ),
        tags$p(tr_text(
          "Catatan: konvensi arah baca adalah pilihan pelaporan. Tidak ada satu arah baku untuk seluruh kasus multidimensi, sehingga arah yang dipakai harus selalu ditulis saat melaporkan angka.", l))
      ))
    })
    
    # ------------------------------------------------
    # Interpretasi TIF & Titik Potong (Requirement 6)
    # ------------------------------------------------
    output$ui_tif_interpretasi <- renderUI({
      req(shared$active_model_obj)
      mod <- shared$active_model_obj
      
      t_min <- if (!is.null(input$theta_min)) input$theta_min else -4.0
      t_max <- if (!is.null(input$theta_max)) input$theta_max else 4.0
      if (t_min >= t_max) t_min <- t_max - 1.0
      
      grid_seq <- seq(t_min, t_max, by = 0.02)
      nf <- get_model_nfact(mod)
      cfg_a <- info_arah_cfg()
      theta_mat <- build_theta_matrix(mod, grid_seq, cfg_a$arah, cfg_a$faktor)

      ti <- calc_test_info(mod, theta_mat, nf, cfg_a$degrees)
      max_info <- max(ti)
      peak_theta <- round(grid_seq[which.max(ti)], 2)
      
      high_idx <- which(ti >= 1.0)
      if (length(high_idx) > 0) {
        t1 <- round(grid_seq[min(high_idx)], 2)
        t2 <- round(grid_seq[max(high_idx)], 2)
      } else {
        high_idx_half <- which(ti >= max_info * 0.5)
        t1 <- round(grid_seq[min(high_idx_half)], 2)
        t2 <- round(grid_seq[max(high_idx_half)], 2)
      }
      
      # Kosakata mengikuti konteks instrumen (tes / non-tes)
      t_tif <- ik_terms(interp_konteks(shared))
      l_tif <- l_aktif()
      tt <- function(x) tr_text(x, l_tif)
      fmtl_tif <- function(x, d = 2) {
        s <- formatC(as.numeric(x), format = "f", digits = d)
        if (identical(l_tif, "en")) s else gsub(".", ",", s, fixed = TRUE)
      }
      frase_ukur <- paste0(tt("dirancang untuk mengukur"), " ", tt(t_tif$theta), " ",
                           tt(t_tif$unit), " ", tt("pada rentang"))
      tif_status <- switch(kelas_info(max_info, interp_cfg(shared)),
        tinggi = "baik", sedang = "perhatian",
        rendah = "belum", sangat_rendah = "belum", "belum_diuji")
      
      tagList(
        div(class = "alert alert-info", style = "font-size:0.9em; padding:18px; line-height:1.7;",
            div(style = "font-weight:700; font-size:1.05em; margin-bottom:8px; color:var(--info);",
                tt("Interpretasi Otomatis Fungsi Informasi Tes (TIF) & SEM"), " ", vonis_badge(tif_status, l_tif)),
            
            p(style = "margin-bottom:8px; font-size:0.95em;",
              if (identical(t_tif$konteks, "non_tes")) tt("Instrumen non-tes ini") else tt("Tes ini"), " ",
              tags$strong(frase_ukur), " ",
              tags$strong(style = "color:var(--success); font-size:1.08em;",
                          paste0("\U000003B8\u2081 = ", fmtl_tif(t1), " ", tt("hingga"), " \U000003B8\u2082 = ", fmtl_tif(t2))),
              tt(", dengan"), " ", tags$strong("\U000003B8\u2081"), " ",
              tt("dan"), " ", tags$strong("\U000003B8\u2082"), " ",
              tt("merupakan absis titik potong kiri dan kanan antara kurva Fungsi Informasi Tes (TIF) dan Standard Error of Measurement (SEM).")),
            
            p(style = "margin-bottom:0; font-size:0.9em; color:var(--text-secondary);",
              tt("Pada rentang tersebut, nilai Fungsi Informasi Tes berada di atas nilai SEM sehingga galat pengukuran mencapai posisi terendahnya. Puncak fungsi informasi dicapai pada"), " ",
              tags$strong(paste0("\U000003B8 = ", fmtl_tif(peak_theta))), " ",
              tt("dengan nilai informasi maksimum sebesar"), " ", tags$strong(fmtl_tif(max_info)), "."),

            if (nf >= 2L) p(style = "margin:10px 0 0; font-size:0.86em; color:var(--text-secondary);",
              tt("Arah baca yang dipakai: "), tags$strong(cfg_a$arah_label),
              if (identical(cfg_a$arah, "faktor")) paste0(" (Theta", cfg_a$faktor, ")") else "", ". ",
              tt("Angka informasi pada model multidimensi bergantung pada arah baca yang digunakan, sehingga arah tersebut dilaporkan bersama nilainya."))
        ),
        
        layout_columns(col_widths = c(3, 3, 3, 3),
                       div(class = "metric-box",
                           div(class = "metric-value", style = "color:#8b5cf6;", t1),
                           div(class = "metric-label", paste0("\U000003B8\u2081 ", tt("(Potong Kiri)")))),
                       div(class = "metric-box",
                           div(class = "metric-value", style = "color:#8b5cf6;", t2),
                           div(class = "metric-label", paste0("\U000003B8\u2082 ", tt("(Potong Kanan)")))),
                       div(class = "metric-box",
                           div(class = "metric-value", peak_theta),
                           div(class = "metric-label", paste0("\U000003B8 ", tt("Puncak")))),
                       div(class = "metric-box",
                           div(class = "metric-value", round(max_info, 2)),
                           div(class = "metric-label", tt("Info Maksimum")))
        ),

        # Pita presisi menurut ambang aktif (dapat diubah di Konfigurasi)
        local({
          cfg_t <- interp_cfg(shared)
          l_t   <- l_aktif()
          t_t   <- ik_terms(interp_konteks(shared))
          div(style = "margin-top:12px; padding:14px 16px; border:1px solid var(--border-light); border-radius:var(--radius); font-size:0.86em; line-height:1.65; background:var(--bg-panel);",
              div(style = "font-weight:700; margin-bottom:6px;", tr_text("Pita Presisi Menurut Ambang Aktif", l_t)),
              lapply(interp_tif_text(grid_seq, ti, cfg_t, l_t, t_t,
                                     arah_label = cfg_a$arah_label, nf = nf), function(s) div(s)))
        })
      )
    })
    
    # ------------------------------------------------
    # Download Parameter
    # ------------------------------------------------
    output$dl_params <- downloadHandler(
      filename = function() paste0("IRTcompass_Parameters_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$combined_df)
        writexl::write_xlsx(rv$combined_df, file)
      }
    )
    
    # ------------------------------------------------
    # Konfigurasi analisis sebagai pasangan label/nilai
    # ------------------------------------------------
    build_config_pairs <- function(sh, tt) {
      out <- list()
      add <- function(lab, val) out[[length(out) + 1L]] <<- c(tt(lab), as.character(val))
      ja <- if (!is.null(sh$jenis_analisis)) switch(sh$jenis_analisis,
        unidimensional = "Unidimensional IRT",
        exploratory    = "Exploratory MIRT",
        confirmatory   = "Confirmatory MIRT",
        bifaktor       = "Bifaktor IRT", "-") else "-"
      jd <- if (!is.null(sh$jenis_data)) switch(sh$jenis_data,
        dikotomus     = "Dikotomus",
        poly_ordered  = "Politomus Ordered",
        poly_nominal  = "Politomus Nominal",
        campuran      = "Campuran", "-") else "-"
      add("Analisis", ja)
      add("Jenis Data", tt(jd))
      if (!is.null(sh$sifat_model)) {
        add("Sifat Model",
            if (sh$sifat_model %in% c("compensatory", "kompensatori")) "Compensatory"
            else "Noncompensatory")
      }
      add("Metode Estimasi", sh$metode_estimasi %||% "-")
      add("Prior Parameter", if (isTRUE(sh$use_prior)) tt("Aktif") else tt("Nonaktif"))
      if (isTRUE(sh$use_prior)) {
        add("Prior a", paste(sh$prior_a, collapse = ", "))
        add("Prior d", paste(sh$prior_d, collapse = ", "))
        if (!is.null(sh$prior_g)) add("Prior g", paste(sh$prior_g, collapse = ", "))
        if (!is.null(sh$prior_u)) add("Prior u", paste(sh$prior_u, collapse = ", "))
      }
      if (!is.null(sh$selected_models)) {
        add("Model yang dibandingkan",
            paste0(length(sh$selected_models), " (", paste(sh$selected_models, collapse = " | "), ")"))
      }
      if (!is.null(sh$technical$NCYCLES)) add("Iterasi (NCYCLES)", sh$technical$NCYCLES)
      if (!is.null(sh$seed)) add("Seed", sh$seed)
      if (identical(sh$jenis_analisis, "exploratory") && !is.null(sh$n_dimensi))
        add("Jumlah Dimensi", sh$n_dimensi)
      if (sh$jenis_analisis %in% c("confirmatory", "bifaktor") &&
          !is.null(sh$model_syntax) && nzchar(sh$model_syntax)) {
        add("Syntax MIRT", gsub("\n", "  ", sh$model_syntax))
      }
      if (identical(sh$jenis_data, "campuran")) {
        lbl <- c("1" = "Dikotomus", "2" = "Politomus", "3" = "Tambahan")
        for (k in 1:3) {
          v <- sh[[paste0("butir_comp", k)]]
          if (!is.null(v) && length(v) > 0) {
            add(paste0(tt("Penempatan Butir"), " - ", tt(lbl[[k]])), paste(v, collapse = ", "))
          }
        }
      }
      out
    }

    # ------------------------------------------------
    # Download Plots (laporan PDF multi-halaman ber-TOC)
    # ------------------------------------------------
    # ------------------------------------------------
    # MESIN LAPORAN PDF \u2014 dipakai tiga pintu:
    #   scope "hasil" (tombol halaman Hasil): bagian Hasil saja.
    #   scope "skor"  (tombol halaman Skor) : Hasil (jika ada) + Skor + Wright map.
    #   scope "dif"   (tombol halaman DIF)  : Hasil (jika ada) + Skor + Wright map + DIF.
    # Bagian yang datanya belum ada pada sesi dilewati otomatis.
    # Diregistrasi ke shared agar modul Skor & DIF dapat memanggil.
    # ------------------------------------------------
    laporan_pdf_content <- function(scope, file) {
        req(!is.null(shared$active_model_obj) || !is.null(shared$skor_model_obj))
        mod <- shared$active_model_obj %||% shared$skor_model_obj
        include_skor <- !identical(scope, "hasil")
        include_dif  <- identical(scope, "dif")
        has_hasil    <- !is.null(rv$combined_df)
        isi_all_pdf <- list()
        items <- rv$item_names %||% tryCatch(colnames(mod@Data$fulldata), error = function(e) NULL)
        req(!is.null(items))
        l  <- l_aktif()
        tt <- function(x) tr_text(x, l)
        # Ambang & konteks dibekukan saat Generate Hasil terakhir (snapshot);
        # bahasa PDF tetap mengikuti bahasa aktif saat unduh.
        snap <- shared$interp_snapshot
        cfg <- if (!is.null(snap$cfg)) snap$cfg else interp_cfg(shared)
        t   <- ik_terms(if (!is.null(snap$konteks)) snap$konteks else interp_konteks(shared))

        t_min <- if (!is.null(input$theta_min)) input$theta_min else -4.0
        t_max <- if (!is.null(input$theta_max)) input$theta_max else 4.0
        if (t_min >= t_max) t_min <- t_max - 1.0

        rp <- pdf_report_new(
          lang = l,
          doc_title = tt("Laporan Analisis Item Response Theory"),
          report_subtitle = paste0(
            if (length(shared$active_model_name) == 1L && !is.na(shared$active_model_name) &&
                nzchar(shared$active_model_name)) shared$active_model_name else "-",
            " | ",
            if (length(shared$filename) == 1L && !is.na(shared$filename) &&
                nzchar(shared$filename)) shared$filename else "-"),
          meta = list(
            c(tt("Model Aktif"), shared$active_model_name %||% "-"),
            c(tt("Rekomendasi Sistem"), shared$recommended_model %||% "-"),
            c(tt("Tanggal Ekspor"), format(Sys.Date(), "%d %B %Y")),
            c(tt("Berkas Data"), shared$filename %||% "-"),
            c(tt("Jumlah Peserta"), as.character(shared$n_peserta %||% 0L)),
            c(tt("Jumlah Butir"), as.character(shared$n_butir %||% 0L))
          ),
          footer_note = tt("Dihasilkan otomatis oleh IRTcompass; teks interpretasi mengikuti ambang dan konteks yang aktif di halaman Evaluasi Model (bagian Konteks & Ambang Interpretasi).")
        )

        # ---- 1. PEMERIKSAAN KUALITAS DATA ----
        dq_tab <- shared$data_quality_table
        dq_overall <- shared$data_quality_overall %||% tt("Tidak tersedia")
        warns <- shared$data_quality_warnings %||% character(0)
        rp$section(tt("Pemeriksaan Kualitas Data"))
        rp$para(laporan_narasi("kualitas", l))
        rp$para(paste0(tt("Status Keseluruhan"), ": ", tt(dq_overall), "."))
        if (length(warns) > 0) {
          rp$para(tt("Peringatan yang perlu ditindaklanjuti sebelum membaca hasil:"))
          rp$bullets(as.character(warns))
        } else {
          rp$para(tt("Tidak ada peringatan mutu data pada berkas ini."))
        }
        rp$table(dq_tab, caption = tt("Statistik deskriptif dan mutu tiap butir"),
                 note = tt("Indeks kesulitan dihitung proporsi jawaban benar; daya beda dari koreksi butir-total."),
                 status_cols = "Status")

        # ---- 2. KONFIGURASI ANALISIS ----
        rp$section(tt("Konfigurasi Analisis"))
        rp$para(laporan_narasi("konfigurasi", l))
        rp$kv(build_config_pairs(shared, tt))

        # ---- 3. KECOCOKAN MODEL ----
        rp$section(tt("Kecocokan Model"))
        rp$para(laporan_narasi("kecocokan", l))
        mc <- shared$model_comparison
        rp$para(paste0(tt("Model Aktif"), ": ", tt(shared$active_model_name %||% "-"), ". ",
                       tt("Rekomendasi Sistem"), ": ", tt(shared$recommended_model %||% "-"), "."))
        if (!is.null(mc) && any(is.finite(mc$AIC))) {
          best_aic <- mc$Model[which.min(mc$AIC)]
          best_bic <- if (any(is.finite(mc$BIC))) mc$Model[which.min(mc$BIC)] else NULL
          rp$para(paste0(tt("AIC terkecil"), ": ", best_aic,
                         if (!is.null(best_bic)) paste0("; ", tt("BIC terkecil"), ": ", best_bic) else "",
                         ". ", tt("AIC dan BIC memberi penalti pada banyaknya parameter, sehingga nilai terkecil menandai model yang paling seimbang antara kecocokan dan kompleksitas.")))
        }
        if (!is.null(mc)) {
          rp$table(mc,
                   caption = tt("Perbandingan model yang diestimasi"),
                   note = tt("AIC/BIC makin kecil makin baik; chi-square LR menguji perbedaan dua model bersarang."),
                   status_cols = "Status")
        } else {
          rp$para(tt("Perbandingan model tidak tersedia pada sesi ini."))
        }

        # ---- 4. PEMERIKSAAN ASUMSI IRT ----
        rp$section(tt("Pemeriksaan Asumsi IRT"))
        rp$para(laporan_narasi("asumsi", l))
        chk_pdf <- asumsi_checklist(shared, cfg, l)
        chk_tab <- data.frame(
          Pemeriksaan = chk_pdf$Pemeriksaan,
          Status = vapply(chk_pdf$Status, function(s) vonis_label(s, l), character(1)),
          Keterangan = chk_pdf$Keterangan,
          stringsAsFactors = FALSE, check.names = FALSE)
        names(chk_tab) <- c(tt("Pemeriksaan"), tt("Status"), tt("Keterangan"))
        rp$table(chk_tab, caption = tt("Checklist pemeriksaan asumsi dan kualitas"))
        rp$heading(paste0(tt("Unidimensionalitas"), " (MAP, EVR, ECV, DETECT)"))
        uni <- shared$unidim_results
        if (is.null(uni)) {
          rp$para(tt("Uji unidimensionalitas belum tersedia pada sesi ini; jalankan tombol Uji Unidimensi di halaman Pemilihan Model untuk menambahkannya ke laporan."))
        } else if (!is.null(uni$error)) {
          rp$para(paste0(tt("Uji gagal"), ": ", uni$error))
        } else {
          dets <- uni$details
          for (k in seq_along(dets)) {
            d <- dets[[k]]
            lab <- if (!is.null(names(dets)) && nzchar(names(dets)[k]))
              paste0(tt("Dimensi"), " ", tt(names(dets)[k]), ": ") else ""
            nar_uni <- tryCatch(interp_unidim_narrative(d, l), error = function(e) NULL)
            if (!is.null(nar_uni)) {
              # Interpretasi per indeks lebih dulu (MAP, EVR, ECV, DETECT,
              # analisis paralel), baru sintesis gabungan — sama dengan kartu
              # Uji Unidimensi di halaman Pemilihan Model.
              if (length(nar_uni$per_index)) {
                for (j in seq_along(nar_uni$per_index)) {
                  nm_pi <- names(nar_uni$per_index)[j]
                  rp$para(paste0(if (j == 1L) lab else "", nm_pi, ". ",
                                 nar_uni$per_index[[j]]))
                }
              }
              if (nzchar(nar_uni$synthesis)) rp$para(nar_uni$synthesis)
              if (nzchar(nar_uni$implication)) rp$para(nar_uni$implication)
              if (nzchar(nar_uni$recommendation)) rp$para(nar_uni$recommendation)
            }
          }
          uni_rows <- uni$rows
          # kolom boolean Aman redundan dengan pil Status di laporan
          if ("Aman" %in% names(uni_rows)) uni_rows$Aman <- NULL
          rp$table(uni_rows, caption = tt("Detail uji unidimensionalitas"),
                   note = tt("MAP menghitung jumlah faktor minimum dari matriks partial correlation; EVR dan ECV mengukur dominansi faktor pertama; DETECT mengukur kovarians kondisional antarbutir."),
                   status_cols = "Status")
          has_scree <- !is.null(dets) && length(dets) && any(vapply(dets, function(d) {
            ev_s <- d$scree$eigenvalues %||% d$step_0_parallel$eigenvalues
            !is.null(ev_s) && length(ev_s) >= 2L && any(is.finite(ev_s))
          }, logical(1)))
          if (isTRUE(has_scree)) {
            rp$figure(function() build_scree_pa_plot(dets, l),
                      caption = tt("Scree plot dan analisis paralel"),
                      note = tt("Garis putus-putus adalah ambang paralel persentil ke-95 simulasi acak; jumlah komponen di atas ambang adalah jumlah faktor yang disarankan analisis paralel."))
          }
          ai_uni_pdf <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$unidim %||% NULL else NULL
          if (!is.null(ai_uni_pdf) && nzchar(ai_uni_pdf))
            rp$para(paste0(tt("Interpretasi AI (Unidimensionalitas): "), ai_uni_pdf))
        }

        rp$heading(tt("Independensi Lokal"))
        ld <- shared$ld_results
        if (is.null(ld)) {
          rp$para(tt("Uji independensi lokal belum tersedia pada sesi ini; jalankan tombol Cek Independensi Lokal di halaman Pemilihan Model untuk menambahkannya ke laporan."))
        } else if (!is.null(ld$error)) {
          rp$para(paste0(tt("Uji gagal"), ": ", ld$error))
        } else {
          method_lbl <- if (identical(ld$method, "LD")) "LD Chi-Square" else "Yen's Q3"
          rp$para(paste0(tt("Metode"), ": ", method_lbl, " | ",
                         tt("Ambang"), ": ", ld$threshold %||% "-", ". ",
                         if (isTRUE(ld$n_flag == 0))
                           tt("Terpenuhi: tidak ada pasangan butir yang melanggar.")
                         else
                           sprintf(tt("Ada %d pasangan butir yang terindikasi melanggar."),
                                   ld$n_flag)))
          ld_str_pdf <- ld_strength(ld, cfg, l)
          if (nzchar(ld_str_pdf)) rp$para(ld_str_pdf)
          rp$table(ld$pairs, caption = tt("Pasangan butir terindikasi bergantung"),
                   note = tt("Ketergantungan lokal membuat informasi tes terlalu optimistis; telaah konten butir sebelum memutuskan menghapus salah satu butir."))
          if (isTRUE(shared$ld_masuk_pdf %||% TRUE) && !is.null(ld$matrix)) {
            mat_df <- as.data.frame(round(ld$matrix, 3), check.names = FALSE)
            mat_df <- cbind(data.frame(Butir = rownames(ld$matrix), check.names = FALSE), mat_df)
            rp$table(mat_df,
                     caption = if (identical(ld$method, "LD"))
                       tt("Matriks Independensi Lokal (LD Chi-Square)")
                     else tt("Matriks Independensi Lokal (Yen's Q3)"),
                     note = tt("Setiap sel adalah statistik independensi lokal untuk pasangan butir pada baris dan kolomnya; diagonal tidak terdefinisi."))
          }
          ai_ld_pdf <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$ld %||% NULL else NULL
          if (!is.null(ai_ld_pdf) && nzchar(ai_ld_pdf))
            rp$para(paste0(tt("Interpretasi AI (Independensi Lokal): "), ai_ld_pdf))
        }

        # (Seksi "Invariansi Parameter" dihapus dari PDF: tidak ada kartu
        #  padanannya di halaman Pemilihan Model & Pemeriksaan Asumsi.)

        # ---- 5. PARAMETER BUTIR ----
        mrel <- rv$marginal_rel
        mrel <- if (length(mrel) == 1L) suppressWarnings(as.numeric(mrel))[1] else NA_real_
        if (!is.finite(mrel)) mrel <- NA_real_
        rp$section(tt("Parameter Butir"))
        rp$para(laporan_narasi("parameter", l))
        rp$kv(list(
          c(tt("Model Aktif"), shared$active_model_name %||% "-"),
          c(tt("Jumlah Butir"), length(items)),
          c(tt("Reliabilitas Marjinal"), if (is.finite(mrel)) format(mrel, digits = 4) else "-"),
          c(tt("Rentang theta laporan"), sprintf("[%.1f, %.1f]", t_min, t_max))
        ))
        if (has_hasil) {
          rp$table(rv$combined_df,
                   caption = tt("Parameter butir, chi-square, dan status kecocokan"),
                   note = paste0(tt("Status dari uji kecocokan S-X2 dengan"), " ",
                                 interp_alfa_label(cfg, length(items), l), "."),
                   status_cols = "Status")
          # Diagnostik parameter (DSS) — sama dengan kartu di halaman Hasil
          if (length(rv$warnings_dss) > 0) {
            rp$heading(tt("Diagnostik Parameter (DSS)"))
            rp$bullets(as.character(rv$warnings_dss))
            rp$para(tt("Pengaktifan prior parameter pada halaman Konfigurasi atau penggunaan model dengan kompleksitas yang lebih rendah (misalnya 2PL alih-alih 3PL) patut dipertimbangkan guna menghindari overfitting dan instabilitas estimasi."))
          }
          # Kecocokan model butir — sama dengan kartu ringkasan fit di halaman Hasil
          rp$heading(tt("Kecocokan model butir"))
          if (!is.null(rv$item_fit_df) && "Status" %in% names(rv$item_fit_df)) {
            n_total <- nrow(rv$item_fit_df)
            n_misfit <- sum(rv$item_fit_df$Status == "\U0000274C Tidak FIT", na.rm = TRUE)
            rp$para(interp_fit_text(n_total, n_misfit, th_val(cfg, "alpha_fit"),
                                    interp_fit_alpha(cfg, n_total), cfg, l))
            mag_fit <- interp_misfit_magnitudes(rv$item_fit_df, l)
            if (!is.null(mag_fit)) rp$para(mag_fit)
            if (n_misfit > 0) {
              rp$bullets(list(
                paste0(tt("Pada sampel besar, chi-square butir sangat sensitif sehingga deviasi praktis yang kecil bisa tetap signifikan secara statistik."), " ",
                       tt("Lihat besar deviasi, bukan hanya nilai p.")),
                paste0(tt("Daya beda yang sangat rendah atau negatif adalah alasan yang lebih kuat untuk merevisi atau menghapus butir daripada ketidakcocokan statistik semata."), " ",
                       tt("Telaah konten, kunci jawaban, dan distraktor sebelum memutuskan.")),
                paste0(tt("Keputusan mempertahankan atau menghapus butir memerlukan informasi isi butir yang tidak ada pada berkas data ini; aplikasi hanya dapat melaporkan besaran deviasi statistik."), " ",
                       tt("Butir misfit bukan perintah otomatis untuk menghapus butir."))
              ))
            }
          } else {
            rp$para(tt("Uji kecocokan butir tidak tersedia untuk model aktif."))
          }
          # Interpretasi parameter butir — sama dengan kartu interpretasi di halaman Hasil.
          # Teks utama hanya memuat distribusi + butir bermasalah; versi lengkap
          # seluruh butir menjadi lampiran bila checkbox lampiran aktif.
          rows <- interp_uraikan_params(rv$params_df, nfact = get_model_nfact(mod))
          rd_pdf <- tryCatch(rentang_dim(), error = function(e) NULL)
          if (is.null(rd_pdf) || length(rd_pdf) == 0) rd_pdf <- list(sebaran_theta(NULL))
          isi_all_pdf <- list()
          flagged_pdf <- logical(0)
          ka <- character(0); kb <- character(0)
          if (length(rows) > 0) {
            ka <- vapply(rows, function(r) kelas_a(r$a[1], cfg), character(1))
            kb <- vapply(seq_along(rows), function(i)
              kelas_b(suppressWarnings(mean(rows[[i]]$b[is.finite(rows[[i]]$b)])), cfg, rd_pdf[[min(i, length(rd_pdf))]]), character(1))
            meta_pdf <- tryCatch(meta_butir(), error = function(e) NULL)
            frek_pdf <- tryCatch(interp_frek_kategori(shared$raw_data), error = function(e) NULL)
            alfa_eff <- interp_fit_alpha(cfg, length(rows))
            fitp <- NULL
            if (!is.null(rv$item_fit_df) && all(c("Item", "p_value") %in% names(rv$item_fit_df))) {
              fitp <- stats::setNames(as.numeric(rv$item_fit_df$p_value),
                                      as.character(rv$item_fit_df$Item))
            }
            label_dim <- paste0("F", seq_len(max(1L, get_model_nfact(mod))))
            ncat_b_pdf <- length(cfg$b_batas %||% IRT_AMBANG_DEFAULT$b_batas) + 1L
            for (i in seq_along(rows)) {
              r  <- rows[[i]]
              pv <- if (!is.null(fitp) && r$item %in% names(fitp)) fitp[[r$item]] else NA_real_
              st <- if (is.finite(pv)) (if (pv > alfa_eff) "FIT" else "Tidak FIT") else NA_character_
              mm <- if (!is.null(meta_pdf) && i <= nrow(meta_pdf)) meta_pdf[i, ] else NULL
              isi <- if (!is.null(mm) && isTRUE(mm$nominal)) {
                interp_nominal_text(r$item, l)
              } else {
                interp_baris_item(r, cfg, l, t, rentang = rd_pdf, fit = st, alpha_eff = alfa_eff,
                                  model_kumulatif = if (!is.null(mm)) isTRUE(mm$kumulatif) else TRUE,
                                  frek = if (!is.null(frek_pdf) && i <= length(frek_pdf)) frek_pdf[[i]] else NULL,
                                  label_dim = if (get_model_nfact(mod) > 1) label_dim else NULL)
              }
              isi_all_pdf[[i]] <- isi
              flagged_pdf[i] <- identical(st, "Tidak FIT") ||
                ka[i] %in% c("negatif", "ekstrem", "kat1") ||
                kb[i] %in% c("kat1", paste0("kat", ncat_b_pdf))
            }
          }
          ai_hasil_txt <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$hasil %||% NULL else NULL
          if (!is.null(ai_hasil_txt) && nzchar(ai_hasil_txt)) {
            rp$para(paste0(tt("Interpretasi berikut disusun dengan bantuan AI"),
                           " (", shared$ai_cfg$model %||% "-", tt("); mohon ditelaah.")))
            rp$para(ai_hasil_txt)
          } else if (length(rows) > 0) {
            rp$heading(tt("Interpretasi Parameter Butir"))
            rp$para(interp_item_counts_text(ka, cfg, l, t$a_label))
            rp$para(interp_b_counts_text(kb, rd_pdf[[1]], cfg, l, t$konteks))
            if (any(flagged_pdf)) {
              rp$para(tt("Hanya butir yang bermasalah (tidak FIT, daya beda negatif/ekstrem/sangat rendah, atau letak ekstrem) yang diinterpretasikan di bawah; interpretasi lengkap seluruh butir tersedia sebagai lampiran bila dipilih."))
              for (i in which(flagged_pdf)) rp$bullets(as.character(isi_all_pdf[[i]]))
            } else {
              rp$para(tt("Tidak ada butir yang terindikasi bermasalah berdasarkan kriteria daya beda, letak, tebakan, dan kecocokan yang aktif."))
            }
          }
          rp$heading(tt("Reliabilitas"))
          rp$para(interp_rel_text(if (is.null(mrel)) NA_real_ else mrel, cfg, l))
        } else {
          rp$para(tt("Tabel parameter butir belum tersedia; hasil analisis di halaman Hasil belum dijalankan pada sesi ini."))
        }

        # ---- 6. KURVA KARAKTERISTIK BUTIR ----
        rp$section(tt("Kurva Karakteristik Butir"))
        rp$para(laporan_narasi("icc", l))
        # ICC per lembar (tata letak sama dengan layar)
        ncols_icc <- min(max(as.integer(rv$icc_cols %||% 1L), 1L), 7L)
        rows_icc <- if (ncols_icc <= 1L) 1L else if (ncols_icc <= 2L) 3L else 2L
        per_icc <- max(1L, ncols_icc * rows_icc)
        grp_icc <- ceiling(seq_along(items) / per_icc)
        n_grp_icc <- length(unique(grp_icc))
        for (g in unique(grp_icc)) local({
          sub <- items[grp_icc == g]
          rp$figure(function() build_icc_facet(mod, sub, rv$params_df, ncols_icc),
                    caption = paste0(tt("Kurva karakteristik butir (ICC)"), " - ",
                                     sprintf(tt("lembar %d dari %d"), g, n_grp_icc)),
                    note = paste0(tt("Tata letak grid"), " ", ncols_icc, " ",
                                  tt("kolom, sama dengan tampilan di layar.")))
        })

        # Permukaan ICC multidimensi per butir terpilih (statis, mengikuti
        # pengaturan surface di halaman Hasil; untuk politomus semua
        # kategori digambar sebagai panel terpisah).
        if (get_model_nfact(mod) >= 2L) {
          rp$heading(tt("Permukaan ICC per Butir (Multidimensi)"))
          if (get_model_nfact(mod) > 7L) {
            rp$para(tt("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi."))
          } else {
            cfg_icc_pdf <- tryCatch(icc_surf_config(), error = function(e) NULL)
            if (!is.null(cfg_icc_pdf)) {
              item_icc_nm <- items[cfg_icc_pdf$item_idx] %||% ""
              rp$figure(function() build_surf_png("icc", cfg_icc_pdf, l),
                        caption = paste0(tt("Permukaan ICC multidimensi"), " \u2014 ", item_icc_nm),
                        note = tt("Permukaan statis mengikuti pengaturan di halaman Hasil (sumbu, faktor tetap, batas, dan resolusi yang sama); arah baca: 45 derajat pada dua sumbu aktif dan 90 derajat pada faktor tetap."))
              if (isTRUE(cfg_icc_pdf$contour)) {
                rp$figure(function() build_surf_contour_gg("icc", cfg_icc_pdf, l),
                          caption = paste0(tt("Peta kontur ICC multidimensi"), " \u2014 ", item_icc_nm),
                          note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
              }
            }
          }
        }

        # Arah baca informasi: sama dengan setelan layar
        arah_pdf <- local({
          nf_pdf <- get_model_nfact(mod)
          v <- input$info_arah
          if (length(v) != 1L || is.na(v) || !nzchar(v)) v <- "satuan"
          if (nf_pdf > 2L && identical(v, "mirt45")) v <- "satuan"
          if (nf_pdf < 2L || !v %in% names(ARAH_INFO_LABEL)) {
            return(list(arah = NULL, faktor = 1L, degrees = NULL, subjudul = NULL,
                        label = NULL, nf = nf_pdf))
          }
          f <- suppressWarnings(as.integer(input$info_faktor %||% 1L))
          if (length(f) != 1L || is.na(f) || f < 1L || f > nf_pdf) f <- 1L
          lbl <- tt(ARAH_INFO_LABEL[[v]])
          extra <- if (identical(v, "faktor")) paste0(" (Theta", f, ")") else ""
          list(arah = v, faktor = f, degrees = arah_degrees(nf_pdf, v, f),
               label = lbl, subjudul = paste0(tt("Arah baca"), ": ", lbl, extra),
               nf = nf_pdf)
        })
        arah_note <- if (length(arah_pdf$subjudul) == 1L && nzchar(arah_pdf$subjudul)) {
          paste0(arah_pdf$subjudul, ".")
        } else ""

        # ---- 7. FUNGSI INFORMASI BUTIR ----
        rp$section(tt("Fungsi Informasi Butir"))
        rp$para(laporan_narasi("iif", l))
        ncols_iif <- min(max(as.integer(rv$iif_cols %||% 1L), 1L), 7L)
        rows_iif <- if (ncols_iif <= 1L) 1L else if (ncols_iif <= 2L) 2L else 2L
        per_iif <- max(1L, ncols_iif * rows_iif)
        grp_iif <- ceiling(seq_along(items) / per_iif)
        n_grp_iif <- length(unique(grp_iif))
        for (g in unique(grp_iif)) local({
          sub <- items[grp_iif == g]
          rp$figure(function() build_iif_facet(mod, sub, rv$params_df, ncols_iif,
                                               cfg = arah_pdf),
                    caption = paste0(tt("Fungsi informasi butir dan galat baku"), " - ",
                                     sprintf(tt("lembar %d dari %d"), g, n_grp_iif)),
                    note = paste0(tt("Segitiga hijau menandai titik galat baku minimum."),
                                  if (nzchar(arah_note)) paste0(" ", arah_note) else ""))
        })

        # Permukaan IIF & ISE multidimensi per butir terpilih (statis,
        # mengikuti mode radio dan pengaturan di halaman Hasil).
        if (get_model_nfact(mod) >= 2L) {
          rp$heading(tt("Permukaan IIF & ISE per Butir (Multidimensi)"))
          if (get_model_nfact(mod) > 7L) {
            rp$para(tt("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi."))
          } else {
            cfg_iif_pdf <- tryCatch(iif_surf_config(), error = function(e) NULL)
            if (!is.null(cfg_iif_pdf)) {
              item_iif_nm <- items[cfg_iif_pdf$item_idx] %||% ""
              rp$figure(function() build_surf_png(cfg_iif_pdf$mode, cfg_iif_pdf, l),
                        caption = paste0(tt("Permukaan IIF & ISE multidimensi"), " \u2014 ", item_iif_nm),
                        note = tt("Permukaan statis mengikuti pengaturan di halaman Hasil (mode, sumbu, faktor tetap, batas, dan resolusi yang sama); arah baca: 45 derajat pada dua sumbu aktif dan 90 derajat pada faktor tetap."))
              if (isTRUE(cfg_iif_pdf$contour)) {
                if (cfg_iif_pdf$mode == "iif_ise" && identical(cfg_iif_pdf$dual_style, "side")) {
                  rp$figure(function() build_surf_contour_gg(cfg_iif_pdf$mode, cfg_iif_pdf, l, what = "info"),
                            caption = paste0(tt("Peta kontur IIF & ISE multidimensi"), " \u2014 ", item_iif_nm),
                            note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
                  rp$figure(function() build_surf_contour_gg(cfg_iif_pdf$mode, cfg_iif_pdf, l, what = "err"),
                            caption = paste0(tt("Peta kontur IIF & ISE multidimensi"), " \u2014 ", item_iif_nm),
                            note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
                } else {
                  rp$figure(function() build_surf_contour_gg(cfg_iif_pdf$mode, cfg_iif_pdf, l,
                                                            what = if (cfg_iif_pdf$mode == "iif_ise") "overlay" else "single"),
                            caption = paste0(tt("Peta kontur IIF & ISE multidimensi"), " \u2014 ", item_iif_nm),
                            note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
                }
              }
            }
          }
        }

        # ---- 8. FUNGSI INFORMASI TES ----
        # Untuk model multidimensi blok kurva 2D direksional ini tidak
        # dimuat (sama dengan kartu TIF & SEM yang disembunyikan di
        # halaman Hasil); informasi tesnya disajikan lewat peta
        # kondisional dan permukaan 3D pada blok 8b di bawah.
        if (isTRUE(arah_pdf$nf < 2L)) {
        rp$section(tt("Fungsi Informasi Tes"))
        rp$para(laporan_narasi("tif", l))
        if (isTRUE(arah_pdf$nf >= 2L)) {
          # Kurva TIF utama model multidimensi adalah kurva direksional
          # (mengikuti arah baca layar), bukan kurva tunggal seperti pada
          # model unidimensi; permukaan penuhnya ada pada peta di bawah.
          rp$para(paste0(
            tt("Model ini multidimensi: informasi tes adalah fungsi arah, bukan satu kurva tunggal."),
            " ",
            tt("Kurva pada gambar ini dibaca sepanjang arah yang dipilih di halaman Hasil"),
            " (", arah_pdf$subjudul, "). ",
            tt("Peta kondisional dua dimensi pada seksi berikutnya menampilkan permukaan informasi tes secara penuh pada dua faktor pilihan.")))
        }
        rp$figure(function() build_tif_plot(mod, t_min, t_max, cfg = arah_pdf),
                  caption = paste0(tt("Fungsi informasi tes dan SE"), " (theta ",
                                   sprintf("%.1f", t_min), " \u2013 ", sprintf("%.1f", t_max), ")"),
                  note = paste0(tt("SE = 1/sqrt(I(theta)); makin tinggi informasi, makin kecil galat pengukuran."),
                                if (nzchar(arah_note)) paste0(" ", arah_note) else ""))

        # ---- 8a. TITIK POTONG TIF & SEM (interpretasi, tanpa grafik kedua) ----
        # Grafik TIF & SEM hanya ditampilkan sekali (seksi 8 di atas);
        # blok ini hanya menghitung titik potongnya untuk interpretasi,
        # sama dengan kartu TIF di halaman Hasil.
        tryCatch({
          grid_seq_area <- seq(t_min, t_max, by = 0.05)
          theta_mat_area <- build_theta_matrix(mod, grid_seq_area,
                                               arah_pdf$arah, arah_pdf$faktor)
          ti_area <- as.numeric(calc_test_info(mod, theta_mat_area,
                                               get_model_nfact(mod), arah_pdf$degrees))
          cut_idx_area <- which(ti_area >= 1.0)
          t1_area <- if (length(cut_idx_area) > 0L) grid_seq_area[min(cut_idx_area)] else NA_real_
          t2_area <- if (length(cut_idx_area) > 0L) grid_seq_area[max(cut_idx_area)] else NA_real_
          has_cut_area <- is.finite(t1_area) && is.finite(t2_area) && t2_area > t1_area
          # Interpretasi titik potong — sama dengan kartu TIF di halaman Hasil
          if (has_cut_area) {
            rp$para(paste0(
              if (identical(t$konteks, "non_tes")) tt("Instrumen non-tes ini") else tt("Tes ini"), " ",
              tt("dirancang untuk mengukur"), " ", tt(t$unit), " ", tt(t$theta), " ",
              tt("pada rentang"), " \U000003B8\u2081 = ", sprintf("%.2f", t1_area),
              " ", tt("hingga"), " \U000003B8\u2082 = ", sprintf("%.2f", t2_area),
              tt(", dengan"), " \U000003B8\u2081", " ", tt("dan"), " \U000003B8\u2082", " ",
              tt("merupakan absis titik potong kiri dan kanan antara kurva Fungsi Informasi Tes (TIF) dan Standard Error of Measurement (SEM).")))
            rp$para(paste0(
              tt("Pada rentang tersebut, nilai Fungsi Informasi Tes berada di atas nilai SEM sehingga galat pengukuran mencapai posisi terendahnya. Puncak fungsi informasi dicapai pada"),
              " \U000003B8 = ", sprintf("%.2f", grid_seq_area[which.max(ti_area)]), " ",
              tt("dengan nilai informasi maksimum sebesar"), " ", sprintf("%.2f", max(ti_area)), "."))
          }
        }, error = function(e) NULL)

        # Pita presisi TIF — sama dengan kartu TIF di halaman Hasil
        # (dulu sub-seksi "Mutu pengukuran" pada seksi Interpretasi Hasil)
        grid_pdf <- seq(t_min, t_max, by = 0.02)
        nf_pdf <- get_model_nfact(mod)
        theta_mat_pdf <- build_theta_matrix(mod, grid_pdf, arah_pdf$arah, arah_pdf$faktor)
        ti_pdf <- calc_test_info(mod, theta_mat_pdf, nf_pdf, arah_pdf$degrees)
        rp$bullets(interp_tif_text(grid_pdf, ti_pdf, cfg, l, t,
                                   arah_label = arah_pdf$label,
                                   nf = arah_pdf$nf %||% 1L))
        }

        # ---- 8b. TIF & SE MULTIDIMENSI (permukaan kondisional) ----
        # Mengikuti mode radio dan pengaturan panel TIF & SE di halaman
        # Hasil (TIF saja / TSE saja / TIF & TSE, sumbu, faktor tetap,
        # batas, resolusi, dan kontur bila diaktifkan).
        if (isTRUE(arah_pdf$nf >= 2L)) {
          rp$section(tt("Fungsi Informasi Tes & SE (Multidimensi)"))
          if (isTRUE(arah_pdf$nf > 7L)) {
            rp$para(tt("Permukaan multidimensi hanya tersedia untuk model 2 sampai 7 dimensi."))
          } else {
            rp$para(paste0(
              tt("Model ini multidimensi: informasi tes adalah fungsi dua faktor (direksional), bukan satu kurva tunggal."),
              " ",
              tt("Permukaan pada gambar berikut mengikuti mode, sumbu, dan faktor tetap yang dipilih di halaman Hasil.")))
            cfg_tif_pdf <- tryCatch(tif_surf_config(), error = function(e) NULL)
            if (!is.null(cfg_tif_pdf)) {
              rp$figure(function() build_surf_png(cfg_tif_pdf$mode, cfg_tif_pdf, l),
                       caption = tt("Permukaan TIF & TSE multidimensi"),
                       note = tt("Permukaan statis mengikuti pengaturan di halaman Hasil (mode, sumbu, faktor tetap, batas, dan resolusi yang sama); arah baca: 45 derajat pada dua sumbu aktif dan 90 derajat pada faktor tetap."))
              if (isTRUE(cfg_tif_pdf$contour)) {
                if (cfg_tif_pdf$mode == "tif_se" && identical(cfg_tif_pdf$dual_style, "side")) {
                  rp$figure(function() build_surf_contour_gg(cfg_tif_pdf$mode, cfg_tif_pdf, l, what = "info"),
                            caption = tt("Peta kontur TIF & TSE multidimensi"),
                            note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
                  rp$figure(function() build_surf_contour_gg(cfg_tif_pdf$mode, cfg_tif_pdf, l, what = "err"),
                            caption = tt("Peta kontur TIF & TSE multidimensi"),
                            note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
                } else {
                  rp$figure(function() build_surf_contour_gg(cfg_tif_pdf$mode, cfg_tif_pdf, l,
                                                            what = if (cfg_tif_pdf$mode == "tif_se") "overlay" else "single"),
                            caption = tt("Peta kontur TIF & TSE multidimensi"),
                            note = tt("Peta adalah informasi tes kondisional: hanya dua sumbu yang dipetakan yang berubah, faktor lainnya dikunci pada nilai yang diisi di panel (bawaan 0)."))
                }
              }
              # Interpretasi permukaan informasi (puncak & rentang) dari
              # grid informasi yang sama dengan gambar permukaan.
              tryCatch({
                sg_pdf <- build_surface_grid(cfg_tif_pdf$nf, cfg_tif_pdf$axis_x,
                                             cfg_tif_pdf$axis_y, cfg_tif_pdf$fixed_theta,
                                             cfg_tif_pdf$ranges, cfg_tif_pdf$resolution)
                info_pdf <- surface_raw("tif", cfg_tif_pdf$mod, NULL, sg_pdf$theta,
                                        cfg_tif_pdf$nf, cfg_tif_pdf$degrees)$vecs[[1]]
                df_pdf <- data.frame(
                  ThetaX = rep(sg_pdf$xs, times = length(sg_pdf$ys)),
                  ThetaY = rep(sg_pdf$ys, each = length(sg_pdf$xs)),
                  Information = info_pdf, stringsAsFactors = FALSE)
                attr(df_pdf, "axis_x") <- cfg_tif_pdf$axis_x
                attr(df_pdf, "axis_y") <- cfg_tif_pdf$axis_y
                attr(df_pdf, "fixed_theta") <- cfg_tif_pdf$fixed_theta
                attr(df_pdf, "nfact") <- cfg_tif_pdf$nf
                for (s in interp_mirt_map_text(df_pdf, cfg, l)) rp$para(s)
              }, error = function(e) NULL)
            }
          }
        }

        # ---- 9. ESTIMASI KEMAMPUAN PESERTA (skor/DIF saja) ----
        if (include_skor) {
        rp$section(tt("Estimasi Kemampuan Peserta"))
        rp$para(laporan_narasi("theta", l))
        theta_tab <- local({
          te <- shared$theta_estimates
          if (is.null(te) || !any(grepl("^Theta", names(te)))) {
            te <- tryCatch(as.data.frame(mirt::fscores(mod, se.fscore = TRUE)),
                           error = function(e) NULL)
            if (!is.null(te)) {
              tc <- grep("^Theta|^F[0-9]*$", names(te))
              sc <- grep("^SE", names(te))
              if (length(tc)) names(te)[tc] <- paste0("Theta", seq_along(tc))
              if (length(sc)) names(te)[sc] <- paste0("SE_Theta", seq_along(sc))
            }
          }
          te
        })
        tcols <- if (!is.null(theta_tab)) grep("^Theta", names(theta_tab), value = TRUE) else character(0)
        scol  <- if (!is.null(theta_tab)) grep("^SE", names(theta_tab), value = TRUE) else character(0)
        if (length(tcols) == 0 || is.null(theta_tab) || nrow(theta_tab) == 0) {
          rp$para(tt("Estimasi kemampuan peserta tidak tersedia pada sesi ini."))
        } else {
          rp$para(paste0(tt("Metode estimasi"), ": ", shared$metode_estimasi %||% "-", ". ",
                         tt("Jumlah Peserta"), ": ", nrow(theta_tab), "."))
          f3 <- function(x) {
            v <- suppressWarnings(as.numeric(x))
            v[is.finite(v)] <- round(v[is.finite(v)], 3)
            v[abs(v) < 5e-4] <- 0
            out <- rep("-", length(v)); ok <- is.finite(v)
            out[ok] <- format(v[ok], nsmall = 3, trim = TRUE)
            out
          }
          ringkas <- data.frame(
            Dimensi = tcols,
            n = vapply(tcols, function(tc) sum(is.finite(theta_tab[[tc]])), integer(1)),
            Rerata = f3(vapply(tcols, function(tc) mean(theta_tab[[tc]], na.rm = TRUE), numeric(1))),
            SD = f3(vapply(tcols, function(tc) stats::sd(theta_tab[[tc]], na.rm = TRUE), numeric(1))),
            Min = f3(vapply(tcols, function(tc) min(theta_tab[[tc]], na.rm = TRUE), numeric(1))),
            Median = f3(vapply(tcols, function(tc) stats::median(theta_tab[[tc]], na.rm = TRUE), numeric(1))),
            Max = f3(vapply(tcols, function(tc) max(theta_tab[[tc]], na.rm = TRUE), numeric(1))),
            check.names = FALSE, stringsAsFactors = FALSE)
          names(ringkas) <- c(tt("Dimensi"), tt("n"), tt("Rerata"), tt("SD"),
                              tt("Min"), tt("Median"), tt("Max"))
          if (length(scol)) {
            ringkas[[tt("Rerata SE")]] <- f3(vapply(seq_along(tcols), function(j) {
              sc <- scol[min(j, length(scol))]
              mean(theta_tab[[sc]], na.rm = TRUE)
            }, numeric(1)))
          }
          rp$table(ringkas, caption = tt("Ringkasan sebaran estimasi kemampuan"),
                   note = if (length(scol)) tt("Theta berskala logit dengan rerata populasi acuan nol; SE adalah galat baku estimasi per peserta.")
                          else tt("Theta berskala logit dengan rerata populasi acuan nol; galat baku estimasi ikut dilaporkan setelah halaman Penskoran dijalankan."))
          # Untuk model multidimensi, jangan menampilkan skor mentah total:
          # theta dibaca sebagai profil per dimensi, bukan satu skor total.
          nf_pdf_x <- get_model_nfact(mod)
          rs <- if (nf_pdf_x <= 1L) {
            if ("Raw_Score" %in% names(theta_tab)) theta_tab$Raw_Score else {
              dd <- shared$raw_data
              ik <- intersect(items, names(dd))
              if (length(ik) && !is.null(dd) && nrow(dd) == nrow(theta_tab))
                as.integer(rowSums(dd[, ik, drop = FALSE], na.rm = TRUE)) else NULL
            }
          } else NULL
          tab <- data.frame(
            Peserta = if ("ID" %in% names(theta_tab)) as.character(theta_tab$ID)
                      else paste0("P", sprintf("%03d", seq_len(nrow(theta_tab)))),
            check.names = FALSE, stringsAsFactors = FALSE)
          names(tab) <- tt("Peserta")
          if (!is.null(rs)) tab[[tt("Skor Mentah")]] <- rs
          for (tc in tcols) tab[[tc]] <- f3(theta_tab[[tc]])
          if (length(scol)) for (j in seq_along(tcols)) {
            sc <- scol[min(j, length(scol))]
            tab[[paste0("SE ", tcols[j])]] <- f3(theta_tab[[sc]])
          }
          rp$table(tab, caption = tt("Estimasi kemampuan tiap peserta"),
                   note = if (nf_pdf_x > 1L) {
                     paste0(tt("Profil multidimensi: theta dan SE dibaca per dimensi; tidak ada penjumlahan menjadi skor total. "),
                            tt("Angka dibaca relatif terhadap sebaran sampel, bukan sebagai peringkat."))
                   } else {
                     paste0(tt("ID peserta dibuat berurutan bila berkas data tidak memuat kolom identitas."), " ",
                            tt("Angka dibaca relatif terhadap sebaran sampel, bukan sebagai peringkat."))
                   })
          ai_skor_txt <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$skor %||% NULL else NULL
          if (!is.null(ai_skor_txt) && nzchar(ai_skor_txt)) {
            rp$para(paste0(tt("Interpretasi skor berikut disusun dengan bantuan AI"),
                           " (", shared$ai_cfg$model %||% "-", tt("); mohon ditelaah.")))
            rp$para(ai_skor_txt)
          }
          # Interpretasi sebaran theta per dimensi — sama dengan halaman Skor
          tk_pdf <- ik_terms(interp_konteks(shared))
          mth_now <- shared$metode_estimasi %||% "EAP"
          for (tc in tcols) {
            v <- suppressWarnings(as.numeric(theta_tab[[tc]]))
            lab_dim <- if (length(tcols) == 1L) tt(tk_pdf$theta)
              else paste0(tt("Dimensi"), " ", sub("^Theta", "", tc))
            rp$heading(lab_dim)
            for (s in interp_theta_sebaran_text(v, cfg, l, tk_pdf, mth_now)) rp$para(s)
            if (length(scol)) {
              scj <- scol[min(which(tc == tcols), length(scol))]
              sev <- suppressWarnings(as.numeric(theta_tab[[scj]]))
              idx_max <- which.max(sev)
              if (length(idx_max) == 1L && is.finite(sev[idx_max]) && is.finite(v[idx_max]))
                for (s2 in interp_individu_text(v[idx_max], sev[idx_max], NA_real_, NA_real_, l))
                  rp$para(s2)
            }
          }
          rp$para(interp_metode_theta_text(mth_now, l))
          # Ringkasan konversi skor (bila sudah dijalankan di halaman Skor)
          scv <- shared$score_conversion
          if (!is.null(scv) && is.data.frame(scv)) {
            s_cols_pdf <- grep("^Skor", names(scv), value = TRUE)
            if (length(s_cols_pdf)) {
              rp$heading(tt("Konversi Skor"))
              rp$para(tt("Konversi diterapkan secara terpisah untuk setiap dimensi dan tidak menghasilkan penjumlahan menjadi skor total."))
              for (scol2 in s_cols_pdf) {
                v2 <- suppressWarnings(as.numeric(scv[[scol2]]))
                v2 <- v2[is.finite(v2)]
                if (length(v2))
                  rp$para(paste0(scol2, ": ", tt("minimum"), " ", sprintf("%.2f", min(v2)), ", ",
                                 tt("rata-rata"), " ", sprintf("%.2f", mean(v2)), ", ",
                                 tt("maksimum"), " ", sprintf("%.2f", max(v2)), "."))
              }
            }
          }
        }
        }  # akhir include_skor

        # ---- 9b. WRIGHT MAP (skor/DIF saja) ----
        if (include_skor && !is.null(shared$wright_map_plot)) {
          rp$section(tt("Wright Map (Peserta vs Butir)"))
          rp$para(laporan_narasi("wright", l))
          wm <- shared$wright_map_plot
          rp$figure(function() if (!is.null(wm)) print(wm),
                    caption = tt("Wright map: sebaran peserta dan letak butir"),
                    note = paste0(
                      tt("Histogram menunjukkan sebaran peserta pada sumbu theta; tanda silang berlabel adalah letak butir (b) pada dimensi dominannya."),
                      " ",
                      tt("Butir yang letaknya di antara dua kelompok peserta memberi informasi maksimum untuk membedakan kelompok itu.")))
          locs_wm <- tryCatch(wright_item_locations(mod), error = function(e) NULL)
          if (!is.null(locs_wm) && exists("theta_tab") && !is.null(theta_tab)) {
            th_by_dim <- lapply(tcols, function(tc) suppressWarnings(as.numeric(theta_tab[[tc]])))
            for (s in interp_wright_text(th_by_dim, locs_wm, cfg, l)) rp$para(s)
          }
        }

        # Seksi "Interpretasi Hasil" lama dibubarkan: isinya kini
        # tersebar mengikuti urutan halaman Hasil -- interpretasi
        # parameter, kecocokan butir, dan reliabilitas di seksi 5;
        # pita presisi TIF di seksi 8. Tanpa pengantar seksi tersendiri.

        # ---- 11. HASIL DIF (pintu halaman DIF saja) ----
        if (include_dif) {
          dif_df <- shared$dif_results
          dif_mt <- shared$dif_meta
          if (!is.null(dif_df) && nrow(dif_df) > 0) {
            rp$section(tt("Hasil Analisis DIF"))
            rp$para(laporan_narasi("dif", l))
            mth <- dif_mt$method %||% "-"
            grp_lbl <- if (!is.null(dif_mt$groups)) paste(dif_mt$groups, collapse = " vs ") else "-"
            rp$para(paste0(
              tt("Metode"), ": ", tt(if (identical(dif_mt$family %||% "", "mirt")) "LRT MIRT" else mth),
              " | ", tt("Kelompok"), ": ", grp_lbl,
              " | ", tt("Alpha"), ": ", format(dif_mt$alpha %||% 0.05, nsmall = 3),
              " | ", tt("Butir diuji"), ": ", dif_mt$n_tested %||% nrow(dif_df),
              if (length(dif_mt$anchors %||% character(0)))
                paste0(" | ", tt("Anchor"), ": ", paste(dif_mt$anchors, collapse = ", "))
              else "", ". ",
              if (isTRUE(dif_mt$converged)) tt("Model DIF konvergen penuh.")
              else tt("Perhatian: model DIF belum konvergen penuh; tafsirkan dengan hati-hati.")))
            n_dif <- sum(grepl("DIF", dif_df$Status, fixed = TRUE) &
                           !grepl("Tidak", dif_df$Status, fixed = TRUE), na.rm = TRUE)
            rp$para(paste0(tt("Butir terindikasi DIF"), ": ", n_dif, " ",
                           tt("dari"), " ", nrow(dif_df), " ", tt("butir diuji"), ". ",
                           tt("Koreksi multiuji: Holm di dalam butir lalu FDR antar butir; status mengikuti p yang disesuaikan FDR.")))
            rp$table(dif_df,
                     caption = tt("Status DIF tiap butir"),
                     note = tt("Butir anchor tidak diuji dan dipakai sebagai acuan penyetaraan; butir DIF diperiksa isinya sebelum diputuskan mengubah atau menghapus."),
                     status_cols = "Status")
            # Interpretasi formal DIF — sama dengan kartu interpretasi halaman DIF
            n_tested_pdf <- dif_mt$n_tested %||% nrow(dif_df)
            alpha_pdf <- suppressWarnings(as.numeric(dif_mt$alpha %||% 0.05))
            for (s in interp_dif_text(n_items = n_tested_pdf, n_sig = n_dif,
                                      alpha = alpha_pdf, metode = dif_mt$method %||% "lrt", l,
                                      dif_df = dif_df))
              rp$para(s)
            if (identical(dif_mt$family %||% "", "mirt")) {
              rp$para(paste0(
                tt("Model DIF: MIRT. Parameter yang dapat berbeda ialah intercept (DIF uniform) dan slope per dimensi (DIF nonuniform). "),
                if (isTRUE(dif_mt$nonuniform)) tt("DIF nonuniform per faktor ikut diuji dalam analisis ini. ")
                else tt("DIF nonuniform per faktor tidak diuji; opsi tersebut dapat diaktifkan pada panel kiri apabila diperlukan. "),
                tt("Plot DIF merupakan irisan kondisional: satu dimensi divariasikan dengan dimensi lain dikunci pada 0.")))
            }
            if (length(dif_mt$anchors %||% character(0)))
              rp$para(paste0(tt("Butir anchor berikut tidak diuji dan berfungsi sebagai acuan penyetaraan: "),
                             paste(dif_mt$anchors, collapse = ", "), "."))
            rp$heading(tt("Pertimbangan Keputusan"))
            rp$para(paste0(tt("Indikasi DIF tidak secara otomatis menjadi alasan untuk menghapus butir."),
                           " ", tt("Keputusan untuk mempertahankan, merevisi, atau menghapus butir perlu mempertimbangkan bukti berikut.")))
            rp$bullets(list(tt("Landasan teori."), tt("Blueprint atau kisi-kisi instrumen."),
                            tt("Validitas isi."), tt("Tujuan pengembangan instrumen.")))
            rp$para(tt("Hasil analisis DIF berfungsi sebagai bahan pertimbangan ilmiah, bukan sebagai keputusan akhir."))
            ai_dif_txt <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$dif %||% NULL else NULL
            if (!is.null(ai_dif_txt) && nzchar(ai_dif_txt)) {
              rp$para(paste0(tt("Interpretasi DIF berikut disusun dengan bantuan AI"),
                             " (", shared$ai_cfg$model %||% "-", tt("); mohon ditelaah.")))
              rp$para(ai_dif_txt)
            }
          } else {
            rp$section(tt("Hasil Analisis DIF"))
            rp$para(tt("Hasil DIF belum tersedia pada sesi ini; jalankan analisis di halaman DIF terlebih dahulu."))
          }
        }

        # ---- LAMPIRAN: interpretasi per-butir lengkap (opsional) ----
        if (isTRUE(shared$pdf_lampiran_butir %||% FALSE) && length(isi_all_pdf) > 0) {
          rp$section(tt("Lampiran: Interpretasi Per-Butir Lengkap"))
          for (s in isi_all_pdf) rp$bullets(as.character(s))
        }

        rp$build(file)
    }

    # Mesin laporan PDF (grid dua pass, gaya SEMCompass) diregistrasi
    # ke shared agar modul Skor & DIF dapat memakainya per scope.
    shared$laporan_pdf <- laporan_pdf_content

    output$dl_report_pdf <- downloadHandler(
      filename = function() paste0("IRTcompass_Laporan_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
      content = function(file) {
        laporan_pdf_content("hasil", file)
      },
      contentType = "application/pdf"
    )
    
  })
}