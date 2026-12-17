# ================================================================
# 3S IRT - mod_dif.R
# Halaman Analisis Differential Item Functioning (DIF)
# Layout Sidebar + Main (konsisten dengan halaman Penskoran)
# ================================================================

# ================================================================
# UI
# ================================================================
mod_dif_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "sci-layout",

      # ===========================================
      # SIDEBAR KIRI: KONTROL
      # ===========================================
      div(
        class = "sci-sidebar",

        # --- 1. Sumber Dataset DIF ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
            tags$span("INPUT DATASET DIF"),
            actionButton(ns("help_dif_sumber"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),
          radioButtons(
            ns("dif_source_mode"),
            label = NULL,
            choices = c(
              "Gunakan Data dari Analisis Utama" = "main_data",
              "Unggah File Baru (.xlsx)"         = "upload_new"
            ),
            selected = "main_data",
            width = "100%"
          ),

          # --- Panel Mode 1: Data Utama ---
          conditionalPanel(
            condition = sprintf("input['%s'] == 'main_data'", ns("dif_source_mode")),
            div(
              style = "margin-top:12px; padding:10px 12px; background:var(--bg-section); border-radius:var(--radius); border:1px solid var(--border-light);",
              uiOutput(ns("ui_main_data_status")),
              actionButton(
                ns("btn_load_main_dif"),
                label = tagList(
                  tags$i(class = "fa fa-database", style = "margin-right:5px;"),
                  "Muat Data Utama"
                ),
                class = "btn btn-primary btn-block",
                style = "margin-top:8px;"
              )
            )
          ),

          # --- Panel Mode 2: File Baru ---
          conditionalPanel(
            condition = sprintf("input['%s'] == 'upload_new'", ns("dif_source_mode")),
            div(
              style = "margin-top:12px; padding:10px 12px; background:var(--bg-section); border-radius:var(--radius); border:1px solid var(--border-light);",
              fileInput(
                ns("file_dif"),
                label = NULL,
                accept = c(".xlsx"),
                placeholder = "Pilih file DIF (.xlsx)",
                width = "100%"
              ),
              div(
                style = "font-size:0.75em; color:var(--text-muted); font-style:italic; margin-bottom:8px;",
                "Kolom respons + 1 kolom pengelompokan (kategorikal)."
              ),
              actionButton(
                ns("btn_load_dif"),
                label = tagList(
                  tags$i(class = "fa fa-eye", style = "margin-right:5px;"),
                  "Muat File"
                ),
                class = "btn btn-primary btn-block"
              ),
              actionButton(
                ns("btn_reset_dif"),
                label = tagList(
                  tags$i(class = "fa fa-trash", style = "margin-right:5px;"),
                  "Reset"
                ),
                class = "btn btn-outline-danger btn-block btn-sm",
                style = "margin-top:6px;"
              )
            )
          ),

          # --- Ringkasan dataset (compact) ---
          uiOutput(ns("ui_dif_summary"))
        ),

        # --- 2. Konfigurasi Analisis DIF ---
        conditionalPanel(
          condition = paste0("output['", ns("dif_data_loaded"), "']"),
          div(
            class = "sci-section",
            div(
              class = "sci-section-title",
              style = "display:flex; justify-content:space-between; align-items:center; gap:8px;",
              tags$span("KONFIGURASI ANALISIS DIF"),
              actionButton(ns("help_dif_config"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary",
                           style = "padding:1px 8px; line-height:1;")
            ),
            selectInput(
              ns("group_var"),
              label = "Variabel Pengelompokan",
              choices = NULL,
              width = "100%"
            ),
            radioButtons(
              ns("dif_model_family"),
              label = "Keluarga Model DIF",
              choices = c(
                "Unidimensional" = "unidim",
                "Multidimensional (MIRT)" = "mirt"
              ),
              selected = "unidim",
              width = "100%"
            ),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'unidim'", ns("dif_model_family")),
              selectInput(
                ns("dif_model"),
                label = "Model IRT",
                choices = c(
                  "Rasch / 1PL" = "Rasch",
                  "2PL" = "2PL",
                  "3PL" = "3PL",
                  "GRM (Graded)" = "graded",
                  "GPCM" = "gpcm",
                  "PCM" = "PCM"
                ),
                selected = "2PL",
                width = "100%"
              )
            ),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'mirt'", ns("dif_model_family")),
              radioButtons(
                ns("dif_mirt_source"),
                label = "Sumber Sintaks Faktor",
                choices = c(
                  "Ambil dari model aktif" = "active",
                  "Input sintaks sendiri"  = "manual"
                ),
                selected = "active",
                width = "100%"
              ),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'active'", ns("dif_mirt_source")),
                uiOutput(ns("ui_dif_mirt_active"))
              ),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'manual'", ns("dif_mirt_source")),
                textAreaInput(
                  ns("dif_mirt_syntax"),
                  label = "Sintaks Faktor MIRT",
                  rows = 4,
                  placeholder = "F1 = 1-5\nF2 = 6-10\nF3 = 11-15\nF4 = 16-20",
                  width = "100%"
                )
              ),
              selectInput(
                ns("dif_mirt_itemtype"),
                label = "Tipe Butir MIRT",
                choices = c(
                  "2PL" = "2PL",
                  "Graded / GRM" = "graded",
                  "GPCM" = "gpcm",
                  "PCM" = "PCM"
                ),
                selected = "2PL",
                width = "100%"
              ),
              checkboxInput(
                ns("dif_mirt_nonuniform"),
                label = "Uji DIF nonuniform (slope per faktor; lebih lambat)",
                value = FALSE
              )
            ),
            selectizeInput(
              ns("dif_anchor"),
              label = "Anchor item (pilih manual)",
              choices = NULL,
              multiple = TRUE,
              options = list(
                plugins = list("remove_button"),
                placeholder = "Pilih item anchor..."
              ),
              width = "100%"
            ),
            uiOutput(ns("ui_dif_anchor_note")),
            uiOutput(ns("ui_dif_model_lock")),
            uiOutput(ns("ui_dif_method")),
            numericInput(
              ns("dif_alpha"),
              label = "Taraf Signifikansi (\U000003B1)",
              value = 0.05,
              min = 0.001,
              max = 0.1,
              step = 0.01,
              width = "100%"
            ),
            div(
              style = "font-size:0.75em; color:var(--text-muted); font-style:italic;",
              "Butir dengan p-value < \U000003B1 ditandai sebagai terindikasi DIF."
            ),
            actionButton(
              ns("btn_run_dif"),
              label = tagList(
                tags$i(class = "fa fa-rocket", style = "margin-right:6px;"),
                "Jalankan Analisis DIF"
              ),
              class = "btn btn-primary btn-block",
              style = "margin-top:10px; padding:10px; font-weight:700;"
            ),
            uiOutput(ns("ui_group_info"))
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
          tags$i(class = "fa fa-balance-scale-right"),
          "Analisis Differential Item Functioning (DIF)"
        ),

        # --- Empty state ---
        conditionalPanel(
          condition = paste0("!", "output['", ns("dif_data_loaded"), "']"),
          div(
            style = "text-align:center; padding:80px 40px; color:var(--text-muted);",
            tags$i(class = "fa-solid fa-balance-scale-right", style = "font-size:4em; margin-bottom:20px; color:#d1d5db;"),
            tags$br(),
            tags$span(style = "font-size:1.1em; font-weight:500;", "Belum ada dataset DIF dimuat"),
            tags$br(),
            tags$span(
              style = "display:inline-block; margin-top:10px; padding:8px 16px; border-radius:8px; background:var(--accent-light); border:1.5px solid var(--accent); font-size:0.95em; font-weight:700; color:var(--accent);",
              tags$i(class = "fa-solid fa-arrow-left", style = "margin-right:6px;"),
              "Muat dataset pada panel 'INPUT DATASET DIF' di kiri, atur konfigurasi, lalu klik 'Jalankan Analisis DIF'."
            )
          )
        ),

        # --- Konten (muncul setelah data dimuat) ---
        conditionalPanel(
          condition = paste0("output['", ns("dif_data_loaded"), "']"),
          tagList(

            # --- Catatan: kelompok DIF belum dipilih di halaman Input ---
            uiOutput(ns("ui_group_missing_note")),

            # --- Ringkasan Hasil (muncul setelah analisis selesai) ---
            conditionalPanel(
              condition = paste0("output['", ns("dif_done"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-chart-pie"), "Ringkasan Analisis DIF"),
                div(class = "output-card-body", uiOutput(ns("ui_dif_summary_result")))
              )
            ),

            # --- Tabel Hasil DIF (muncul setelah analisis selesai) ---
            conditionalPanel(
              condition = paste0("output['", ns("dif_done"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-table"), "Hasil Analisis DIF"),
                div(
                  class = "output-card-body",
                  div(style = "overflow-x:auto;", DTOutput(ns("tbl_dif"))),
                  tags$br(),
                  div(
                    style = "text-align:right;",
                    downloadButton(ns("dl_dif"), tagList(
                      tags$i(class = "fa fa-download", style = "margin-right:5px;"), "Ekspor ke Excel"),
                      class = "btn btn-success")
                  )
                )
              )
            ),

            # --- Visualisasi DIF (muncul setelah analisis selesai) ---
            conditionalPanel(
              condition = paste0("output['", ns("dif_done"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-chart-line"), "Visualisasi DIF (Item Expected Score)"),
                div(
                  class = "output-card-body",
                  layout_columns(
                    col_widths = c(4, 4, 4),
                    selectInput(
                      ns("dif_plot_item"),
                      label = "Pilih Butir",
                      choices = NULL,
                      width = "100%"
                    ),
                    div(
                      style = "padding-top:25px;",
                      actionButton(ns("dif_prev"), "\U000025C0 Prev",
                                   class = "btn btn-secondary", style = "margin-right:5px;"),
                      actionButton(ns("dif_next"), "Next \U000025B6",
                                   class = "btn btn-secondary")
                    ),
                    div(
                      style = "padding-top:25px;",
                      downloadButton(ns("dl_dif_plot"), "Simpan Gambar",
                                     class = "btn btn-success")
                    ),
                    conditionalPanel(
                      condition = paste0("output['", ns("dif_mirt_done"), "']"),
                      uiOutput(ns("ui_dif_plot_dim"))
                    )
                  ),
                  plotOutput(ns("plot_dif"), height = "450px")
                )
              )
            ),

            # --- Interpretasi (muncul setelah analisis selesai) ---
            conditionalPanel(
              condition = paste0("output['", ns("dif_done"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-lightbulb"), "Interpretasi dan Rekomendasi"),
                div(class = "output-card-body", uiOutput(ns("ui_dif_interpretasi")))
              )
            ),

            # --- Ekspor Laporan PDF (mesin grid) ---
            conditionalPanel(
              condition = paste0("output['", ns("dif_done"), "']"),
              div(
                class = "output-card",
                div(class = "output-card-header",
                    tags$i(class = "fa fa-file-export"), "Ekspor Laporan (DIF)"),
                div(class = "output-card-body",
                    div(style = "display:flex; gap:10px; flex-wrap:wrap;",
                        downloadButton(ns("dl_laporan_pdf"), tagList(
                          tags$i(class = "fa-solid fa-file-pdf", style = "margin-right:5px;"),
                          "Laporan DIF (PDF)"), class = "btn btn-primary")),
                    tags$div(style = "font-size:0.78em; color:#6b7280; margin-top:6px;",
                             "Isi laporan: bagian Hasil + Skor + Wright map (jika sudah dijalankan di sesi ini) + hasil DIF + interpretasi & saran."))
              )
            ),

            # --- Navigasi (muncul setelah analisis selesai) ---
            conditionalPanel(
              condition = paste0("output['", ns("dif_done"), "']"),
              div(
                style = "text-align:center; padding:10px 0 20px;",
                layout_columns(
                  col_widths = c(6, 6),
                  fill = FALSE,
                  actionButton(ns("btn_new_dataset"),
                               label = tagList(tags$i(class = "fa fa-refresh", style = "margin-right:6px;"), "Dataset Baru"),
                               class = "btn btn-secondary"),
                  downloadButton(ns("dl_dif_xl"),
                                 tagList(tags$i(class = "fa fa-file-excel", style = "margin-right:6px;"), "Ekspor Excel"),
                                 class = "btn btn-success")
                )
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
mod_dif_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    detect_group_candidates <- function(df) {
      # Utamakan kolom kategorikal eksplisit (character/factor), agar kolom
      # respons dikotomus numerik tidak otomatis terpilih sebagai grouping.
      explicit <- names(df)[vapply(df, function(x) is.character(x) || is.factor(x), logical(1))]
      if (length(explicit) > 0L) return(explicit)
      low_cardinality <- names(df)[vapply(df, function(x) {
        n <- length(unique(stats::na.omit(x)))
        n >= 2L && n <= 10L
      }, logical(1))]
      if (length(low_cardinality) > 0L) low_cardinality else names(df)
    }
    
    # ------------------------------------------------
    # Reactive values
    # ------------------------------------------------
    rv <- reactiveValues(
      dif_data_loaded = FALSE,
      dif_done        = FALSE,
      raw_dif         = NULL,
      response_data   = NULL,
      group_vector    = NULL,
      item_names      = NULL,
      dif_results_df  = NULL,
      mod_reference   = NULL,
      mod_focal       = NULL,
      all_col_names   = NULL,
      dif_mod_all     = NULL,
      dif_groups      = NULL,
      dif_factor_names = NULL,
      dif_family      = "unidim",
      dif_anchors     = NULL,
      dif_test_items  = NULL,
      dif_item_factors = NULL,
      dif_parameter_results = NULL,
      dif_effect_sd = NULL,
      dif_converged = NULL
    )
    
    # ------------------------------------------------
    # Flags
    # ------------------------------------------------
    output$dif_data_loaded <- reactive({ rv$dif_data_loaded })
    outputOptions(output, "dif_data_loaded", suspendWhenHidden = FALSE)
    
    output$dif_done <- reactive({ rv$dif_done })
    outputOptions(output, "dif_done", suspendWhenHidden = FALSE)
    
    output$dif_mirt_done <- reactive({
      isTRUE(rv$dif_done) && identical(rv$dif_family, "mirt") &&
        length(rv$dif_factor_names) > 1L
    })
    outputOptions(output, "dif_mirt_done", suspendWhenHidden = FALSE)

    # ------------------------------------------------
    # WORKSPACE hook: simpan/muat status modul DIF
    # ------------------------------------------------
    ws_reg_save("dif", function() list(
      dif_data_loaded = rv$dif_data_loaded,
      dif_done        = rv$dif_done,
      raw_dif         = rv$raw_dif,
      response_data   = rv$response_data,
      group_vector    = rv$group_vector,
      item_names      = rv$item_names,
      dif_results_df  = rv$dif_results_df,
      all_col_names   = rv$all_col_names,
      dif_mod_all     = rv$dif_mod_all,
      dif_groups      = rv$dif_groups,
      dif_factor_names= rv$dif_factor_names,
      dif_family      = rv$dif_family,
      dif_anchors     = rv$dif_anchors,
      dif_test_items  = rv$dif_test_items,
      dif_item_factors= rv$dif_item_factors,
      dif_parameter_results = rv$dif_parameter_results,
      dif_effect_sd   = rv$dif_effect_sd,
      dif_converged   = rv$dif_converged
    ))
    ws_reg_load("dif", function(st) {
      for (nm in names(st)) rv[[nm]] <- st[[nm]]
      rv$dif_data_loaded <- isTRUE(st$dif_data_loaded)
      rv$dif_done        <- isTRUE(st$dif_done)
    })
    
    # ------------------------------------------------
    # Model IRT mengikuti model aktif (mode Data dari Analisis Utama)
    # ------------------------------------------------
    dif_locked_model <- reactive({
      mod <- shared$active_model_obj
      if (is.null(mod)) return(NULL)
      # mirt >= 1.47 menghapus generic extract(); gunakan extract.mirt()
      # bila tersedia, lalu fallback ke extract() untuk versi lama.
      itemtype_fn <- tryCatch(
        if ("extract.mirt" %in% ls(getNamespace("mirt"))) get("extract.mirt", envir = asNamespace("mirt"))
        else get("extract", envir = asNamespace("mirt")),
        error = function(e) NULL)
      if (is.null(itemtype_fn)) return(NULL)
      it <- tryCatch(unique(itemtype_fn(mod, "itemtype")), error = function(e) NULL)
      if (is.null(it) || length(it) != 1 || is.na(it)) return(NULL)
      switch(it[1],
             "1PL"    = "Rasch",
             "Rasch"  = "Rasch",
             "2PL"    = "2PL",
             "3PL"    = "3PL",
             "graded" = "graded",
             "gpcm"   = "gpcm",
             "PCM"    = "PCM",
             NULL)
    })

    # ------------------------------------------------
    # DIF multidimensi (MIRT)
    # ------------------------------------------------
    dif_family <- reactive({
      f <- input$dif_model_family
      if (length(f) != 1L || is.na(f) || !f %in% c("unidim", "mirt")) f <- "unidim"
      f
    })

    # Parser sintaks faktor sederhana: F1 = 1-5, F2 = 6,8,10, ...
    parse_dif_factors <- function(syntax, item_names) {
      if (is.null(syntax) || !is.character(syntax) || length(syntax) != 1L ||
          !nzchar(trimws(syntax))) {
        return(list(factors = character(0), item_factors = list()))
      }
      lines <- unlist(strsplit(syntax, "\n", fixed = TRUE))
      out_factors <- character(0)
      item_factors <- list()
      for (ln in lines) {
        ln <- trimws(ln)
        if (!nzchar(ln) || grepl("^#", ln) || !grepl("=", ln)) next
        f <- trimws(sub("=.*$", "", ln))
        if (toupper(f) %in% c("COV", "MEAN", "CONSTRAINT", "PRIOR", "START")) next
        rhs <- trimws(sub("^.*=", "", ln))
        toks <- unlist(strsplit(rhs, "[,;]"))
        idx <- integer(0)
        for (tok in toks) {
          tok <- trimws(tok)
          if (!nzchar(tok)) next
          if (grepl("^[0-9]+\\s*-\\s*[0-9]+$", tok)) {
            rr <- as.integer(strsplit(gsub("\\s", "", tok), "-", fixed = TRUE)[[1]])
            idx <- c(idx, seq(rr[1], rr[2]))
          } else if (grepl("^[0-9]+$", tok)) {
            idx <- c(idx, as.integer(tok))
          } else if (tok %in% item_names) {
            idx <- c(idx, match(tok, item_names))
          }
        }
        idx <- idx[idx >= 1L & idx <= length(item_names)]
        if (length(idx) > 0L) {
          out_factors <- c(out_factors, f)
          for (j in idx) {
            item_factors[[item_names[j]]] <- unique(c(item_factors[[item_names[j]]], f))
          }
        }
      }
      list(factors = unique(out_factors), item_factors = item_factors)
    }

    # Sintaks dari model aktif: CFA/bifactor memakai shared$model_syntax;
    # EFA tanpa sintaks dibentuk dari loading terbesar tiap butir.
    dif_active_syntax <- reactive({
      mod <- shared$active_model_obj
      if (is.null(mod)) return(NULL)
      nf <- get_model_nfact(mod)
      if (nf < 2L) return(NULL)
      syn <- shared$model_syntax
      if (!is.null(syn) && is.character(syn) && length(syn) == 1L &&
          nzchar(trimws(syn))) return(syn)
      cf <- tryCatch(coef(mod, IRTpars = TRUE, simplify = TRUE),
                     error = function(e) NULL)
      if (is.null(cf) || is.null(cf$items)) return(NULL)
      it <- cf$items
      a_cols <- grep("^a[0-9]+$", colnames(it), value = TRUE)
      if (length(a_cols) != nf) return(NULL)
      am <- abs(as.matrix(it[, a_cols, drop = FALSE]))
      am[!is.finite(am)] <- 0
      assign <- apply(am, 1, function(z) {
        if (!any(z > 0)) return(1L)
        which.max(z)
      })
      fnames <- tryCatch(as.character(extract.mirt(mod, "factorNames")),
                         error = function(e) paste0("F", seq_len(nf)))
      if (length(fnames) != nf || any(!nzchar(fnames))) fnames <- paste0("F", seq_len(nf))
      lines <- vapply(seq_len(nf), function(k) {
        its <- rownames(it)[assign == k]
        if (length(its) == 0L) return("")
        paste0(fnames[k], " = ", paste(its, collapse = ", "))
      }, character(1))
      paste(lines[nzchar(lines)], collapse = "\n")
    })

    dif_mirt_syntax <- reactive({
      src <- input$dif_mirt_source
      if (length(src) != 1L || is.na(src) || !src %in% c("active", "manual")) src <- "active"
      if (src == "active") return(dif_active_syntax())
      syn <- input$dif_mirt_syntax
      if (is.null(syn) || !is.character(syn) || !nzchar(trimws(syn))) return(NULL)
      syn
    })

    dif_itemtype <- reactive({
      if (dif_family() == "unidim") {
        if (identical(input$dif_model, "Rasch")) "Rasch" else input$dif_model
      } else {
        src <- input$dif_mirt_source
        if (identical(src, "active")) {
          mod <- shared$active_model_obj
          it <- tryCatch(unique(extract.mirt(mod, "itemtype")),
                         error = function(e) NULL)
          if (!is.null(it) && length(it) == 1L && !is.na(it)) {
            return(switch(it,
                          "1PL" = "Rasch",
                          "Rasch" = "Rasch",
                          it))
          }
        }
        input$dif_mirt_itemtype %||% "2PL"
      }
    })

    output$ui_dif_mirt_active <- renderUI({
      syn <- dif_active_syntax()
      if (is.null(syn) || !nzchar(trimws(syn))) {
        return(div(class = "alert alert-warning", style = "font-size:0.78em; padding:8px 10px;",
                   "Model aktif tidak memiliki sintaks faktor MIRT yang dapat dipakai. ",
                   "Pilih 'Input sintaks sendiri' atau gunakan model CFA/bifactor."))
      }
      items <- if (!is.null(rv$raw_dif) && !is.null(input$group_var)) {
        setdiff(names(rv$raw_dif), input$group_var)
      } else character(0)
      parsed <- parse_dif_factors(syn, items)
      div(style = "font-size:0.78em; color:var(--text-secondary); line-height:1.5; margin-bottom:6px;",
          div(tags$strong("Model aktif: "), shared$active_model_name %||% "-"),
          div(tags$strong("Faktor: "), paste(parsed$factors, collapse = ", ")),
          tags$pre(style = "font-size:0.92em; white-space:pre-wrap; margin:6px 0 0; padding:6px 8px; background:var(--bg-section); border-radius:4px;",
                   syn))
    })

    output$ui_dif_method <- renderUI({
      cur <- input$dif_method
      if (length(cur) != 1L || is.na(cur) || !cur %in% c("LRT", "Wald")) cur <- "LRT"
      if (dif_family() == "mirt") {
        # Wald MIRT membutuhkan matriks informasi yang berat/tidak stabil
        # pada QMCEM; gunakan LRT untuk DIF multidimensi.
        cur <- "LRT"
        return(selectInput(
          ns("dif_method"),
          label = "Metode Analisis DIF",
          choices = c("Likelihood Ratio Test (LRT)" = "LRT"),
          selected = cur,
          width = "100%"
        ))
      }
      selectInput(
        ns("dif_method"),
        label = "Metode Analisis DIF",
        choices = c(
          "Likelihood Ratio Test (LRT)" = "LRT",
          "Wald Test" = "Wald"
        ),
        selected = cur,
        width = "100%"
      )
    })

    output$ui_dif_plot_dim <- renderUI({
      req(rv$dif_done, identical(rv$dif_family, "mirt"))
      fn <- rv$dif_factor_names
      req(length(fn) > 1L)
      cur <- suppressWarnings(as.integer(input$dif_plot_dim))
      if (length(cur) != 1L || is.na(cur) || cur < 1L || cur > length(fn)) {
        # default: dimensi dominan butir terpilih
        cf <- tryCatch(coef(rv$dif_mod_all, IRTpars = TRUE, simplify = TRUE),
                       error = function(e) NULL)
        ref_items <- tryCatch(cf[[as.character(rv$dif_groups[1])]]$items,
                              error = function(e) NULL)
        idx <- match(input$dif_plot_item, rv$item_names)
        cur <- 1L
        if (!is.null(ref_items) && length(idx) == 1L && !is.na(idx)) {
          a_cols <- paste0("a", seq_len(length(fn)))
          av <- abs(as.numeric(ref_items[idx, a_cols]))
          av[!is.finite(av)] <- 0
          if (any(av > 0)) cur <- which.max(av)
        }
      }
      selectInput(ns("dif_plot_dim"), label = "Dimensi Plot",
                  choices = stats::setNames(seq_len(length(fn)), fn),
                  selected = cur, width = "100%")
    })

    output$ui_dif_anchor_note <- renderUI({
      req(rv$dif_data_loaded)
      if (is.null(input$group_var) || !nzchar(input$group_var)) return(NULL)
      items <- setdiff(names(rv$raw_dif), input$group_var)
      if (length(items) == 0L) return(NULL)
      anchors <- intersect(input$dif_anchor, items)
      if (length(anchors) == 0L) {
        return(div(style = "font-size:0.75em; color:var(--danger); line-height:1.45;",
                   "Pilih minimal satu anchor item. Anchor tidak diuji dan dikonstrain sama antar kelompok."))
      }
      txt <- paste0(length(anchors), " anchor; ", length(setdiff(items, anchors)), " item diuji.")
      if (dif_family() == "mirt") {
        syn <- dif_mirt_syntax()
        parsed <- parse_dif_factors(syn, items)
        missing <- character(0)
        for (f in parsed$factors) {
          its <- names(parsed$item_factors)[vapply(parsed$item_factors,
                                                   function(z) f %in% z, logical(1))]
          if (!any(anchors %in% its)) missing <- c(missing, f)
        }
        if (length(missing) > 0L) {
          return(div(style = "font-size:0.75em; color:var(--warning); line-height:1.45;",
                     txt, " Faktor tanpa anchor: ", paste(missing, collapse = ", "),
                     ". Untuk DIF MIRT, pilih minimal satu anchor per faktor."))
        }
      }
      div(style = "font-size:0.75em; color:var(--text-muted); line-height:1.45;", txt)
    })

    observe({
      req(rv$dif_data_loaded, input$group_var)
      items <- setdiff(names(rv$raw_dif), input$group_var)
      if (length(items) == 0L) return()
      default_anchor <- character(0)
      if (dif_family() == "mirt") {
        parsed <- parse_dif_factors(dif_mirt_syntax(), items)
        if (length(parsed$factors) > 0L) {
          for (f in parsed$factors) {
            its <- names(parsed$item_factors)[vapply(parsed$item_factors,
                                                     function(z) f %in% z, logical(1))]
            if (length(its) > 0L) default_anchor <- c(default_anchor, its[1])
          }
        }
      }
      if (length(default_anchor) == 0L) {
        default_anchor <- head(items, min(3L, length(items)))
      }
      current <- isolate(input$dif_anchor)
      current <- intersect(current, items)
      if (length(current) == 0L) current <- unique(default_anchor)
      updateSelectizeInput(session, "dif_anchor", choices = items,
                           selected = current, server = TRUE)
    })

    observeEvent(list(rv$dif_data_loaded, input$dif_source_mode,
                      dif_family(), dif_locked_model()), {
      lock_now <- rv$dif_data_loaded &&
        identical(input$dif_source_mode, "main_data") &&
        identical(dif_family(), "unidim") &&
        !is.null(dif_locked_model())
      if (lock_now) {
        updateSelectInput(session, "dif_model", selected = dif_locked_model())
        shinyjs::disable("dif_model")
      } else {
        shinyjs::enable("dif_model")
      }
    })

    output$ui_dif_model_lock <- renderUI({
      lock_now <- rv$dif_data_loaded &&
        identical(input$dif_source_mode, "main_data") &&
        identical(dif_family(), "unidim") &&
        !is.null(dif_locked_model())
      if (!lock_now) return(NULL)
      div(
        style = "font-size:0.72em; color:var(--text-muted); font-style:italic; margin-top:-4px; margin-bottom:8px;",
        tags$i(class = "fa-solid fa-lock", style = "margin-right:4px;"),
        "Mengikuti model aktif: ",
        shared$active_model_name %||% "-",
        " (", dif_locked_model(), ")",
        " dari Evaluasi Model."
      )
    })

    # ------------------------------------------------
    # Status data utama
    # ------------------------------------------------
    output$ui_main_data_status <- renderUI({
      has_group <- !is.null(shared$group_var) && nzchar(shared$group_var)
      if (is.null(shared$raw_data)) {
        tagList(
          div(style = "color: #e74c3c; font-size: 0.9em;",
              tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right: 5px;"),
              "Belum ada data di analisis utama. Silakan unggah dataset di tab 'Input Data' terlebih dahulu, atau gunakan opsi 'Unggah File Baru'."),
          div(style = "margin-top:6px; color:var(--warning); font-size:0.85em;",
              tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right: 5px;"),
              "Kamu belum memilih kelompok DIF pada halaman INPUT.")
        )
      } else {
        tagList(
          div(style = "color: #27ae60; font-size: 0.9em;",
              tags$i(class = "fa-solid fa-circle-check", style = "margin-right: 5px;"),
              paste0("Dataset utama tersedia: '", if (!is.null(shared$filename)) shared$filename else "Data Utama",
                     "' (", nrow(shared$raw_data), " responden, ", ncol(shared$raw_data), " kolom).")),
          if (!has_group) {
            div(style = "margin-top:6px; color:var(--warning); font-size:0.85em; font-weight:600;",
                tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right: 5px;"),
                "Kamu belum memilih kelompok DIF pada halaman INPUT.")
          }
        )
      }
    })

    # ------------------------------------------------
    # Catatan main-page: kelompok DIF belum dipilih (halaman INPUT)
    # ------------------------------------------------
    output$ui_group_missing_note <- renderUI({
      req(rv$dif_data_loaded)
      if (!identical(input$dif_source_mode, "main_data")) return(NULL)
      if (!is.null(shared$group_var) && nzchar(shared$group_var)) return(NULL)
      div(
        class = "alert alert-warning",
        style = "margin-bottom:14px; font-size:0.9em;",
        tags$strong(tags$i(class = "fa-solid fa-triangle-exclamation", style = "margin-right: 6px;"), "Perhatian: "),
        "Kamu belum memilih kelompok DIF pada halaman ", tags$strong("INPUT"), ". ",
        "Silakan pilih kolom kelompok di halaman Input Data (sidebar ", tags$strong("'Kolom Analisis'"),
        ", bagian ", tags$strong("'Kolom Kelompok (opsional, untuk DIF)'"), "), atau pilih ",
        tags$strong("Variabel Pengelompokan"), " langsung di panel kiri."
      )
    })

    # Muat dari Data Utama
    observeEvent(input$btn_load_main_dif, {
      if (is.null(shared$raw_data)) {
        showNotification("Data utama belum tersedia. Unggah file di tab Input Data.", type = "error", duration = 4)
        return()
      }
      tryCatch({
        df <- as.data.frame(shared$raw_data)
        rv$raw_dif <- df
        rv$all_col_names <- names(df)
        
        # Deteksi kolom grouping: prioritaskan kategorikal eksplisit.
        potential_groups <- detect_group_candidates(df)
        
        updateSelectInput(session, "group_var", choices = potential_groups)
        rv$dif_data_loaded <- TRUE
        rv$dif_done <- FALSE
        if (!is.null(shared$active_model_obj) &&
            get_model_nfact(shared$active_model_obj) >= 2L) {
          updateRadioButtons(session, "dif_model_family", selected = "mirt")
          updateRadioButtons(session, "dif_mirt_source", selected = "active")
        }
        showNotification("Data dari analisis utama berhasil dimuat ke modul DIF!", type = "message", duration = 3)
      }, error = function(e) {
        showNotification(paste0("Error: ", e$message), type = "error", duration = 5)
      })
    })

    # ------------------------------------------------
    # Load dataset DIF (File Baru)
    # ------------------------------------------------
    observeEvent(input$btn_load_dif, {
      req(input$file_dif)
      
      tryCatch({
        df <- as.data.frame(readxl::read_excel(input$file_dif$datapath))
        rv$raw_dif <- df
        rv$all_col_names <- names(df)
        
        # Prioritaskan kolom kategorikal eksplisit agar item 0/1 tidak terpilih duluan.
        potential_groups <- detect_group_candidates(df)
        
        updateSelectInput(session, "group_var", choices = potential_groups)
        
        rv$dif_data_loaded <- TRUE
        rv$dif_done <- FALSE
        
        showNotification("Dataset DIF berhasil dimuat!", type = "message", duration = 3)
        
      }, error = function(e) {
        showNotification(paste0("Error: ", e$message), type = "error", duration = 5)
      })
    })
    
    # ------------------------------------------------
    # Reset
    # ------------------------------------------------
    observeEvent(input$btn_reset_dif, {
      rv$dif_data_loaded <- FALSE; rv$dif_done <- FALSE
      rv$raw_dif <- NULL; rv$response_data <- NULL; rv$group_vector <- NULL
      rv$item_names <- NULL; rv$dif_results_df <- NULL
      shinyjs::reset("file_dif")
      showNotification("Dataset DIF direset.", type = "warning", duration = 3)
    })
    
    # Reset untuk "New Dataset": kembali ke beranda dengan konfirmasi,
    # karena semua state sesi (termasuk data kalibrasi) dibersihkan.
    observeEvent(input$btn_new_dataset, {
      showModal(modalDialog(
        title = tags$span(tags$i(class = "fa fa-refresh", style = "margin-right:6px;"), "Muat Dataset Baru"),
        size = "s", easyClose = TRUE,
        footer = tagList(
          modalButton("Batal"),
          actionButton(ns("btn_new_dataset_confirm"), "Lanjutkan",
                       class = "btn btn-danger")
        ),
        tags$p("Analisis DIF akan dihentikan dan seluruh data akan dikembalikan ke halaman beranda (sesi baru)."),
        tags$p("Gunakan panel kiri ", tags$strong("Sumber Dataset DIF"),
               " bila hanya ingin berganti berkas respons DIF tanpa menghapus model aktif.")
      ))
    })
    observeEvent(input$btn_new_dataset_confirm, {
      removeModal()
      showNotification("Sesi dimuat ulang; semua data dan hasil direset.", type = "message", duration = 3)
      shinyjs::runjs("window.location.reload();")
    })
    
    # ------------------------------------------------
    # Ringkasan dataset DIF (compact, untuk sidebar)
    # ------------------------------------------------
    output$ui_dif_summary <- renderUI({
      req(rv$dif_data_loaded)
      df <- rv$raw_dif
      div(
        style = "margin-top:12px; padding:10px 12px; background:var(--bg-section); border-radius:var(--radius); border:1px solid var(--border-accent);",
        div(
          style = "font-size:0.78em; font-weight:700; color:var(--text-label); margin-bottom:6px;",
          tags$i(class = "fa fa-clipboard-list", style = "margin-right:5px;"),
          "DATASET DIMUAT"
        ),
        div(
          style = "font-size:0.8em; color:var(--text-primary); line-height:1.7;",
          div("Responden: ", nrow(df)),
          div("Kolom: ", ncol(df)),
          div("Missing: ", sum(is.na(df)))
        )
      )
    })
    
    # ------------------------------------------------
    # Info komposisi kelompok (compact, untuk sidebar)
    # ------------------------------------------------
    output$ui_group_info <- renderUI({
      req(rv$dif_data_loaded, input$group_var)
      df <- rv$raw_dif
      grp <- df[[input$group_var]]
      grp_table <- table(grp)
      
      if (length(grp_table) > 5) {
        return(div(
          class = "alert alert-danger",
          style = "margin-top:10px; font-size:0.8em;",
          tags$i(class = "fa fa-exclamation-triangle", style = "margin-right:5px;"),
          "Terlalu banyak kelompok. Pilih variabel dengan 2-4 kelompok."
        ))
      }
      
      div(
        style = "margin-top:10px; padding:10px 12px; background:var(--bg-section); border-radius:var(--radius); border:1px solid var(--border-light);",
        div(
          style = "font-size:0.78em; font-weight:700; color:var(--text-label); margin-bottom:6px;",
          tags$i(class = "fa fa-users", style = "margin-right:5px;"),
          "JUMLAH KELOMPOK: ",
          as.character(length(grp_table))
        ),
        do.call(tagList, lapply(names(grp_table), function(g) {
          div(
            style = "display:flex; justify-content:space-between; font-size:0.8em; color:var(--text-primary); line-height:1.8;",
            tags$span(g),
            tags$span(as.numeric(grp_table[g]), style = "font-weight:700;")
          )
        }))
      )
    })
    
    # ------------------------------------------------
    # JALANKAN ANALISIS DIF
    # ------------------------------------------------
    observeEvent(input$btn_run_dif, {
      req(rv$raw_dif, input$group_var)

      # Hasil lama tidak relevan saat analisis dijalankan ulang.
      rv$dif_done <- FALSE
      rv$dif_results_df <- NULL

      withProgress(message = "Menjalankan analisis DIF...", value = 0.1, {
        
        tryCatch({
          df <- rv$raw_dif
          group_col <- input$group_var
          
          # Cek jumlah grup, mirt::multipleGroup lebih optimal jika 2 grup utama
          group_vector <- as.character(df[[group_col]])
          valid_group <- !is.na(group_vector) & nzchar(trimws(group_vector))
          if (any(!valid_group)) {
            df <- df[valid_group, , drop = FALSE]
            group_vector <- group_vector[valid_group]
          }
          if (length(unique(group_vector)) < 2) stop("Variabel pengelompokan harus memiliki minimal 2 kelompok berbeda.")
          
          response_data <- df[, setdiff(names(df), group_col), drop = FALSE]
          response_data <- as.data.frame(lapply(response_data, function(x) as.numeric(as.character(x))))
          items <- names(response_data)
          
          rv$response_data <- response_data
          rv$group_vector <- group_vector
          rv$item_names <- items
          
          anchors <- intersect(input$dif_anchor, items)
          if (length(anchors) == 0L) stop("Pilih minimal satu anchor item. Anchor tidak diuji dan dikonstrain sama antar kelompok.")
          test_items <- setdiff(items, anchors)
          if (length(test_items) == 0L) stop("Tidak ada item yang diuji. Kurangi jumlah anchor item.")
          
          family <- dif_family()
          groups <- unique(group_vector)
          is_wald <- identical(input$dif_method, "Wald")
          if (family == "mirt" && is_wald) {
            stop("DIF MIRT menggunakan LRT. Wald belum dipakai untuk model multidimensi karena membutuhkan matriks informasi yang berat/tidak stabil pada QMCEM.")
          }
          itemtype <- dif_itemtype()
          
          parsed <- list(factors = character(0), item_factors = list())
          if (family == "mirt") {
            syn <- dif_mirt_syntax()
            if (is.null(syn) || !nzchar(trimws(syn))) {
              stop("Sintaks faktor MIRT kosong. Pilih 'Ambil dari model aktif' atau isi sintaks manual.")
            }
            parsed <- parse_dif_factors(syn, items)
            if (length(parsed$factors) < 2L) stop("Sintaks faktor MIRT harus memuat minimal dua faktor.")
            # Identifikasi MIRT: setiap faktor perlu minimal satu anchor.
            for (f in parsed$factors) {
              its <- names(parsed$item_factors)[vapply(parsed$item_factors,
                                                       function(z) f %in% z, logical(1))]
              if (!any(anchors %in% its)) {
                stop(paste0("Faktor ", f, " belum memiliki anchor. Pilih minimal satu anchor untuk tiap faktor."))
              }
            }
            model_spec <- tryCatch(
              mirt.model(syn),
              error = function(e) stop(paste0("Sintaks model MIRT tidak valid: ", e$message))
            )
          } else {
            model_spec <- 1
          }
          
          incProgress(0.25, detail = "Fitting multipleGroup dengan anchor...")
          
          mod_all <- multipleGroup(
            response_data, model_spec,
            group = as.factor(group_vector),
            itemtype = itemtype,
            invariance = c("free_means", "free_var", anchors),
            SE = is_wald,
            method = if (family == "mirt" && length(parsed$factors) > 3L) "QMCEM" else "EM",
            technical = list(NCYCLES = 500),
            verbose = FALSE
          )
          conv_ok <- tryCatch(isTRUE(mod_all@OptimInfo$converged), error = function(e) NA)
          
          incProgress(0.25, detail = "Menguji DIF per butir...")
          
          sv <- mod2values(mod_all)
          est_pars <- unique(sv$name[sv$est == TRUE & sv$item != "GroupPars"])
          est_pars <- est_pars[!grepl("^(MEAN|COV)_", est_pars)]
          
          # SD theta sampel gabungan sebagai skala referensi effect size.
          theta_samp <- tryCatch(as.data.frame(fscores(mod_all, method = "EAP",
                                                       QMC = get_model_nfact(mod_all) > 3)),
                                 error = function(e) NULL)
          theta_sd_pool <- tryCatch({
            th_cols <- grep("^F[0-9]+$|^Theta", names(theta_samp), value = TRUE)
            v <- unlist(theta_samp[, th_cols, drop = FALSE], use.names = FALSE)
            stats::sd(v[is.finite(v)])
          }, error = function(e) NA_real_)
          
          add_batch <- function(which_par, items_test, label) {
            res <- DIF(mod_all, which.par = which_par, scheme = "add",
                       items2test = items_test, Wald = is_wald, p.adjust = "none")
            d <- as.data.frame(res)
            if (is.null(d) || nrow(d) == 0L) return(NULL)
            item <- rownames(d)
            if (is.null(item) || length(item) != nrow(d) || any(!nzchar(item))) {
              item <- items_test[seq_len(nrow(d))]
            }
            p <- if ("p" %in% names(d)) as.numeric(d$p) else
              if ("adj_p" %in% names(d)) as.numeric(d$adj_p) else rep(NA_real_, nrow(d))
            stat <- if ("X2" %in% names(d)) as.numeric(d$X2) else
              if ("W" %in% names(d)) as.numeric(d$W) else rep(NA_real_, nrow(d))
            data.frame(Item = item, Parameter = label, Statistic = stat,
                       p_value = p, stringsAsFactors = FALSE)
          }
          
          batches <- list()
          if (family == "unidim") {
            pars <- intersect(est_pars, c("a1", "d", "g", paste0("d", 1:20)))
            if (length(pars) == 0L) stop("Tidak ada parameter yang dapat diuji DIF.")
            b <- add_batch(pars, test_items, paste(pars, collapse = "+"))
            if (!is.null(b)) batches[[length(batches) + 1L]] <- b
          } else {
            # Uniform DIF: intercept/threshold/guessing
            uni_pars <- intersect(est_pars, c("d", "g", paste0("d", 1:20)))
            if (length(uni_pars) > 0L) {
              b <- add_batch(uni_pars, test_items, paste(uni_pars, collapse = "+"))
              if (!is.null(b)) batches[[length(batches) + 1L]] <- b
            }
            # Nonuniform DIF: slope per faktor, hanya butir yang memuat faktor itu.
            # Opsional karena refit per faktor bisa berat pada model 4D+.
            if (isTRUE(input$dif_mirt_nonuniform)) {
              for (k in seq_along(parsed$factors)) {
                ak <- paste0("a", k)
                if (!ak %in% est_pars) next
                its <- names(parsed$item_factors)[vapply(parsed$item_factors,
                                                         function(z) parsed$factors[k] %in% z, logical(1))]
                its <- intersect(its, test_items)
                if (length(its) == 0L) next
                incProgress(0.1, detail = paste0("Uji slope ", ak, "..."))
                b <- add_batch(ak, its, ak)
                if (!is.null(b)) batches[[length(batches) + 1L]] <- b
              }
            }
          }
          
          if (length(batches) == 0L) stop("Tidak ada batch DIF yang berhasil dihitung.")
          long_df <- do.call(rbind, batches)
          # MIRT may produce several slope tests for one item. Control
          # multiplicity within item first, then control FDR across items.
          long_df$adj_p <- NA_real_
          items_order <- unique(c(test_items, long_df$Item))
          summary_df <- do.call(rbind, lapply(items_order, function(it) {
            sub <- long_df[long_df$Item == it & !is.na(long_df$p_value), , drop = FALSE]
            if (nrow(sub) == 0L) {
              return(data.frame(Item = it, Parameter = NA_character_,
                                Statistic = NA_real_, p_value = NA_real_,
                                adj_p = NA_real_, stringsAsFactors = FALSE))
            }
            p_holm <- stats::p.adjust(sub$p_value, method = "holm")
            long_df$adj_p[long_df$Item == it & !is.na(long_df$p_value)] <<- p_holm
            j <- which.min(p_holm)
            data.frame(Item = it, Parameter = sub$Parameter[j],
                       Statistic = round(sub$Statistic[j], 3),
                       p_value = round(p_holm[j], 4),
                       adj_p = NA_real_, stringsAsFactors = FALSE)
          }))
          summary_df$adj_p <- round(
            stats::p.adjust(summary_df$p_value, method = "fdr"), 4
          )
          summary_df$Status <- ifelse(
            is.na(summary_df$adj_p),
            "\U000026A0 Tidak dapat diuji",
            ifelse(summary_df$adj_p < input$dif_alpha,
                   "\U000026A0 DIF", "\U00002705 Tidak DIF")
          )
          summary_df$EffectSize <- theta_sd_pool
          summary_df$EffectSize <- theta_sd_pool
          summary_df <- summary_df[match(test_items, summary_df$Item), , drop = FALSE]
          summary_df <- summary_df[!is.na(summary_df$Item), , drop = FALSE]
          rownames(summary_df) <- NULL
          # Selisih kesulitan antar kelompok (Δb) sebagai magnitudo praktis per butir
          summary_df$Delta_b <- NA_real_
          if (!identical(family, "mirt")) tryCatch({
            cf_all <- coef(mod_all, IRTpars = TRUE, simplify = TRUE)
            gnames <- names(cf_all)
            if (length(gnames) >= 2L && !is.null(cf_all[[1]]$items)) {
              gen_b <- function(m_items) {
                ep_g <- extract_params_matrix(m_items)
                if (is.null(ep_g)) rep(NA_real_, nrow(m_items)) else ep_g$b
              }
              b_ref <- gen_b(cf_all[[gnames[1]]]$items)
              b_foc <- gen_b(cf_all[[gnames[2]]]$items)
              names(b_ref) <- rownames(cf_all[[gnames[1]]]$items)
              names(b_foc) <- rownames(cf_all[[gnames[2]]]$items)
              db <- b_foc - b_ref
              db[!is.finite(db)] <- NA_real_
              if (!is.null(names(db))) {
                summary_df$Delta_b <- round(as.numeric(db[summary_df$Item]), 3)
              } else if (length(db) >= nrow(summary_df)) {
                summary_df$Delta_b <- round(as.numeric(db[seq_len(nrow(summary_df))]), 3)
              }
            }
          }, error = function(e) NULL)
          
          rv$dif_results_df <- summary_df
          rv$dif_parameter_results <- long_df
          rv$dif_effect_sd <- theta_sd_pool
          rv$dif_converged <- conv_ok
          rv$dif_mod_all <- mod_all
          rv$dif_groups <- groups
          rv$dif_factor_names <- if (family == "mirt") parsed$factors else NULL
          rv$dif_family <- family
          rv$dif_nonuniform <- isTRUE(input$dif_mirt_nonuniform)
          rv$dif_anchors <- anchors
          rv$dif_test_items <- test_items
          rv$dif_item_factors <- if (family == "mirt") parsed$item_factors else NULL
          rv$dif_done <- TRUE
          
          updateSelectInput(session, "dif_plot_item",
                            choices = rv$item_names,
                            selected = test_items[1])
          shared$dif_results <- summary_df
          shared$dif_meta <- list(
            method     = input$dif_method %||% "-",
            family     = family,
            groups     = groups,
            anchors    = anchors,
            test_items = test_items,
            alpha      = suppressWarnings(as.numeric(input$dif_alpha %||% NA)),
            n_tested   = nrow(summary_df),
            converged  = conv_ok,
            nonuniform = isTRUE(input$dif_mirt_nonuniform),
            factors    = rv$dif_factor_names
          )
          tryCatch({
            ws_autosave(shared, "dif")
            shared$sesi_autosave_tick <- Sys.time()
          }, error = function(e) NULL)
          
          incProgress(0.1)
          showNotification(
            paste0("Analisis DIF selesai: ", nrow(summary_df), " butir diuji; ",
                   length(anchors), " anchor; metode ", input$dif_method,
                   if (!isTRUE(conv_ok)) "; model belum konvergen penuh" else "", "."),
            type = if (isTRUE(conv_ok)) "message" else "warning", duration = 6)
        }, error = function(e) {
          showNotification(paste0("Error Analisis DIF: ", e$message), type = "error", duration = 8)
        })
      })
    })
    
    # ------------------------------------------------
    # Sitasi ringkas untuk modal teori halaman DIF (pola SEMCompass:
    # sitasi sebaris di dalam teks; daftar referensi lengkap di halaman Referensi)
    # ------------------------------------------------
    theory_citation <- function(text) tags$span(style = "font-size:0.88em; color:var(--text-muted); font-style:italic;", paste0(" (", text, ")"))

    # ------------------------------------------------
    # Bantuan: Sumber Dataset DIF
    # ------------------------------------------------
    observeEvent(input$help_dif_sumber, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Sumber Dataset DIF"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p("Bagian ini menentukan sumber dataset yang digunakan untuk analisis DIF. ",
               "Dataset DIF harus memuat: ", tags$strong("kolom respons butir"), " dan ",
               tags$strong("kolom variabel pengelompokan"), " (misalnya jenis kelamin, wilayah, sekolah)", theory_citation("Holland & Wainer, 1993; Chalmers, 2012"), "."),

        tags$h6(tags$strong("1. Gunakan Data dari Analisis Utama")),
        tags$ul(
          tags$li("Menggunakan dataset yang sudah diunggah pada halaman ", tags$strong("Input Data"), "."),
          tags$li("Cocok bila data yang dianalisis DIF sama dengan data kalibrasi utama \u2014 tidak perlu mengunggah ulang."),
          tags$li("Klik ", tags$strong("Muat Data Utama"), " untuk memuat dataset ke modul DIF.")
        ),

        tags$h6(tags$strong("2. Unggah File Baru (.xlsx)")),
        tags$ul(
          tags$li("Untuk analisis DIF ", tags$strong("mandiri (standalone)"), " tanpa ketergantungan pada analisis utama."),
          tags$li("Format berkas: kolom respons butir + 1 kolom variabel pengelompokan (kategorikal)."),
          tags$li("Klik ", tags$strong("Muat File"), " untuk memuat; ", tags$strong("Reset"), " untuk mengosongkan.")
        ),

        tags$div(class = "alert alert-info", style = "margin-top:8px; margin-bottom:0;",
                 tags$strong("Catatan: "), "Setelah dataset dimuat, ringkasannya (responden, kolom, missing) tampil di sidebar dan bagian konfigurasi analisis terbuka.")
      ))
    })

    # ------------------------------------------------
    # Bantuan: Konfigurasi Analisis DIF
    # ------------------------------------------------
    observeEvent(input$help_dif_config, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-compass"), " Konfigurasi Analisis DIF"),
        size = "l", easyClose = TRUE, footer = modalButton("Tutup"),

        tags$p("Bagian ini menentukan bagaimana uji DIF dijalankan: variabel pengelompokan, model IRT, metode uji, dan taraf signifikansi", theory_citation("Holland & Wainer, 1993; Chalmers, 2012"), "."),

        tags$h6(tags$strong("Variabel Pengelompokan")),
        tags$ul(
          tags$li("Kolom yang membedakan kelompok responden (2-4 kelompok ideal; maksimum yang didukung plot adalah perbandingan 2 kelompok pertama)."),
          tags$li("Kelompok pertama otomatis menjadi ", tags$strong("kelompok referensi"), ", kelompok kedua menjadi ", tags$strong("kelompok fokal"), ".")
        ),

        tags$h6(tags$strong("Model IRT")),
        tags$ul(
          tags$li(tags$strong("Unidimensional"), " \u2014 Rasch/1PL, 2PL, 3PL, GRM, GPCM, atau PCM."),
          tags$li(tags$strong("Multidimensional (MIRT)"), " \u2014 model faktor sesuai sintaks. Sintaks dapat diambil dari model aktif (CFA/bifactor) atau diinput sendiri."),
          tags$li("Untuk EFA tanpa cross-loading, sintaks faktor dibentuk dari loading terbesar tiap butir; struktur ini diperlakukan seperti model sederhana.")
        ),

        tags$h6(tags$strong("Anchor Item")),
        tags$ul(
          tags$li("Anchor dipilih manual. Anchor tidak diuji dan parameternya dikonstrain sama antar kelompok."),
          tags$li("Item non-anchor diuji satu per satu dengan menambahkan constraint DIF; p-value kemudian dikoreksi FDR."),
          tags$li("Untuk MIRT, pilih minimal satu anchor per faktor agar model teridentifikasi. Disarankan 2\u20133 anchor per faktor.")
        ),

        tags$h6(tags$strong("Metode Analisis DIF")),
        tags$ul(
          tags$li(tags$strong("Likelihood Ratio Test (LRT)"), " \u2014 membandingkan model dengan dan tanpa constraint DIF per butir. Sangat disarankan dan dipakai untuk DIF MIRT."),
          tags$li(tags$strong("Wald Test"), " \u2014 menguji signifikansi perbedaan parameter antar kelompok secara serentak. Tersedia untuk model unidimensi; DIF MIRT memakai LRT.")
        ),

        tags$h6(tags$strong("Taraf Signifikansi (alpha)")),
        tags$ul(
          tags$li("Default ", tags$code("0.05"), ". Butir dengan p-value < alpha ditandai sebagai terindikasi DIF."),
          tags$li("P-value dikoreksi multiple testing dengan metode ", tags$strong("FDR (Benjamini-Hochberg)"), ".")
        ),

        tags$p(style = "font-size:0.85em; color:var(--text-muted); margin-top:10px; margin-bottom:0;",
               tags$strong("Implementasi: "), "mirt::multipleGroup() dengan anchor manual + mirt::DIF(scheme = 'add', p.adjust = 'none' lalu FDR). ",
               "Untuk MIRT, slope diuji per faktor dan intercept/threshold diuji bersama; p-value digabung per butir.", theory_citation("Chalmers, 2012"), ".")
      ))
    })

    # ------------------------------------------------
    # BLOK 4: Tabel DIF
    # ------------------------------------------------
    output$tbl_dif <- renderDT({
      req(rv$dif_results_df)
      keep_cols <- intersect(c("Item", "Parameter", "Statistic", "p_value", "adj_p", "Status"),
                             names(rv$dif_results_df))
      if (length(keep_cols) == 0) keep_cols <- names(rv$dif_results_df)
      df_out <- rv$dif_results_df[, keep_cols, drop = FALSE]
      tbl <- datatable(
        df_out,
        options = list(pageLength = 15, scrollX = TRUE, dom = "frtip",
                       language = list(search = "Cari Butir:", info = "Menampilkan _START_ - _END_ dari _TOTAL_ butir")),
        rownames = FALSE, class = "display compact stripe hover", style = "bootstrap5", filter = "top"
      )
      if ("Status" %in% names(df_out)) {
        tbl <- tbl %>%
          formatStyle("Status",
                      backgroundColor = styleEqual(
                        c("\U00002705 Tidak DIF", "\U000026A0 DIF", "\U000026A0 Tidak dapat diuji"),
                        c("#d4edda", "#f8d7da", "#fff3cd")
                      ),
                      fontWeight = "bold")
      }
      tbl
    })
    
    output$dl_dif <- downloadHandler(
      filename = function() paste0("IRTcompass_DIF_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$dif_results_df)
        writexl::write_xlsx(rv$dif_results_df, file)
      }
    )
    
    # ------------------------------------------------
    # BLOK 5: Ringkasan
    # ------------------------------------------------
    output$ui_dif_summary_result <- renderUI({
      req(rv$dif_results_df)
      df <- rv$dif_results_df
      n_total <- nrow(df)
      n_dif <- sum(df$Status == "\U000026A0 DIF", na.rm = TRUE)
      n_not_tested <- sum(df$Status == "\U000026A0 Tidak dapat diuji", na.rm = TRUE)
      n_no_dif <- n_total - n_dif - n_not_tested
      dif_items <- df$Item[df$Status == "\U000026A0 DIF"]
      
      tagList(
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          div(class = "value-box", div(class = "value", n_total), div(class = "label", "Jumlah Butir")),
          div(class = "value-box", div(class = "value", style = "color: #18BC9C;", n_no_dif), div(class = "label", "Butir Tanpa DIF")),
          div(class = "value-box", div(class = "value", style = "color: #E74C3C;", n_dif), div(class = "label", "Butir Dengan DIF")),
          div(class = "value-box", div(class = "value", style = "color: #b7791f;", n_not_tested), div(class = "label", "Tidak Dapat Diuji"))
        ),
        tags$br(),
        if (n_dif > 0) {
          div(class = "alert alert-warning",
              tags$strong(tags$i(class = "fa fa-exclamation-triangle", style = "margin-right: 8px;"), "Butir yang Terindikasi DIF"),
              tags$br(), tags$br(), paste(dif_items, collapse = ", "))
        } else if (n_not_tested > 0) {
          div(class = "alert alert-warning",
              tags$i(class = "fa fa-exclamation-triangle", style = "margin-right: 8px;"),
              tags$strong("Sebagian butir tidak dapat diuji."),
              " Periksa output parameter/uji untuk butir tersebut sebelum menarik kesimpulan.")
        } else {
          div(class = "alert alert-success",
              tags$i(class = "fa fa-check-circle", style = "margin-right: 8px;"),
              tags$strong("Tidak ditemukan butir yang terindikasi DIF."), " Seluruh butir bersifat adil terhadap kelompok yang diuji.")
        }
      )
    })
    
    # ------------------------------------------------
    # BLOK 6: Visualisasi DIF
    # ------------------------------------------------
    observeEvent(input$dif_prev, {
      items_nav <- rv$dif_test_items %||% rv$item_names
      req(items_nav)
      current <- which(items_nav == input$dif_plot_item)
      if (length(current) == 1 && current > 1) updateSelectInput(session, "dif_plot_item", selected = items_nav[current - 1])
    })
    
    observeEvent(input$dif_next, {
      items_nav <- rv$dif_test_items %||% rv$item_names
      req(items_nav)
      current <- which(items_nav == input$dif_plot_item)
      if (length(current) == 1 && current < length(items_nav)) updateSelectInput(session, "dif_plot_item", selected = items_nav[current + 1])
    })
    
    build_dif_plot_data <- function(item_name, plot_dim = NULL) {
      req(rv$dif_mod_all, item_name)
      item_idx <- match(item_name, rv$item_names)
      if (is.na(item_idx)) return(NULL)
      groups <- rv$dif_groups %||% unique(rv$group_vector)
      if (length(groups) < 2L) return(NULL)
      ref_group <- as.character(groups[1])
      focal_group <- as.character(groups[2])
      ref_item <- tryCatch(extract.item(rv$dif_mod_all, item_idx, group = ref_group),
                           error = function(e) NULL)
      foc_item <- tryCatch(extract.item(rv$dif_mod_all, item_idx, group = focal_group),
                           error = function(e) NULL)
      if (is.null(ref_item) || is.null(foc_item)) return(NULL)

      theta_grid <- seq(-4, 4, by = 0.05)
      nf <- if (identical(rv$dif_family, "mirt")) length(rv$dif_factor_names) else 1L
      if (nf <= 1L) {
        theta_mat <- matrix(theta_grid, ncol = 1)
        xlab <- "theta"
        subtitle <- NULL
      } else {
        cf <- tryCatch(coef(rv$dif_mod_all, IRTpars = TRUE, simplify = TRUE),
                       error = function(e) NULL)
        ref_items <- tryCatch(cf[[ref_group]]$items, error = function(e) NULL)
        if (is.null(ref_items)) return(NULL)
        a_cols <- paste0("a", seq_len(nf))
        av <- abs(as.numeric(ref_items[item_idx, a_cols]))
        av[!is.finite(av)] <- 0
        dim_plot <- suppressWarnings(as.integer(plot_dim))
        if (length(dim_plot) != 1L || is.na(dim_plot) ||
            dim_plot < 1L || dim_plot > nf) {
          dim_plot <- if (any(av > 0)) which.max(av) else 1L
        }
        theta_mat <- matrix(0, nrow = length(theta_grid), ncol = nf)
        theta_mat[, dim_plot] <- theta_grid
        fname <- rv$dif_factor_names[dim_plot]
        xlab <- paste0("theta_", fname)
        subtitle <- paste0("Irisan kondisional: dimensi lain dikunci 0; sumbu = ", fname)
      }
      p_ref <- tryCatch(expected.item(ref_item, theta_mat), error = function(e) NULL)
      p_foc <- tryCatch(expected.item(foc_item, theta_mat), error = function(e) NULL)
      if (is.null(p_ref) || is.null(p_foc)) return(NULL)
      list(theta = theta_grid, p_ref = p_ref, p_foc = p_foc, groups = groups,
           xlab = xlab, subtitle = subtitle,
           max_score = max(c(p_ref, p_foc), na.rm = TRUE))
    }

    output$plot_dif <- renderPlot({
      d <- build_dif_plot_data(input$dif_plot_item, plot_dim = input$dif_plot_dim)
      if (is.null(d)) {
        plot.new()
        text(0.5, 0.5, "Visualisasi tidak tersedia untuk butir ini.", cex = 1.2, col = "#7f8c8d")
        return()
      }

      df_plot <- data.frame(
        Theta = rep(d$theta, 2),
        Probability = c(d$p_ref, d$p_foc),
        Group = rep(c(paste0("Referensi (", d$groups[1], ")"),
                      paste0("Fokal (", d$groups[2], ")")),
                    each = length(d$theta))
      )

      item_status <- rv$dif_results_df$Status[rv$dif_results_df$Item == input$dif_plot_item]
      is_anchor <- input$dif_plot_item %in% (rv$dif_anchors %||% character(0))
      is_dif <- isTRUE(any(item_status == "\U000026A0 DIF", na.rm = TRUE))
      is_untested <- isTRUE(any(item_status == "\U000026A0 Tidak dapat diuji", na.rm = TRUE))
      status_color <- if (is_anchor || is_untested) "#6b7280" else if (is_dif) "#E74C3C" else "#18BC9C"
      status_label <- if (is_anchor) "Anchor (tidak diuji)" else if (is_untested) "Tidak dapat diuji" else if (is_dif) "Terindikasi DIF" else "Tidak DIF"
      ymax <- max(1e-6, d$max_score * 1.05)

      ggplot(df_plot, aes(x = Theta, y = Probability, color = Group, linetype = Group)) +
        geom_line(linewidth = 1.3) +
        scale_color_manual(values = c("#3498DB", "#E74C3C")) +
        scale_linetype_manual(values = c("solid", "dashed")) +
        scale_x_continuous(breaks = seq(-4, 4, 1)) +
        scale_y_continuous(limits = c(0, ymax)) +
        labs(
          title = paste0("Kurva DIF (Expected Score) \u2014 ", input$dif_plot_item, " [", status_label, "]"),
          subtitle = d$subtitle,
          x = d$xlab,
          y = if (d$max_score > 1) "Expected Score" else "Probability",
          color = "", linetype = ""
        ) +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5, color = status_color),
              plot.subtitle = element_text(hjust = 0.5, color = "#4b5563", size = 9),
              legend.position = "bottom", panel.grid.minor = element_blank())
    })
    
    output$dl_dif_plot <- downloadHandler(
      filename = function() paste0("DIF_", input$dif_plot_item, ".png"),
      content = function(file) {
        png(file, width = 800, height = 500, res = 120)
        on.exit(dev.off(), add = TRUE)   # pastikan device ditutup walau error
        d <- build_dif_plot_data(input$dif_plot_item, plot_dim = input$dif_plot_dim)
        if (is.null(d)) {
          plot.new(); text(0.5, 0.5, "Visualisasi tidak tersedia untuk butir ini.")
          return()
        }
        ymax <- max(1e-6, d$max_score * 1.05)
        plot(d$theta, d$p_ref, type = "l", col = "#3498DB", lwd = 2,
             ylim = c(0, ymax), xlab = d$xlab,
             ylab = if (d$max_score > 1) "Expected Score" else "Probability",
             main = paste0("Kurva DIF \u2014 ", input$dif_plot_item))
        lines(d$theta, d$p_foc, col = "#E74C3C", lwd = 2, lty = 2)
        if (!is.null(d$subtitle)) mtext(d$subtitle, side = 3, line = 0.2, cex = 0.75, col = "#4b5563")
        legend("bottomright", c(paste0("Ref (", d$groups[1], ")"), paste0("Focal (", d$groups[2], ")")),
               col = c("#3498DB", "#E74C3C"), lwd = 2, lty = c(1, 2), cex = 0.8)
      }
    )
    
    # ------------------------------------------------
    # BLOK 7: Interpretasi
    # ------------------------------------------------
    output$ui_dif_interpretasi <- renderUI({
      req(rv$dif_results_df)
      df <- rv$dif_results_df
      l_dif  <- lang_now(shared)
      tr     <- function(x) tr_text(x, l_dif)
      t_dif  <- ik_terms(interp_konteks(shared))
      alpha  <- suppressWarnings(as.numeric(input$dif_alpha))
      if (length(alpha) != 1L || !is.finite(alpha)) alpha <- 0.05
      n_dif <- sum(df$Status == "\U000026A0 DIF", na.rm = TRUE)
      n_not_tested <- sum(df$Status == "\U000026A0 Tidak dapat diuji", na.rm = TRUE)
      n_tested <- nrow(df) - n_not_tested
      dif_items <- df$Item[df$Status == "\U000026A0 DIF"]
      sd_ref  <- rv$dif_effect_sd
      if (!is.finite(sd_ref)) sd_ref <- NA_real_

      # Mode AI: teks interpretasi AI menggantikan narasi rule-based
      ai_txt <- if (isTRUE(shared$ai_mode)) shared$ai_interpretasi$dif %||% NULL else NULL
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
          tags$strong(tags$i(class = "fa fa-robot", style = "margin-right: 8px;"), "Interpretasi (AI)",
                      span(style = "font-weight:400; font-size:0.75em; color:var(--text-muted); margin-left:8px;",
                           paste0("model: ", shared$ai_cfg$model %||% "-"))),
          " ", vonis_badge(if (n_dif == 0) "baik" else "perhatian", l_dif),
          tags$br(), tags$br(),
          div(style = "font-size:0.95em; white-space:pre-wrap;", ai_txt),
          toolbar
        ))
      }

      tagList(
        div(class = "alert alert-info", style = "padding: 20px;",
            tags$strong("Interpretasi"), " ", vonis_badge(if (n_dif == 0) "baik" else "perhatian", l_dif),
            tags$br(), tags$br(),
            lapply(interp_dif_text(n_items = n_tested, n_sig = n_dif, alpha = alpha,
                                  metode = input$dif_method, l = l_dif,
                                  sd_ref = sd_ref, dif_df = df),
                   function(s) tags$p(style = "margin-bottom:6px;", s)),
            if (n_not_tested > 0L) {
              p(class = "alert alert-warning",
                paste0(n_not_tested, " butir tidak dapat diuji karena hasil parameter atau nilai-p tidak tersedia. ",
                       "Butir tersebut tidak dihitung sebagai tidak DIF; anchor, identifikasi model, dan konvergensi perlu ditelaah ulang."))
            },
            if (n_dif > 0) {
              tagList(
                p(style = "margin-bottom:6px;",
                  tr("Butir terindikasi"), ": ", tags$strong(paste(dif_items, collapse = ", ")), "."),
                p(style = "margin-bottom:6px;",
                  tr("Dengan kata lain, pada tingkat"), " ", tags$strong(tr(t_dif$theta)), " ",
                  tr("yang sama, peluang untuk"), " ", tags$strong(tr(t_dif$action)), " ",
                  tr("berbeda antara kelompok referensi dan kelompok fokus."))
              )
            },
            if (identical(rv$dif_family, "mirt")) {
              tagList(
                tags$hr(),
                p(style = "margin-bottom:6px;",
                  tags$strong("Model DIF: MIRT. "),
                  "Parameter yang dapat berbeda ialah intercept (DIF uniform) dan slope per dimensi (DIF nonuniform). ",
                  if (isTRUE(rv$dif_nonuniform)) {
                    "DIF nonuniform per faktor ikut diuji dalam analisis ini. "
                  } else {
                    "DIF nonuniform per faktor tidak diuji; opsi tersebut dapat diaktifkan pada panel kiri apabila diperlukan. "
                  },
                  "Plot DIF merupakan irisan kondisional: satu dimensi divariasikan dengan dimensi lain dikunci pada 0."),
                p(style = "margin-bottom:6px;",
                  tags$strong("Butir anchor berikut tidak diuji dan berfungsi sebagai acuan penyetaraan: "),
                  paste(rv$dif_anchors, collapse = ", "), ".")
              )
            } else {
              p(style = "margin-bottom:6px;",
                tags$strong("Butir anchor berikut tidak diuji dan berfungsi sebagai acuan penyetaraan: "),
                paste(rv$dif_anchors, collapse = ", "), ".")
            },
            tags$hr(),
            tags$strong("Pertimbangan Keputusan"),
            tags$br(), tags$br(),
            p(tags$strong("Indikasi DIF tidak secara otomatis menjadi alasan untuk menghapus butir."), " Keputusan untuk mempertahankan, merevisi, atau menghapus butir perlu mempertimbangkan bukti berikut."),
            tags$ul(tags$li("Landasan teori."), tags$li("Blueprint atau kisi-kisi instrumen."), tags$li("Validitas isi."), tags$li("Tujuan pengembangan instrumen.")),
            p("Hasil analisis DIF berfungsi sebagai ", tags$strong("bahan pertimbangan ilmiah"), ", bukan sebagai keputusan akhir."),
            toolbar
        )
      )
    })

    # ------------------------------------------------
    # Mode AI: interpretasi + chat (bagian DIF)
    # ------------------------------------------------
    observeEvent(input$btn_ai_interp, {
      l_dif <- lang_now(shared)
      if (!ai_cfg_ok(shared)) {
        showNotification(tr_text("Mode AI belum aktif / pengaturan belum lengkap. Buka Pengaturan AI (ikon robot di sidebar).", l_dif),
                         type = "warning", duration = 7)
        return()
      }
      ctx <- tryCatch(ai_context_dif(shared), error = function(e) "")
      prompt <- paste0(
        "KONTEKS HASIL:\n", ctx, "\n\n",
        "TUGAS: Tulis interpretasi hasil DIF dalam ",
        if (identical(l_dif, "en")) "English" else "Bahasa Indonesia",
        ": paragraf mengalir yang mencakup (a) gambaran umum hasil (berapa butir DIF dari yang diuji), ",
        "(b) butir yang terindikasi DIF dan arti indikasinya bagi kelompok, ",
        "(c) peringatan bahwa indikasi DIF bukan keputusan menghapus butir - telaah isi mendahului. ",
        "Jangan mengubah status DIF. Gunakan hanya angka pada konteks. Susun sebagai paragraf mengalir berurutan: ringkasan vonis, bukti numerik terpenting, lalu implikasi dan keterbatasan; tanpa judul atau label bagian.")
      withProgress(message = tr_text("AI menyusun interpretasi\u2026", l_dif), value = 0.4, {
        r <- tryCatch(ai_ask(shared, prompt, ctx, lang = l_dif), error = function(e)
          list(ok = FALSE, message = conditionMessage(e)))
      })
      if (isTRUE(r$ok) && !is.null(r$note)) {
        showNotification(paste0(ai_msg(l_dif, "Jawaban AI ditolak untuk laporan: ",
                                       "AI answer rejected for the report: "),
                                r$note, " ", tr_text("Minta interpretasi baru.", l_dif)),
                         type = "error", duration = 8)
      } else if (isTRUE(r$ok)) {
        shared$ai_interpretasi$dif <- r$text
        showNotification(tr_text("Interpretasi AI selesai dan dipakai untuk laporan bagian ini.", l_dif),
                         type = "message", duration = 6)
      } else {
        showNotification(r$message, type = "error", duration = 8)
      }
    })

    ai_chat_server(input, output, session, shared, key = "dif",
                   key_label = "Analisis DIF",
                   context_fn = function() tryCatch(ai_context_dif(shared), error = function(e) ""),
                   chips = c("Mengapa butir ini terindikasi DIF?",
                             "Ringkas hasil dalam 3 kalimat",
                             "Apa langkah telaah isi yang disarankan?"),
                   l_fn = function() lang_now(shared))
    
    # ------------------------------------------------
    # Download utama
    # ------------------------------------------------
    output$dl_dif_xl <- downloadHandler(
      filename = function() paste0("IRTcompass_DIF_Full_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$dif_results_df)
        sheets <- list("Hasil DIF" = rv$dif_results_df)
        if (!is.null(rv$dif_parameter_results) && nrow(rv$dif_parameter_results) > 0) {
          sheets[["Detail per Parameter"]] <- rv$dif_parameter_results
        }
        writexl::write_xlsx(sheets, file)
      }
    )

    output$dl_laporan_pdf <- downloadHandler(
      filename = function() paste0("IRTcompass_Laporan_DIF_", format(Sys.Date(), "%Y%m%d"), ".pdf"),
      content = function(file) {
        req(is.function(shared$laporan_pdf))
        shared$laporan_pdf("dif", file)
      },
      contentType = "application/pdf"
    )

    # ------------------------------------------------
    # Navigasi
    # ------------------------------------------------
  })
}
