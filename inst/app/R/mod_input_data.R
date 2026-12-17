# ================================================================
# 3S IRT - mod_input_data.R
# Halaman Input Data \u2014 Scientific Software Style
# ================================================================

mod_input_data_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # Layout kiri-kanan (scientific style)
    div(
      class = "sci-layout",
      
      # ===========================================
      # SIDEBAR KIRI: KONTROL
      # ===========================================
      div(
        class = "sci-sidebar",
        
        # --- Section: Panduan ---
        div(
          class = "sci-section",
          div(class = "sci-section-title", "PANDUAN FORMAT DATA"),
          actionButton(
            ns("btn_contoh_data"),
            label = tagList(
              tags$i(class = "fa-solid fa-book-open", style = "margin-right: 6px; color: #f59e0b;"),
              "Contoh Penulisan Data"
            ),
            class = "btn btn-outline-primary btn-block",
            style = "margin-bottom: 12px; font-weight: 600; border-color: #f59e0b !important; color: #d97706 !important;"
          )
        ),
        
        # --- Section: Import (data berkas atau sesi analisis) ---
        div(
          class = "sci-section",
          div(
            class = "sci-section-title",
            style = "display:flex; justify-content:space-between; align-items:center;",
            tags$span("IMPOR DATASET"),
            actionButton(ns("help_impor_dataset"), guide_icon(), title = "Bantuan",
                         class = "btn btn-sm btn-outline-secondary",
                         style = "padding:1px 8px; line-height:1;")
          ),

          radioButtons(
            ns("impor_mode"), label = NULL,
            choices = c("Berkas Data" = "berkas",
                        "Sesi Analisis (.rds)" = "sesi"),
            selected = "berkas", width = "100%"
          ),

          # --- Panel: berkas data ---
          conditionalPanel(
            condition = sprintf("input['%s'] == 'berkas'", ns("impor_mode")),
            tagList(
              fileInput(
                ns("file_upload"),
                label = tags$span(
                  tags$i(class = "fa-solid fa-file-import",
                         style = "margin-right: 5px; color: var(--success);"),
                  "Pilih File Data"
                ),
                accept = c(".xlsx", ".xls", ".csv", ".tsv", ".txt", ".rds", ".sav", ".dta"),
                placeholder = "Belum ada file",
                width = "100%"
              ),
              div(
                style = "color: var(--text-muted); font-size: 0.78em; margin-top: -8px; margin-bottom: 12px;",
                tags$i(class = "fa-solid fa-circle-info", style = "margin-right: 4px;"),
                "Format: .xlsx, .csv, .tsv, .rds, .sav, .dta"
              ),
              uiOutput(ns("ui_sheet_select")),
              actionButton(
                ns("btn_tampilkan"),
                label = tagList(
                  tags$i(class = "fa-solid fa-eye", style = "margin-right: 5px;"),
                  "Tampilkan Data"
                ),
                class = "btn btn-primary btn-block",
                style = "margin-bottom: 8px;"
              ),
              actionButton(
                ns("btn_hapus"),
                label = tagList(
                  tags$i(class = "fa-solid fa-trash-can", style = "margin-right: 5px;"),
                  "Hapus Dataset"
                ),
                class = "btn btn-danger btn-block",
                style = "margin-bottom: 8px;"
              ),
              actionButton(
                ns("btn_muat_baru"),
                label = tagList(
                  tags$i(class = "fa-solid fa-rotate", style = "margin-right: 5px;"),
                  "Muat Dataset Baru"
                ),
                class = "btn btn-warning btn-block",
                style = "margin-bottom: 8px;"
              )
            )
          ),

          # --- Panel: sesi analisis (workspace .rds) ---
          conditionalPanel(
            condition = sprintf("input['%s'] == 'sesi'", ns("impor_mode")),
            tagList(
              tags$div(
                style = "color: var(--text-muted); font-size: 0.76em; margin-bottom: 8px; line-height: 1.5;",
                "Simpan seluruh kondisi analisis (data, model yang sudah fit, parameter, skor, DIF) ke satu berkas workspace, atau muat kembali untuk melanjutkan tanpa mengestimasi ulang."
              ),
              textInput(
                ns("sesi_folder"),
                label = tags$span(
                  tags$i(class = "fa-solid fa-folder-open",
                         style = "margin-right: 5px; color: var(--accent);"),
                  "Folder induk penyimpanan sesi (path folder datamu)"
                ),
                value = "", placeholder = "Kosongkan = folder aplikasi",
                width = "100%"
              ),
              tags$div(
                style = "color: var(--text-muted); font-size: 0.72em; margin: -6px 0 10px 0;",
                "Autosave per tahap (estimasi/hasil/skor/dif) disimpan di subfolder bernama file data di dalam IRTcompass_sesi; salinan unduhan masuk subfolder Unduhan di sana."
              ),
              downloadButton(ns("dl_workspace"), tagList(
                tags$i(class = "fa-solid fa-floppy-disk", style = "margin-right: 5px;"),
                "Simpan Sesi (.rds)"),
                class = "btn btn-primary btn-block", style = "margin-bottom: 10px;"),
              textInput(
                ns("sesi_nama"),
                label = tags$span(
                  tags$i(class = "fa-solid fa-tag",
                         style = "margin-right: 5px; color: var(--accent);"),
                  "Nama simpanan sesi ini (opsional)"
                ),
                value = "", placeholder = "mis. kalibrasi-2PL-final",
                width = "100%"
              ),
              actionButton(ns("btn_simpan_sesi"), tagList(
                tags$i(class = "fa-solid fa-floppy-disk", style = "margin-right: 5px;"),
                "Simpan Sesi di Folder Ini"),
                class = "btn btn-outline-primary btn-block", style = "margin-bottom: 10px;"),
              fileInput(
                ns("file_workspace"),
                label = tags$span(
                  tags$i(class = "fa-solid fa-box-open",
                         style = "margin-right: 5px; color: var(--accent);"),
                  "Muat Sesi (.rds)"
                ),
                accept = c(".rds"),
                placeholder = "Belum ada file sesi",
                width = "100%"
              ),
              uiOutput(ns("ui_sesi_terakhir"))
            )
          )
        ),

        # --- Section: Kolom Analisis (muncul setelah data dimuat) ---
        conditionalPanel(
          condition = paste0("output['", ns("data_loaded"), "']"),
          div(
            class = "sci-section",
            div(class = "sci-section-title", "KOLOM ANALISIS"),

            div(
              style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:4px;",
              tags$span(style = "font-weight:600; font-size:0.82em; color:var(--text-label);", "Kolom Butir (item)"),
              actionButton(ns("help_kolom_butir"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
            ),
            selectizeInput(
              ns("kolom_butir"), NULL,
              choices = NULL, multiple = TRUE, width = "100%",
              options = list(plugins = list("remove_button"))
            ),

            div(
              style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:4px; margin-top:8px;",
              tags$span(style = "font-weight:600; font-size:0.82em; color:var(--text-label);", "Kolom Kelompok (opsional, untuk DIF)"),
              actionButton(ns("help_kolom_grup"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
            ),
            selectInput(
              ns("kolom_grup"), NULL,
              choices = NULL, width = "100%"
            ),

            div(
              style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:4px;",
              tags$span(style = "font-weight:600; font-size:0.82em; color:var(--text-label);", "Kolom ID Peserta (opsional)"),
              actionButton(ns("help_kolom_id"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
            ),
            selectInput(
              ns("kolom_id"), NULL,
              choices = NULL, width = "100%"
            )
          )
        ),

      ),
      
      # ===========================================
      # PANEL KANAN: OUTPUT
      # ===========================================
      div(
        class = "sci-main",

        tags$div(
          class = "section-title",
          tags$i(class = "fa-solid fa-folder-open"),
          "Input Data"
        ),

        uiOutput(ns("ui_output_area"))
      )
    ),

    # Loading overlay
    tags$div(
      id = ns("loading_overlay"),
      style = "display: none; position: fixed; top: 0; left: 0; width: 100%; height: 100%;
               background: rgba(0,0,0,0.45); z-index: 9999; backdrop-filter: blur(3px);
               justify-content: center; align-items: center;",
      tags$div(
        style = "text-align: center; color: white;",
        tags$div(
          class = "loading-spinner",
          style = "width: 48px; height: 48px; border: 4px solid rgba(255,255,255,0.2);
                   border-top-color: #4a90d9; border-radius: 50%;
                   animation: spin 0.8s linear infinite; margin: 0 auto 16px;"
        ),
        tags$div(
          style = "font-size: 0.95em; font-weight: 600; letter-spacing: 0.5px;",
          "Memuat dataset..."
        ),
        tags$div(
          id = ns("loading_filename"),
          style = "font-size: 0.82em; color: rgba(255,255,255,0.7); margin-top: 6px;"
        ),
        tags$div(
          style = "margin-top: 16px; display: flex; gap: 4px; justify-content: center;",
          lapply(1:3, function(i) {
            tags$div(
              style = paste0("width: 8px; height: 8px; background: #4a90d9; border-radius: 50%;",
                             "animation: bounce 1.2s ease-in-out ", (i - 1) * 0.15, "s infinite;")
            )
          })
        )
      )
    ),

    # Keyframes
    tags$style(HTML("
      @keyframes spin { to { transform: rotate(360deg); } }
      @keyframes bounce {
        0%, 80%, 100% { transform: scale(0.6); opacity: 0.4; }
        40% { transform: scale(1); opacity: 1; }
      }
    "))
  )
}

# ================================================================
# SERVER
# ================================================================
mod_input_data_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    rv <- reactiveValues(
      data_original = NULL,   # data apa adanya dari file
      data = NULL,            # data kerja (setelah pilih kolom + pembersihan)
      filename = NULL,
      loaded = FALSE,
      log = character(0),     # riwayat pembersihan
      sheets = NULL
    )

    output$data_loaded <- reactive({ rv$loaded })
    outputOptions(output, "data_loaded", suspendWhenHidden = FALSE)

    # Baca file berdasarkan ekstensi (xlsx/xls, csv, tsv/txt, rds, sav, dta)
    read_data_file <- function(path, name, sheet = NULL) {
      ext <- tolower(sub("^.*[.]", "", name))
      if (ext %in% c("xlsx", "xls")) {
        sh <- if (!is.null(sheet) && nzchar(sheet)) sheet else 1
        return(as.data.frame(readxl::read_excel(path, sheet = sh)))
      }
      if (ext == "csv") return(as.data.frame(utils::read.csv(path, check.names = FALSE)))
      if (ext %in% c("tsv", "txt")) return(as.data.frame(utils::read.delim(path, check.names = FALSE)))
      if (ext == "rds") {
        x <- readRDS(path)
        if (!is.data.frame(x)) stop("File RDS bukan data.frame.")
        return(as.data.frame(x))
      }
      if (ext %in% c("sav", "dta")) {
        if (!requireNamespace("haven", quietly = TRUE)) {
          stop("Paket 'haven' diperlukan untuk membaca file .sav/.dta.")
        }
        if (ext == "sav") return(as.data.frame(haven::read_sav(path)))
        return(as.data.frame(haven::read_dta(path)))
      }
      stop("Format file tidak didukung: .", ext)
    }

    # Simpan data kerja ke shared (dipakai modul hilir)
    update_shared <- function() {
      df <- rv$data
      shared$raw_data   <- df
      shared$filename   <- rv$filename
      ws_set_dataset(rv$filename)
      shared$n_peserta  <- nrow(df)
      shared$n_butir    <- ncol(df)
      shared$n_missing  <- sum(is.na(df))
      shared$data_type  <- detect_data_type(df)
      shared$mixed_info <- if (shared$data_type == "Mixed-format") detect_mixed_items(df) else NULL
      shared$group_var  <- if (!is.null(input$kolom_grup) && nzchar(input$kolom_grup)) input$kolom_grup else NULL
      shared$id_col     <- if (!is.null(input$kolom_id) && nzchar(input$kolom_id)) input$kolom_id else NULL
      dq <- tryCatch(diag_data(), error = function(e) NULL)
      shared$data_quality_table    <- dq
      shared$data_quality_overall  <- tryCatch(diag_overall(), error = function(e) "Tidak tersedia")
      shared$data_quality_warnings <- tryCatch(diag_warnings(), error = function(e) character(0))
    }

    # Deteksi sheet saat file Excel dipilih
    observeEvent(input$file_upload, {
      rv$sheets <- NULL
      if (!is.null(input$file_upload) &&
          grepl("[.]xlsx?$", input$file_upload$name, ignore.case = TRUE)) {
        rv$sheets <- tryCatch(readxl::excel_sheets(input$file_upload$datapath),
                              error = function(e) NULL)
      }
    })

    # ------------------------------------------------
    # WORKSPACE: hook simpan/muat status modul ini
    # ------------------------------------------------
    ws_reg_save("input_data", function() list(
      data_original = rv$data_original, data = rv$data,
      filename = rv$filename, loaded = rv$loaded,
      log = rv$log, sheets = rv$sheets
    ))
    ws_reg_load("input_data", function(st) {
      rv$data_original <- st$data_original
      rv$data          <- st$data
      rv$filename      <- st$filename
      rv$loaded        <- isTRUE(st$loaded)
      rv$log           <- st$log %||% character(0)
      rv$sheets        <- st$sheets
    })

    # Simpan sesi (unduh berkas workspace .rds)
    output$dl_workspace <- downloadHandler(
      filename = function() paste0("IRTcompass_Sesi_", format(Sys.Date(), "%Y%m%d_%H%M"), ".rds"),
      content = function(file) {
        req(rv$loaded)
        snap <- list(
          workspace_version = "IRTcompass v1",
          disimpan          = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          shared            = ws_snapshot_shared(shared),
          modules           = lapply(WS_SAVE_HOOKS, function(fn)
            tryCatch(fn(), error = function(e) NULL))
        )
        saveRDS(snap, file)
      },
      contentType = "application/octet-stream"
    )

    # Simpan sesi bernama ke folder dataset aktif (tidak ditimpa autosave)
    observeEvent(input$btn_simpan_sesi, {
      nm_raw <- trimws(input$sesi_nama %||% "")
      if (!nzchar(nm_raw))
        nm_raw <- paste0("sesi-", format(Sys.time(), "%Y%m%d-%H%M%S"))
      nm <- ws_sanitize_name(nm_raw)
      d <- ws_dataset_dir(shared)
      f <- file.path(d, paste0("manual_", nm, ".rds"))
      tmp <- paste0(f, ".tmp")
      ok <- tryCatch({
        saveRDS(ws_capture(shared), tmp)
        file.rename(tmp, f)
      }, error = function(e) FALSE)
      if (isTRUE(ok)) {
        showNotification(paste0("Sesi tersimpan: ", basename(f),
                                " (di folder ", basename(d), ")."),
                         type = "message", duration = 8)
      } else {
        showNotification("Gagal menyimpan sesi. Periksa izin tulis folder sesi.",
                         type = "error", duration = 8)
      }
    })

    # Muat sesi: pulihkan shared + status tiap modul secara berurutan
    observeEvent(input$file_workspace, {
      f <- input$file_workspace
      if (is.null(f) || !nzchar(f$datapath %||% "")) return()
      res <- ws_restore_from(f$datapath, shared)
      if (isTRUE(res$ok)) {
        showNotification("Sesi dimuat. Hasil analisis, skor, dan DIF sudah dipulihkan \u2014 cek halaman Hasil / Skor / DIF.",
                         type = "message", duration = 9)
      } else {
        showNotification(paste0("Gagal memuat sesi: ", res$err),
                         type = "error", duration = 8)
      }
    })

    # ------------------------------------------------
    # Folder penyimpanan sesi + daftar Sesi Terakhir
    # ------------------------------------------------
    observeEvent(input$sesi_folder, {
      p <- trimws(input$sesi_folder %||% "")
      if (!nzchar(p)) { shared$sesi_folder <- NULL; WS_SESSION$folder <- NULL; return() }
      if (!dir.exists(p)) {
        made <- tryCatch({ dir.create(p, recursive = TRUE); dir.exists(p) },
                         error = function(e) FALSE)
        if (!isTRUE(made)) {
          shared$sesi_folder <- NULL; WS_SESSION$folder <- NULL
          showNotification(paste0("Folder tidak dapat dibuat: ", p,
                                  ". Autosave memakai folder aplikasi."),
                           type = "warning", duration = 7)
          return()
        }
      }
      shared$sesi_folder <- p
      WS_SESSION$folder <- p
      ws_write_folder_conf(p)
    }, ignoreInit = TRUE)

    # Preferensi folder dari sesi sebelumnya (berkas sesi_folder.conf)
    ws_pref <- ws_read_folder_conf()
    if (!is.null(ws_pref)) {
      shared$sesi_folder <- ws_pref
      WS_SESSION$folder  <- ws_pref
      tryCatch(updateTextInput(session, "sesi_folder", value = ws_pref),
               error = function(e) NULL)
    }

    # daftar berkas sesi: skema per-dataset (rekursif) + berkas datar lama
    list_autosave <- function() {
      base <- tryCatch(ws_sesi_base(shared), error = function(e) NULL)
      if (is.null(base) || !dir.exists(base)) return(NULL)
      fs <- list.files(base, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
      fs <- fs[!grepl("[.]tmp$", fs) & basename(dirname(fs)) != "Unduhan"]
      if (length(fs) == 0) return(NULL)
      fi <- file.info(fs)
      ord <- order(fi$mtime, decreasing = TRUE)
      fs <- fs[ord]
      dname <- gsub("\\\\", "/", dirname(fs))
      bnorm <- sub("/+$", "", gsub("\\\\", "/", base))
      dataset <- ifelse(dname == bnorm, "", basename(dname))
      data.frame(path = fs, dataset = dataset,
                 tahap = sub("[.]rds$", "", basename(fs)),
                 mtime = fi$mtime[ord], size = fi$size[ord],
                 stringsAsFactors = FALSE)
    }
    rv$autosave_files <- NULL

    # daftar sesi terbaru (maks 8 tampil) \u2014 polling disk tiap 10 detik
    autosave_fingerprint <- function() {
      base <- tryCatch(ws_sesi_base(shared), error = function(e) NULL)
      if (is.null(base) || !dir.exists(base)) return("none")
      fs <- list.files(base, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
      if (length(fs) == 0) return("empty")
      paste0(length(fs), ":", paste0(basename(fs), round(file.info(fs)$mtime), collapse = "|"))
    }
    autosave_list_react <- reactivePoll(
      10000, session,
      checkFunc = autosave_fingerprint,
      valueFunc = function() list_autosave()
    )

    output$ui_sesi_terakhir <- renderUI({
      fs <- autosave_list_react()
      rv$autosave_files <- fs
      if (is.null(fs)) return(NULL)
      items <- lapply(seq_len(min(8L, nrow(fs))), function(i) {
        ds <- if (nzchar(fs$dataset[i])) fs$dataset[i] else "(format lama)"
        lbl <- paste0(ds, " \u00B7 ", fs$tahap[i], " \u00B7 ",
                      format(fs$mtime[i], "%d %b %H:%M"), " \u00B7 ",
                      sprintf("%.1f MB", fs$size[i] / 1024^2))
        actionButton(ns(paste0("ws_load_", i)), lbl,
                     class = "btn btn-outline-secondary btn-block",
                     style = "margin-bottom: 4px; font-size: 0.78em; text-align:left;")
      })
      div(
        tags$div(style = "font-weight:600; font-size:0.8em; color:var(--text-label); margin-bottom:6px;",
                 "Sesi Tersimpan (otomatis & manual)"),
        items
      )
    })

    for (i in seq_len(8L)) local({
      ii <- i
      observeEvent(input[[paste0("ws_load_", ii)]], {
        fs <- list_autosave()
        if (is.null(fs) || ii > nrow(fs)) return()
        res <- ws_restore_from(fs$path[ii], shared)
        if (isTRUE(res$ok)) {
          showNotification("Sesi otomatis dimuat. Cek halaman Hasil / Skor / DIF.",
                           type = "message", duration = 8)
        } else {
          showNotification(paste0("Gagal memuat sesi: ", res$err),
                           type = "error", duration = 8)
        }
      })
    })

    output$ui_sheet_select <- renderUI({
      if (is.null(rv$sheets) || length(rv$sheets) <= 1) return(NULL)
      selectInput(ns("sheet"), "Pilih Sheet", choices = rv$sheets, width = "100%")
    })

    # Pemilihan kolom butir vs metadata (ID/kelompok)
    observeEvent(list(input$kolom_butir, input$kolom_grup, input$kolom_id), {
      req(rv$loaded, rv$data_original)
      cols <- input$kolom_butir
      if (is.null(cols) || length(cols) == 0) cols <- names(rv$data_original)
      meta <- c(input$kolom_grup, input$kolom_id)
      meta <- meta[!is.na(meta) & nzchar(meta)]
      cols <- setdiff(cols, meta)
      if (length(cols) == 0) return()
      rv$data <- as.data.frame(rv$data_original[, cols, drop = FALSE])
      rv$log <- c(rv$log, paste0("Kolom butir: ", length(cols), " kolom"))
      update_shared()
    }, ignoreInit = TRUE)

    # ================================================
    # PEMERIKSAAN KUALITAS DATA (otomatis saat data dimuat)
    # ================================================
    # Statistik per butir + penandaan butir bermasalah
    # (konstan / nyaris konstan / missing tinggi).
    diag_data <- reactive({
      req(rv$data)
      df <- rv$data
      n <- max(nrow(df), 1)

      kat  <- vapply(df, function(x) length(unique(na.omit(x))), integer(1))
      nna  <- vapply(df, function(x) sum(is.na(x)), integer(1))
      pct  <- round(nna / n * 100, 1)

      num_stat <- function(x, f) {
        if (!is.numeric(x)) return(NA_real_)
        tryCatch(suppressWarnings(f(x)), error = function(e) NA_real_)
      }
      mn <- vapply(df, function(x) num_stat(x, function(z) min(z, na.rm = TRUE)), numeric(1))
      mx <- vapply(df, function(x) num_stat(x, function(z) max(z, na.rm = TRUE)), numeric(1))
      mu <- vapply(df, function(x) num_stat(x, function(z) mean(z, na.rm = TRUE)), numeric(1))
      sdv <- vapply(df, function(x) num_stat(x, function(z) sd(z, na.rm = TRUE)), numeric(1))
      modep <- vapply(df, function(x) {
        tb <- table(x)
        if (length(tb) == 0) return(1)
        max(tb) / sum(tb)
      }, numeric(1))

      status <- ifelse(kat < 2, "Konstan",
                ifelse(!is.na(modep) & modep > 0.95, "Nyaris Konstan",
                ifelse(pct > 20, "Missing Tinggi", "Aman")))

      data.frame(
        Butir = names(df), Kategori = kat,
        Min = round(mn, 3), Max = round(mx, 3),
        Mean = round(mu, 3), SD = round(sdv, 3),
        N_NA = nna, Pct_NA = pct, Status = status,
        stringsAsFactors = FALSE, check.names = FALSE
      )
    })

    # Status keseluruhan data
    diag_overall <- reactive({
      d <- diag_data()
      if (any(d$Status == "Konstan")) return("Bermasalah")
      if (any(d$Status %in% c("Nyaris Konstan", "Missing Tinggi"))) return("Perlu Perhatian")
      "Aman"
    })

    # Daftar catatan / peringatan (fragmen diterjemahkan server-side via tr_text)
    diag_warnings <- reactive({
      d <- diag_data()
      l <- current_lang(shared)()
      tr <- function(x) tr_text(x, l)
      w <- character(0)

      k <- d$Butir[d$Status == "Konstan"]
      if (length(k) > 0) {
        w <- c(w, paste0(tr("Butir konstan (semua jawaban sama): "), paste(k, collapse = ", "),
                         tr(". Sebaiknya dikeluarkan dari analisis.")))
      }
      ny <- d$Butir[d$Status == "Nyaris Konstan"]
      if (length(ny) > 0) {
        w <- c(w, paste0(tr("Butir nyaris konstan (>95% satu kategori): "), paste(ny, collapse = ", "),
                         tr(". Estimasi parameter bisa tidak stabil.")))
      }
      mi <- d$Butir[d$Status == "Missing Tinggi"]
      if (length(mi) > 0) {
        w <- c(w, paste0(tr("Missing > 20% pada: "), paste(mi, collapse = ", "),
                         tr(". Pertimbangkan imputasi atau pengeluaran butir.")))
      }
      # Konsistensi kategori jawaban (dipindah dari sidebar agar tidak duplikat)
      tipe <- detect_data_type(rv$data)
      if (tipe == "Dikotomus") {
        uv <- sort(unique(unlist(rv$data), na.rm = TRUE))
        nb <- uv[!uv %in% c(0, 1)]
        if (length(nb) > 0) {
          w <- c(w, paste0(tr("Data dikotomus mengandung nilai di luar 0/1: "),
                           paste(nb, collapse = ", "), "."))
        }
      } else if (tipe == "Politomus") {
        vals <- sort(unique(unlist(rv$data), na.rm = TRUE))
        mc <- setdiff(seq(min(vals), max(vals)), vals)
        if (length(mc) > 0) {
          w <- c(w, paste0(tr("Kategori tidak kontinu (hilang): "), paste(mc, collapse = ", "), "."))
        }
      } else if (tipe == "Mixed-format") {
        mix <- detect_mixed_items(rv$data)
        if (length(mix$dikotomus) > 0) {
          dd <- rv$data[, mix$dikotomus, drop = FALSE]
          dv <- sort(unique(unlist(dd), na.rm = TRUE))
          nb <- dv[!dv %in% c(0, 1)]
          if (length(nb) > 0) {
            w <- c(w, paste0(tr("Butir dikotomus mengandung nilai di luar 0/1: "),
                             paste(nb, collapse = ", "), "."))
          }
        }
      }

      # Catatan: cek "baris duplikat" sengaja TIDAK dipakai karena pada data
      # respons kategorikal, pola jawaban identik sering muncul secara
      # kebetulan (bukan indikasi input ganda).

      # Kolom non-numerik (kemungkinan metadata yang ikut terhitung sebagai butir)
      nonnum <- names(rv$data)[!vapply(rv$data, is.numeric, logical(1))]
      if (length(nonnum) > 0) {
        w <- c(w, paste0(tr("Kolom non-numerik: "), paste(nonnum, collapse = ", "),
                         tr(". Pastikan hanya kolom butir yang dianalisis.")))
      }
      w
    })

    # ------------------------------------------------
    # Kelompok baris duplikat (pola jawaban identik)
    # ------------------------------------------------
    dup_groups <- reactive({
      df <- rv$data
      if (is.null(df) || nrow(df) < 2) return(list())
      key <- do.call(paste, c(as.list(df), sep = "\r"))
      tb <- table(key)
      dup_keys <- names(tb)[tb > 1]
      if (length(dup_keys) == 0) return(list())
      res <- lapply(dup_keys, function(k) which(key == k))
      res[order(-vapply(res, length, integer(1)))]
    })

    # Butir bermasalah (status bukan "Aman")
    problem_items <- reactive({
      d <- diag_data()
      d[d$Status != "Aman", , drop = FALSE]
    })

    # Helper tabel HTML sederhana (untuk modal)
    html_table <- function(df) {
      thead <- tags$tr(lapply(names(df), function(h)
        tags$th(style = "padding:6px 10px; text-align:left;", h)))
      rows <- lapply(seq_len(nrow(df)), function(i) {
        tags$tr(lapply(df[i, , drop = FALSE], function(v)
          tags$td(style = "padding:6px 10px;", as.character(v))))
      })
      tags$table(
        style = "width:100%; border-collapse:collapse; font-size:0.86em; border:1px solid var(--border-light);",
        tags$thead(style = "background:var(--bg-section);", thead),
        tags$tbody(rows)
      )
    }

    # ------------------------------------------------
    # Tombol Tampilkan
    # ------------------------------------------------
    observeEvent(input$btn_tampilkan, {
      if (is.null(input$file_upload)) {
        showNotification("Silakan pilih file terlebih dahulu.",
                         type = "error", duration = 3)
        return()
      }

      # Show loading overlay
      shinyjs::show("loading_overlay")
      shinyjs::html("loading_filename", input$file_upload$name)

      tryCatch({
        df <- read_data_file(input$file_upload$datapath, input$file_upload$name, input$sheet)

        rv$data_original <- df
        rv$data <- df
        rv$filename <- input$file_upload$name
        rv$loaded <- TRUE
        rv$log <- character(0)

        # Isi pilihan kolom butir / metadata
        updateSelectizeInput(session, "kolom_butir",
                             choices = names(df), selected = names(df), server = TRUE)
        updateSelectInput(session, "kolom_grup",
                          choices = c("(Tidak dipilih)" = "", names(df)), selected = "")
        updateSelectInput(session, "kolom_id",
                          choices = c("(Tidak dipilih)" = "", names(df)), selected = "")

        update_shared()

        # Hide loading
        shinyjs::hide("loading_overlay")
        showNotification("Dataset berhasil dimuat!", type = "message", duration = 3)

      }, error = function(e) {
        shinyjs::hide("loading_overlay")
        showNotification(paste0("Gagal: ", e$message), type = "error", duration = 5)
      })
    })
    
    # ------------------------------------------------
    # Tombol Hapus
    # ------------------------------------------------
    observeEvent(input$btn_hapus, {
      if (!rv$loaded) {
        showNotification("Tidak ada dataset.", type = "warning", duration = 3)
        return()
      }
      rv$data <- NULL; rv$data_original <- NULL; rv$filename <- NULL; rv$loaded <- FALSE
      rv$log <- character(0); rv$sheets <- NULL
      shared$raw_data <- NULL; shared$filename <- NULL
      shared$n_peserta <- NULL; shared$n_butir <- NULL
      shared$n_missing <- NULL; shared$data_type <- NULL; shared$mixed_info <- NULL
      shared$group_var <- NULL; shared$id_col <- NULL
      shared$data_quality_table <- NULL
      shared$data_quality_overall <- NULL
      shared$data_quality_warnings <- NULL
      shinyjs::reset("file_upload")
      showNotification("Dataset dihapus.", type = "warning", duration = 3)
    })
    
    # ------------------------------------------------
    # Tombol Muat Baru
    # ------------------------------------------------
    observeEvent(input$btn_muat_baru, {
      rv$data <- NULL; rv$data_original <- NULL; rv$filename <- NULL; rv$loaded <- FALSE
      rv$log <- character(0); rv$sheets <- NULL
      shared$raw_data <- NULL; shared$filename <- NULL
      shared$n_peserta <- NULL; shared$n_butir <- NULL
      shared$n_missing <- NULL; shared$data_type <- NULL; shared$mixed_info <- NULL
      shared$group_var <- NULL; shared$id_col <- NULL
      shared$data_quality_table <- NULL
      shared$data_quality_overall <- NULL
      shared$data_quality_warnings <- NULL
      shinyjs::reset("file_upload")
      showNotification("Silakan pilih dataset baru.", type = "message", duration = 3)
    })

    # ------------------------------------------------
    # PEMBERSIHAN DATA
    # ------------------------------------------------
    observeEvent(input$btn_buang_konstan, {
      req(rv$loaded)
      df <- rv$data
      kat <- vapply(df, function(x) length(unique(na.omit(x))), integer(1))
      modep <- vapply(df, function(x) {
        tb <- table(x)
        if (length(tb) == 0) return(1)
        max(tb) / sum(tb)
      }, numeric(1))
      keep <- kat >= 2 & modep <= 0.95
      removed <- names(df)[!keep]
      if (length(removed) == 0) {
        showNotification("Tidak ada butir konstan / nyaris konstan.", type = "message", duration = 3)
        return()
      }
      rv$data <- df[, keep, drop = FALSE]
      rv$log <- c(rv$log, paste0("Buang butir konstan/nyaris konstan: ", paste(removed, collapse = ", ")))
      update_shared()
      showNotification(paste0(length(removed), " butir dibuang."), type = "message", duration = 3)
    })

    observeEvent(input$btn_buang_na, {
      req(rv$loaded)
      before <- nrow(rv$data)
      rv$data <- rv$data[stats::complete.cases(rv$data), , drop = FALSE]
      removed <- before - nrow(rv$data)
      if (removed == 0) {
        showNotification("Tidak ada baris ber-NA.", type = "message", duration = 3)
        return()
      }
      rv$log <- c(rv$log, paste0("Buang baris ber-NA: ", removed, " baris"))
      update_shared()
      showNotification(paste0(removed, " baris dibuang."), type = "message", duration = 3)
    })

    output$dl_clean <- downloadHandler(
      filename = function() paste0("IRTcompass_DataBersih_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(rv$data)
        writexl::write_xlsx(rv$data, file)
      }
    )

    # ------------------------------------------------
    # BANTUAN (modal) - tombol emoji di pojok kanan label
    # ------------------------------------------------
    help_footer <- function() modalButton("Tutup")

    # ------------------------------------------------
    # Pedoman IMPORT DATASET (bilingual, ikut bahasa aktif)
    # ------------------------------------------------
    observeEvent(input$help_impor_dataset, {
      l  <- current_lang(shared)()
      en <- identical(l, "en")
      judul <- if (en) "Guide: Import Dataset" else "Pedoman: Import Dataset"
      isi <- if (en) tagList(
        tags$p("This panel is the entry point of every analysis. Pick the source with the radio button:"),
        tags$ul(
          tags$li(tags$strong("Data File"), " \u2014 upload a response dataset. Supported formats: ",
                  tags$strong(".xlsx, .xls, .csv, .tsv, .txt, .rds, .sav, .dta"),
                  ". For Excel with several sheets, pick the sheet first, then press ", tags$strong("Show Data"), "."),
          tags$li(tags$strong("Analysis Session (.rds)"), " \u2014 continue a previous analysis without re-estimating (see below).")
        ),
        tags$strong("Column analysis"),
        tags$ul(
          tags$li(tags$strong("Item columns"), " \u2014 select only columns containing numeric responses."),
          tags$li(tags$strong("Group column (optional)"), " \u2014 used by DIF; it is excluded from the item list."),
          tags$li(tags$strong("ID column (optional)"), " \u2014 links scores to examinees; otherwise IDs are generated automatically.")
        ),
        tags$strong("Analysis session (.rds)"),
        tags$ul(
          tags$li(tags$strong("Save Session"), " \u2014 downloads one workspace file containing data, fitted models, parameters, scores, DIF, and settings."),
          tags$li(tags$strong("Load Session"), " \u2014 restores everything instantly; no re-estimation needed."),
          tags$li(tags$strong("Session folder"), " \u2014 auto-saves (after estimation, results, scoring, DIF) and copies of every download are stored in the ",
                  tags$code("IRTcompass_sesi"), " subfolder of this folder. The last 5 auto-saves are kept."),
          tags$li(tags$strong("Recent Sessions"), " \u2014 click an entry to restore it immediately.")
        ),
        tags$p(style = "font-size:0.88em; color:#6b7280;",
               "Tip: after the data is shown, continue to Configuration to set the analysis type.")
      ) else tagList(
        tags$p("Panel ini pintu masuk seluruh analisis. Pilih sumber lewat tombol radio:"),
        tags$ul(
          tags$li(tags$strong("Berkas Data"), " \u2014 unggah dataset respons. Format yang didukung: ",
                  tags$strong(".xlsx, .xls, .csv, .tsv, .txt, .rds, .sav, .dta"),
                  ". Untuk Excel ber-multisheet, pilih sheet dulu, lalu tekan ", tags$strong("Tampilkan Data"), "."),
          tags$li(tags$strong("Sesi Analisis (.rds)"), " \u2014 lanjutkan analisis sebelumnya tanpa mengestimasi ulang (lihat di bawah).")
        ),
        tags$strong("Kolom analisis"),
        tags$ul(
          tags$li(tags$strong("Kolom Butir"), " \u2014 pilih hanya kolom yang memuat jawaban numerik peserta."),
          tags$li(tags$strong("Kolom Kelompok (opsional)"), " \u2014 dipakai analisis DIF; otomatis dikeluarkan dari daftar butir."),
          tags$li(tags$strong("Kolom ID (opsional)"), " \u2014 menghubungkan skor ke peserta; bila kosong, ID dibuat otomatis.")
        ),
        tags$strong("Sesi analisis (.rds)"),
        tags$ul(
          tags$li(tags$strong("Simpan Sesi"), " \u2014 mengunduh satu berkas workspace berisi data, model yang sudah fit, parameter, skor, DIF, dan konfigurasi."),
          tags$li(tags$strong("Muat Sesi"), " \u2014 memulihkan semuanya seketika; tanpa estimasi ulang."),
          tags$li(tags$strong("Folder penyimpanan sesi"), " \u2014 autosave (setelah estimasi, hasil, skor, DIF) dan salinan semua unduhan tersimpan di subfolder ",
                  tags$code("IRTcompass_sesi"), " dalam folder ini; disimpan 5 autosave terakhir."),
          tags$li(tags$strong("Sesi Terakhir"), " \u2014 klik satu entri untuk memulihkan langsung.")
        ),
        tags$p(style = "font-size:0.88em; color:#6b7280;",
               "Tips: setelah data tampil, lanjutkan ke Konfigurasi untuk menetapkan jenis analisis.")
      )
      showModal(modalDialog(
        title = tagList(guide_icon(), " ", judul),
        size = "m", easyClose = TRUE, footer = help_footer(),
        isi
      ))
    })

    observeEvent(input$help_kolom_butir, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Kolom Butir"),
        size = "m", easyClose = TRUE, footer = help_footer(),
        tags$p("Bagian ini menentukan kolom mana yang diperlakukan sebagai ", tags$strong("butir soal"), "."),
        tags$ul(
          tags$li("Pilih kolom yang berisi ", tags$strong("jawaban peserta"), " (berupa angka)."),
          tags$li("Keluarkan kolom metadata seperti ", tags$strong("ID, nama, kelas, jenis kelamin, sekolah"), " \u2014 itu bukan butir."),
          tags$li("Klik tanda ", tags$strong("x"), " pada pilihan untuk menghapusnya."),
          tags$li("Hanya kolom numerik yang valid sebagai butir; kolom teks akan memicu peringatan.")
        )
      ))
    })

    observeEvent(input$help_kolom_grup, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Kolom Kelompok"),
        size = "m", easyClose = TRUE, footer = help_footer(),
        tags$p("Kolom ini ", tags$strong("opsional"), " dan dipakai untuk ", tags$strong("analisis DIF"), "."),
        tags$ul(
          tags$li("Pilih kolom yang membagi peserta menjadi ", tags$strong("2 kelompok atau lebih"), " (mis. jenis kelamin, sekolah, kelas)."),
          tags$li("Kolom ini otomatis ", tags$strong("dikeluarkan dari daftar butir"), "."),
          tags$li("Pastikan tidak ada nilai kosong pada kolom kelompok."),
          tags$li("Pilih ", tags$strong("\"(Tidak dipilih)\""), " bila tidak ada analisis DIF.")
        )
      ))
    })

    observeEvent(input$help_kolom_id, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Kolom ID Peserta"),
        size = "m", easyClose = TRUE, footer = help_footer(),
        tags$p("Kolom ini ", tags$strong("opsional"), " berisi identitas unik tiap peserta."),
        tags$ul(
          tags$li("Contoh: ", tags$strong("NIS, nomor absen, atau nama"), "."),
          tags$li("Gunanya agar hasil ", tags$strong("penskoran/estimasi kemampuan"), " bisa dikaitkan kembali ke peserta."),
          tags$li("Jika tidak dipilih, sistem membuat ID otomatis (P001, P002, ...)."),
          tags$li("Pilih ", tags$strong("\"(Tidak dipilih)\""), " bila tidak perlu.")
        )
      ))
    })

    observeEvent(input$help_pembersihan, {
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Bantuan: Pembersihan Data"),
        size = "l", easyClose = TRUE, footer = help_footer(),
        tags$p("Tombol di bawah mengubah ", tags$strong("data kerja"), " (bukan file asli)."),
        tags$ul(
          tags$li(tags$strong("Buang Butir Konstan / Nyaris Konstan"), " \u2014 menghapus butir yang jawabannya sama atau hampir sama untuk semua peserta. Butir seperti ini tidak bisa dinilai dan bisa merusak analisis."),
          tags$li(tags$strong("Buang Baris Ber-NA"), " \u2014 menghapus baris peserta yang masih punya nilai kosong."),
          tags$li(tags$strong("Ekspor Data Bersih"), " \u2014 mengunduh data yang sudah dibersihkan (.xlsx).")
        ),
        tags$div(class = "alert alert-info", style = "margin-bottom:0;",
                 tags$i(class = "fa-solid fa-lightbulb", style = "margin-right:5px;"),
                 "Imputasi dan recode skor sebaiknya dilakukan manual di file asli agar lebih terkontrol.")
      ))
    })

    # Helper status badge (untuk modal)
    status_badge_ui <- function(ov) {
      bc <- switch(ov, "Aman" = "badge-fit", "Perlu Perhatian" = "badge-warning",
                   "Bermasalah" = "badge-misfit", "badge-info")
      bi <- switch(ov, "Aman" = "fa-solid fa-circle-check",
                   "Perlu Perhatian" = "fa-solid fa-triangle-exclamation",
                   "Bermasalah" = "fa-solid fa-circle-xmark", "fa-solid fa-circle-info")
      tags$span(class = paste("status-badge", bc), tags$i(class = bi), " ", ov)
    }

    status_line <- function(ov, tipe) {
      div(
        style = "display:flex; align-items:center; gap:10px; margin-bottom:10px;",
        status_badge_ui(ov),
        tags$span(style = "color:var(--text-muted); font-size:0.85em;", "Status keseluruhan data"),
        tags$span(style = "color:var(--text-muted); font-size:0.85em; margin-left:auto;",
                  "Jenis Data: ", tags$strong(style = "color:var(--text-primary);", tipe))
      )
    }

    # Ringkasan pemeriksaan data (modal) - dari metric "Butir Bermasalah"
    observeEvent(input$help_problem_items, {
      df <- rv$data
      n <- nrow(df)
      d <- diag_data()
      ov <- diag_overall()
      warns <- diag_warnings()
      tipe <- detect_data_type(df)

      konstan_idx <- which(d$Status == "Konstan")
      nyaris_idx  <- which(d$Status == "Nyaris Konstan")
      heavy_idx   <- which(d$Status == "Missing Tinggi")
      light_idx   <- which(d$Status == "Aman" & d$N_NA > 0)

      section <- function(headline, items, action, warn, why, color = "#f59e0b") {
        div(
          style = paste0("margin-bottom:16px; padding:12px 14px; border-radius:var(--radius-lg); ",
                         "background:var(--bg-section); border-left:4px solid ", color, ";"),
          div(style = "font-weight:700; margin-bottom:6px;", headline),
          tags$ul(style = "margin-bottom:0; padding-left:20px; font-size:0.9em;",
                  lapply(items, tags$li)),
          div(style = "margin-top:8px;", tags$strong("Yang perlu dilakukan: "), action),
          div(style = paste0("margin-top:6px; font-weight:600; color:", color, ";"), warn),
          div(style = "margin-top:6px; font-size:0.85em; color:var(--text-secondary);",
              tags$strong("Kenapa? "), why),
          div(style = "margin-top:6px; font-size:0.82em; font-style:italic; color:var(--text-muted);",
              "Gunakan tombol pembersihan pada card \"Pembersihan Data\" di bawah.")
        )
      }

      sections <- list()

      if (length(konstan_idx) > 0) {
        items <- lapply(konstan_idx, function(i) {
          x <- df[[d$Butir[i]]]
          if (all(is.na(x))) {
            paste0("Butir ", d$Butir[i], ": tidak ada data (semua kosong)")
          } else {
            v <- unique(na.omit(x))
            paste0("Butir ", d$Butir[i], ": semua peserta menjawab ",
                   paste(v, collapse = " / "), " (", n, " dari ", n, ")")
          }
        })
        sections[[length(sections) + 1]] <- section(
          "\U0001F534 Ada butir yang dijawab sama oleh semua peserta",
          items,
          "Keluarkan butir tersebut dari analisis. Sebelumnya, cek apakah ada salah ketik, data yang belum terisi, atau kolom yang bergeser.",
          "\U000026D4 Kalau butir ini tidak dikeluarkan, analisis tidak bisa dilanjutkan.",
          "Butir dinilai dari perbedaan jawaban antar peserta. Kalau semua menjawab sama, tidak ada yang bisa dibandingkan.",
          color = "#d93025"
        )
      }

      if (length(nyaris_idx) > 0) {
        items <- lapply(nyaris_idx, function(i) {
          x <- df[[d$Butir[i]]]
          tb <- table(x)
          top <- names(tb)[which.max(tb)]
          pct <- round(max(tb) / sum(tb) * 100, 1)
          paste0("Butir ", d$Butir[i], ": ", pct, "% menjawab kategori ", top)
        })
        sections[[length(sections) + 1]] <- section(
          "\U0001F7E0 Ada butir yang hampir dijawab sama oleh semua peserta",
          items,
          "Pertimbangkan menggabungkan kategori yang jarang dengan kategori terdekat, atau keluarkan butirnya. Cek dulu apakah kondisi ini memang wajar.",
          "\U000026D4 Hasil perhitungan butir ini kurang bisa dipercaya dan bisa mempengaruhi estimasi serta uji lanjutan.",
          "Kalau jawaban hampir seragam, butir sulit membedakan peserta yang berkemampuan berbeda."
        )
      }

      if (length(heavy_idx) > 0) {
        items <- lapply(heavy_idx, function(i)
          paste0("Butir ", d$Butir[i], ": kosong ", d$N_NA[i], " dari ", n, " (", d$Pct_NA[i], "%)"))
        sections[[length(sections) + 1]] <- section(
          "\U0001F534 Ada butir dengan banyak isian kosong (NA > 20%)",
          items,
          "Sebaiknya tangani dulu: isi nilai yang kosong (imputasi) atau buang peserta yang tidak mengisi. Khusus soal benar/salah, jangan menganggap jawaban kosong sebagai salah.",
          "\U000026D4 Kalau dibiarkan, hasil analisis (estimasi, uji unidimensi, dan DIF) bisa kurang akurat atau menyesatkan.",
          "Terlalu banyak data kosong membuat penilaian butir menjadi tidak stabil.",
          color = "#d93025"
        )
      }

      if (length(light_idx) > 0) {
        items <- lapply(light_idx, function(i)
          paste0("Butir ", d$Butir[i], ": kosong ", d$N_NA[i], " dari ", n, " (", d$Pct_NA[i], "%)"))
        sections[[length(sections) + 1]] <- section(
          "\U0001F7E0 Ada butir dengan sedikit isian kosong (NA)",
          items,
          "Ini bersifat opsional. Kalau instrumenmu multidimensi, boleh diabaikan. Kalau kamu perlu membuktikan unidimensionalitas, sebaiknya butir ini dirapikan (imputasi atau dikeluarkan) karena bisa mempengaruhi hasil uji unidimensi.",
          "\U000026D4 Analisis IRT tetap bisa dilanjutkan; hanya saja bisa mempengaruhi hasil pembuktian unidimensi.",
          "Sedikit nilai kosong biasanya aman, tetapi untuk uji unidimensi sebaiknya dirapikan."
        )
      }

      if (length(sections) == 0) {
        sections <- list(div(class = "alert alert-success",
                             tags$i(class = "fa-solid fa-circle-check"),
                             " Data tampak sehat: tidak ada butir bermasalah."))
      }

      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Butir Bermasalah"),
        size = "l", easyClose = TRUE, footer = help_footer(),
        status_line(ov, tipe),
        tagList(sections)
      ))
    })

    # Ringkasan duplikasi data (modal) - dari metric "Kelompok Duplikasi"
    observeEvent(input$help_dup, {
      dg <- dup_groups()
      ov <- diag_overall()
      tipe <- detect_data_type(rv$data)
      tbl <- data.frame(
        Kelompok = seq_along(dg),
        Jumlah   = vapply(dg, length, integer(1)),
        Baris    = vapply(dg, function(x) paste(x, collapse = ", "), character(1)),
        stringsAsFactors = FALSE
      )
      showModal(modalDialog(
        title = tagList(tags$i(class = "fa-solid fa-circle-question"), " Ringkasan Duplikasi Data"),
        size = "l", easyClose = TRUE, footer = help_footer(),
        status_line(ov, tipe),
        tags$p("Terdapat ", tags$strong(length(dg)), " kelompok duplikasi. Baris-baris dalam satu kelompok memiliki ",
               tags$strong("pola jawaban identik"), " (bisa jadi input ganda, bisa juga kebetulan pada data kategorikal)."),
        html_table(tbl)
      ))
    })
    
    # ------------------------------------------------
    # Output Area (Panel Kanan)
    # ------------------------------------------------
    output$ui_output_area <- renderUI({
      if (!rv$loaded) {
        return(
          div(
            style = "text-align: center; padding: 80px 40px; color: var(--text-muted);",
            tags$i(class = "fa-solid fa-cloud-arrow-up",
                   style = "font-size: 4em; margin-bottom: 20px; color: #d1d5db;"),
            tags$br(),
            tags$span(style = "font-size: 1.1em; font-weight: 500;",
                      "Belum ada dataset dimuat"),
            tags$br(),
            tags$span(style = "font-size: 0.88em;",
                      "Pilih file data pada panel kiri, lalu tekan Tampilkan Data.")
          )
        )
      }

      d <- diag_data()
      ov <- diag_overall()
      warns <- diag_warnings()
      df <- rv$data
      tipe <- detect_data_type(df)
      n_sel <- nrow(df) * ncol(df)
      pct_missing <- round(sum(is.na(df)) / max(n_sel, 1) * 100, 2)
      n_bermasalah <- sum(d$Status != "Aman")
      has_issues <- n_bermasalah > 0 || length(warns) > 0 || length(dup_groups()) > 0

      badge_class <- switch(ov,
        "Aman"             = "badge-fit",
        "Perlu Perhatian"  = "badge-warning",
        "Bermasalah"       = "badge-misfit",
        "badge-info")
      badge_icon <- switch(ov,
        "Aman"             = "fa-solid fa-circle-check",
        "Perlu Perhatian"  = "fa-solid fa-triangle-exclamation",
        "Bermasalah"       = "fa-solid fa-circle-xmark",
        "fa-solid fa-circle-info")

      div(
        class = "data-stack",
        # === PEMERIKSAAN KUALITAS DATA ===
        div(
          class = "output-card",
          div(class = "output-card-header",
              tags$i(class = "fa-solid fa-clipboard-check"),
              "Pemeriksaan Kualitas Data"),
          div(
            class = "output-card-body",
            layout_columns(
              col_widths = c(3, 3, 2, 2, 2),
              div(class = "metric-box",
                  div(class = "metric-value",
                      format(nrow(df),
                             big.mark = if (identical(current_lang(shared)(), "en")) "," else ".",
                             decimal.mark = if (identical(current_lang(shared)(), "en")) "." else ",")),
                  div(class = "metric-label", "Peserta")),
              div(class = "metric-box",
                  div(class = "metric-value", ncol(df)),
                  div(class = "metric-label", "Total butir")),
              div(class = "metric-box",
                  div(class = "metric-value", paste0(pct_missing, "%")),
                  div(class = "metric-label", "Missing")),
              div(class = "metric-box", style = "position:relative;",
                  if (n_bermasalah > 0 || length(warns) > 0) {
                    actionButton(ns("help_problem_items"), guide_icon(), title = "Bantuan",
                                 class = "btn btn-sm btn-outline-secondary",
                                 style = "position:absolute; top:4px; right:4px; padding:0 5px; line-height:1; font-size:0.7em;")
                  },
                  div(class = "metric-value",
                      style = paste0("color:", if (n_bermasalah > 0) "var(--danger)" else "var(--success)", ";"),
                      n_bermasalah),
                  div(class = "metric-label", "Butir Bermasalah")),
              div(class = "metric-box", style = "position:relative;",
                  if (length(dup_groups()) > 0) {
                    actionButton(ns("help_dup"), guide_icon(), title = "Bantuan",
                                 class = "btn btn-sm btn-outline-secondary",
                                 style = "position:absolute; top:4px; right:4px; padding:0 5px; line-height:1; font-size:0.7em;")
                  },
                  div(class = "metric-value",
                      style = paste0("color:", if (length(dup_groups()) > 0) "var(--warning)" else "var(--success)", ";"),
                      length(dup_groups())),
                  div(class = "metric-label", "Kelompok Duplikasi"))
            ),
            tags$br(),
            div(
              style = "display:flex; align-items:center; gap:10px;",
              tags$span(class = paste("status-badge", badge_class),
                        tags$i(class = badge_icon), " ", ov),
              tags$span(style = "color:var(--text-muted); font-size:0.85em;",
                        "Status keseluruhan data"),
              tags$span(style = "color:var(--text-muted); font-size:0.85em; margin-left:auto;",
                        "Jenis Data: ", tags$strong(style = "color:var(--text-primary);", tipe))
            ),
            if (ov == "Aman") {
              div(class = "alert alert-success", style = "margin-top:10px; margin-bottom:0;",
                  tags$i(class = "fa-solid fa-circle-check", style = "margin-right:5px;"),
                  "Data sudah bersih. Siap dilanjutkan ke Konfigurasi.")
            }
          )
        ),

        # === PEMBERSIHAN DATA (hanya bila ada masalah; tombol sesuai kasus) ===
        if (has_issues) {
          has_kn <- any(d$Status %in% c("Konstan", "Nyaris Konstan"))
          has_na <- any(d$N_NA > 0)
          div(
            class = "output-card",
            div(
              class = "output-card-header",
              style = "display:flex; justify-content:space-between; align-items:center;",
              tags$span(tags$i(class = "fa-solid fa-broom"), " Pembersihan Data"),
              actionButton(ns("help_pembersihan"), guide_icon(), title = "Bantuan",
                           class = "btn btn-sm btn-outline-secondary", style = "padding:1px 8px; line-height:1;")
            ),
            div(
              class = "output-card-body",
              div(style = "font-size:0.85em; color:var(--text-muted); margin-bottom:10px;",
                  "Tindakan berikut mengubah data kerja (bukan file asli)."),
              if (has_kn) {
                actionButton(ns("btn_buang_konstan"), "Buang Butir Konstan / Nyaris Konstan",
                             class = "btn btn-outline-primary btn-block btn-sm",
                             style = "margin-bottom:6px;")
              },
              if (has_na) {
                actionButton(ns("btn_buang_na"), "Buang Baris Ber-NA",
                             class = "btn btn-outline-primary btn-block btn-sm",
                             style = "margin-bottom:6px;")
              },
              downloadButton(ns("dl_clean"), "Ekspor Data Bersih",
                             class = "btn btn-success btn-block btn-sm")
            )
          )
        },

        # === PREVIEW DATASET ===
        div(
          class = "output-card",
          div(class = "output-card-header",
              tags$i(class = "fa-solid fa-table"),
              "Preview Dataset"),
          div(
            class = "output-card-body",
            style = "overflow-x: auto;",
            DTOutput(ns("tbl_preview"))
          )
        )
      )
    })
    
    # ------------------------------------------------
    # Preview Table
    # ------------------------------------------------
    output$tbl_preview <- renderDT({
      req(rv$loaded)
      l <- current_lang(shared)()
      datatable(
        rv$data,
        options = list(
          pageLength = 10, scrollX = TRUE, dom = "frtip",
          language = list(
            search = tr_text("Cari:", l),
            info = if (identical(l, "en")) {
              "_START_ - _END_ of _TOTAL_ rows"
            } else {
              "_START_ - _END_ dari _TOTAL_ baris"
            }
          )
        ),
        rownames = FALSE,
        class = "display compact stripe hover",
        style = "bootstrap5"
      )
    })


    # ------------------------------------------------
    # Navigasi
    # ------------------------------------------------
    observeEvent(input$btn_ke_beranda, {
      updateTabsetPanel(session = parent_session, inputId = "main_nav", selected = "tab_welcome")
    })
    
    observeEvent(input$btn_ke_konfigurasi, {
      if (!rv$loaded) {
        showNotification("Muat dataset terlebih dahulu.", type = "error", duration = 3)
        return()
      }
      updateTabsetPanel(session = parent_session, inputId = "main_nav", selected = "tab_konfigurasi")
    })

    # Contoh data bersama: dikotomus untuk 1PL/2PL/3PL/4PL, politomus untuk GRM/PCM/GPCM.
    df_diko <- data.frame(Item_1 = c(1, 0, 1, 1, 0), Item_2 = c(1, 1, 0, 1, 0), Item_3 = c(0, 1, 1, 0, 0), Item_4 = c(1, 1, 1, 1, 1), Item_5 = c(0, 0, 1, 0, 1))
    df_poly <- data.frame(Soal_1 = c(3, 2, 1, 0, 3), Soal_2 = c(2, 2, 0, 1, 3), Soal_3 = c(3, 1, 2, 0, 2), Soal_4 = c(1, 0, 2, 3, 1), Soal_5 = c(2, 3, 1, 2, 0))

    # Helper render HTML table preview
    render_sample_table <- function(df) {
      cols <- colnames(df)
      thead <- paste0("<tr>", paste0("<th style='padding:6px 12px; background:#f1f5f9; border:1px solid #cbd5e1; font-size:0.85em; font-weight:700; color:#1e293b;'>", cols, "</th>", collapse = ""), "</tr>")
      tbody <- paste0(apply(df, 1, function(row) {
        paste0("<tr>", paste0("<td style='padding:6px 12px; border:1px solid #e2e8f0; font-size:0.85em; text-align:center; color:#334155;'>", row, "</td>", collapse = ""), "</tr>")
      }), collapse = "")
      tags$table(style = "border-collapse:collapse; width:100%; margin-top:8px; margin-bottom:12px;", HTML(paste0("<thead>", thead, "</thead><tbody>", tbody, "</tbody>")))
    }

    # Data praktik: berkas contoh_data/data_contoh_semua.xlsx (bundel app),
    # dicari dulu di folder app paket, lalu di working directory aplikasi.
    praktik_path <- function() {
      cands <- c(system.file("app", "contoh_data", "data_contoh_semua.xlsx",
                             package = "irtcompass"),
                 file.path("contoh_data", "data_contoh_semua.xlsx"),
                 file.path(getwd(), "contoh_data", "data_contoh_semua.xlsx"))
      hit <- cands[nzchar(cands) & file.exists(cands)]
      if (length(hit)) hit[1] else NA_character_
    }
    praktik_sheets <- function() {
      p <- praktik_path()
      if (is.na(p)) return(character(0))
      sh <- tryCatch(readxl::excel_sheets(p), error = function(e) character(0))
      setdiff(sh, c("Daftar", "Kamus_Kolom"))
    }

    # Pop up Modal Contoh Penulisan Data per Model
    observeEvent(input$btn_contoh_data, {

      p_praktik <- praktik_path()
      daftar_praktik <- if (!is.na(p_praktik)) tryCatch(
        as.data.frame(readxl::read_excel(p_praktik, sheet = "Daftar")),
        error = function(e) NULL) else NULL
      sheets_praktik <- praktik_sheets()
      info_sheet <- function(nm) {
        if (is.null(daftar_praktik) || !("Sheet" %in% names(daftar_praktik)))
          return(list(jenis = "", peserta = ""))
        r <- daftar_praktik[trimws(as.character(daftar_praktik$Sheet)) == nm, , drop = FALSE]
        if (!nrow(r)) return(list(jenis = "", peserta = ""))
        list(jenis = as.character(r[["Jenis data"]][1]) %||% "",
             peserta = as.character(r$Peserta[1]) %||% "")
      }
      blok_praktik <- if (!is.na(p_praktik) && length(sheets_praktik)) {
        lapply(seq_along(sheets_praktik), function(i) {
          nm <- sheets_praktik[i]
          inf <- info_sheet(nm)
          prv <- tryCatch(as.data.frame(readxl::read_excel(p_praktik, sheet = nm, n_max = 5)),
                          error = function(e) NULL)
          if (is.null(prv) || !ncol(prv)) return(NULL)
          prv <- prv[, seq_len(min(10L, ncol(prv))), drop = FALSE]
          tagList(
            tags$h6(style = "font-weight:700; color:var(--text-primary); margin-top:14px;",
                    paste0(nm,
                           if (nzchar(inf$jenis)) paste0(" \u2014 ", inf$jenis) else "",
                           if (nzchar(inf$peserta)) paste0(" (", inf$peserta, " peserta)") else "")),
            render_sample_table(prv),
            actionButton(ns(paste0("guna_praktik_", i)), "Gunakan Data",
                         class = "btn btn-success btn-sm",
                         style = "margin-bottom:16px;")
          )
        })
      } else {
        list(div(class = "alert alert-warning", style = "font-size:0.88em;",
                 "Berkas data_contoh_semua.xlsx tidak ditemukan pada folder contoh_data aplikasi."))
      }
      
      df_mixed <- data.frame(PG_1 = c(1, 0, 1, 1, 0), PG_2 = c(1, 1, 0, 1, 0), Essai_1 = c(3, 2, 1, 0, 3), Essai_2 = c(2, 3, 1, 2, 0))

      df_mirt  <- data.frame(d1 = c(1, 0, 1, 1, 0), d2 = c(1, 1, 0, 1, 0), d3 = c(0, 1, 1, 0, 0), d4 = c(1, 0, 1, 0, 1), e1 = c(5, 4, 3, 2, 1), e2 = c(4, 4, 2, 3, 1), e3 = c(5, 5, 4, 3, 2))

      showModal(modalDialog(
        title = tagList(
          tags$i(class = "fa-solid fa-book-open", style = "margin-right: 8px; color: #f59e0b;"),
          "Panduan & Contoh Penulisan Data per Model IRT"
        ),
        size = "xl",
        easyClose = TRUE,
        footer = modalButton("Tutup"),
        
        navlistPanel(
          widths = c(3, 9),
          well = FALSE,
          
          # 1. Dikotomus: 1PL / 2PL / 3PL / 4PL memakai contoh data yang sama
          tabPanel(
            title = "Dikotomus (1PL-4PL)",
            div(style = "padding: 10px 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em;",
                    tags$strong("Model Dikotomus 1PL, 2PL, 3PL, dan 4PL memakai format data yang sama:"), tags$br(),
                    "\u2022 Respons bernilai dikotomus (0 = Salah, 1 = Benar); setiap baris 1 peserta, setiap kolom 1 butir soal.", tags$br(),
                    "\u2022 Yang berbeda hanyalah model yang dipakai menganalisisnya: 1PL mengasumsikan daya beda sama (a = 1.0), 2PL mengestimasi daya beda (a) dan kesulitan (b/d) bebas per butir, 3PL menambah parameter tebakan (g/c), dan 4PL menambah parameter kelengahan (u) di asimtot atas."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Data Dikotomus (1PL-4PL):"),
                render_sample_table(df_diko),
                downloadButton(ns("dl_tpl_diko"), "Download Template Excel (1PL-4PL)", class = "btn btn-success btn-sm")
            )
          ),
          
          # 2. Politomus: GRM / PCM / GPCM memakai contoh data yang sama
          tabPanel(
            title = "Politomus (GRM/PCM/GPCM)",
            div(style = "padding: 10px 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em;",
                    tags$strong("Model Politomus GRM, PCM, dan GPCM memakai format data yang sama:"), tags$br(),
                    "\u2022 Data politomus berjenjang dengan skor bertahap (misal 0-3 atau Likert 1-5); contoh pengkodean: 0 = Sangat Tidak Setuju / tidak dijawab, 1 = Tidak Setuju / jawaban sebagian, 2 = Setuju / jawaban mendekati, 3 = Sangat Setuju / jawaban sempurna.", tags$br(),
                    "\u2022 Yang berbeda hanyalah model yang dipakai menganalisisnya: GRM memakai ambang kumulatif, PCM mengasumsikan daya beda sama (a = 1.0, Rasch politomus), dan GPCM mengestimasi daya beda (a) bebas per butir."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Data Politomus (GRM/PCM/GPCM - Skor Bertahap 0-3):"),
                render_sample_table(df_poly),
                downloadButton(ns("dl_tpl_poly"), "Download Template Excel (GRM/PCM/GPCM)", class = "btn btn-success btn-sm")
            )
          ),
          
          # 3. Multidimensional MIRT
          tabPanel(
            title = "Multidimensional MIRT",
            div(style = "padding: 10px 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em; line-height:1.6;",
                    tags$strong("Penulisan Data Kasus Multidimensional MIRT:"), tags$br(),
                    "\u2022 ", tags$strong("Rekomendasi Penamaan Kolom: "), "Memberikan awalan nama huruf yang berbeda untuk setiap dimensi (misal: ", tags$code("d1, d2, d3, d4"), " untuk Dimensi 1 dan ", tags$code("e1, e2, e3, e4, e5"), " untuk Dimensi 2, dst. Atau ", tags$code("A1..An"), " dan ", tags$code("B1..Bn"), ").", tags$br(),
                    "\u2022 ", tags$strong("Keuntungan: "), "Sistem akan mendeteksi kelompok huruf secara ", tags$strong("OTOMATIS"), " dan membuatkan Syntax MIRT di Halaman Konfigurasi.", tags$br(),
                    "\u2022 ", tags$strong("Catatan Penting: "), "Jika nama kolom Anda bernilai standar (misal X1, X2... Xn), ", tags$strong("TETAP BOLEH dan didukung"), ". Hanya saja Anda perlu menuliskan/mengedit syntax MIRT secara manual di textarea Halaman Konfigurasi."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Data Multidimensional MIRT (d1-d4 & e1-e3):"),
                render_sample_table(df_mirt),
                downloadButton(ns("dl_tpl_mirt"), "Download Template Excel (Multidimensional MIRT)", class = "btn btn-success btn-sm")
            )
          ),
          
          # 4. Data Campuran
          tabPanel(
            title = "Data Campuran",
            div(style = "padding: 10px 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em; line-height:1.6;",
                    tags$strong("Data Campuran (Mixed-Format):"), tags$br(),
                    "\u2022 ", tags$strong("Rekomendasi Penamaan Kolom: "), "Memberikan awalan yang membedakan tipe butir (misal ", tags$code("PG_1, PG_2"), " untuk Dikotomus 0/1 dan ", tags$code("Essai_1, Essai_2"), " untuk Politomus).", tags$br(),
                    "\u2022 ", tags$strong("Keuntungan: "), "Sistem akan mendeteksi otomatis rentang butir dikotomus/politomus dan mengisi penempatan butir secara otomatis.", tags$br(),
                    "\u2022 ", tags$strong("Catatan: "), "Jika kolom bernilai standar (misal Q1 s.d Q20), Anda tetap dapat menggunakan model campuran dengan menentukan nomor butir di Halaman Konfigurasi secara manual."),
                tags$h6(style="font-weight:700; color:var(--text-primary);", "Preview Contoh Tabel Data (Campuran Diko + Poly):"),
                render_sample_table(df_mixed),
                downloadButton(ns("dl_tpl_mixed"), "Download Template Excel (Campuran)", class = "btn btn-success btn-sm")
            )
          ),

          # 5. Data Praktik (dari data_contoh_semua.xlsx)
          tabPanel(
            title = "Data Praktik",
            div(style = "padding: 10px 15px;",
                div(class = "alert alert-info", style = "font-size:0.88em; line-height:1.6;",
                    tags$strong("Data Praktik (data_contoh_semua.xlsx):"), tags$br(),
                    "Kumpulan dataset contoh untuk latihan langsung di aplikasi. Pratinjau menampilkan 5 baris pertama (maksimal 10 kolom pertama) tiap dataset; klik ",
                    tags$strong("Gunakan Data"), " untuk memuat dataset tersebut ke halaman Input (kolom id_peserta otomatis diperlakukan sebagai kolom ID, bukan butir)."),
                blok_praktik)
          )
        )
      ))
    })

    # Tombol "Gunakan Data" per dataset praktik: muat sheet terpilih ke
    # halaman Input lewat jalur yang sama seperti unggahan berkas biasa
    # (termasuk penstripan kolom ID/Grup oleh observer kolom_butir).
    sheets_praktik_reg <- praktik_sheets()
    if (length(sheets_praktik_reg)) {
      lapply(seq_along(sheets_praktik_reg), function(i) {
        nm_sheet <- sheets_praktik_reg[i]
        observeEvent(input[[paste0("guna_praktik_", i)]], {
          p <- praktik_path()
          if (is.na(p)) {
            showNotification("Berkas data_contoh_semua.xlsx tidak ditemukan.", type = "error", duration = 5)
            return()
          }
          df <- tryCatch(as.data.frame(readxl::read_excel(p, sheet = nm_sheet)),
                         error = function(e) NULL)
          if (is.null(df)) {
            showNotification(paste0("Gagal membaca sheet ", nm_sheet, "."), type = "error", duration = 5)
            return()
          }
          rv$data_original <- df
          rv$data <- df
          rv$filename <- paste0("Praktik_", nm_sheet, ".xlsx")
          rv$loaded <- TRUE
          rv$log <- c(rv$log, paste0("Data praktik dimuat: ", nm_sheet, " (data_contoh_semua.xlsx)"))
          updateSelectizeInput(session, "kolom_butir",
                               choices = names(df), selected = names(df), server = TRUE)
          updateSelectInput(session, "kolom_grup",
                            choices = c("(Tidak dipilih)" = "", names(df)), selected = "")
          id_sel <- if ("id_peserta" %in% names(df)) "id_peserta" else ""
          updateSelectInput(session, "kolom_id",
                            choices = c("(Tidak dipilih)" = "", names(df)), selected = id_sel)
          update_shared()
          removeModal()
          showNotification(paste0("Data praktik \"", nm_sheet, "\" dimuat. Sesuaikan Jenis Data & Model di halaman Konfigurasi, lalu jalankan estimasi."),
                           type = "message", duration = 6)
        }, ignoreInit = TRUE)
      })
    }

    # Handlers untuk download template excel
    # Satu template dikotomus (1PL-4PL) dan satu template politomus
    # (GRM/PCM/GPCM), memakai data contoh df_diko/df_poly yang sama
    # dengan preview agar isinya terjamin sama.
    output$dl_tpl_diko <- downloadHandler(filename = function() "Template_Dikotomus_1PL-4PL.xlsx", content = function(f) writexl::write_xlsx(df_diko, f))
    output$dl_tpl_poly <- downloadHandler(filename = function() "Template_Politomus_GRM-PCM-GPCM.xlsx", content = function(f) writexl::write_xlsx(df_poly, f))

    output$dl_tpl_mirt  <- downloadHandler(filename = function() "Template_Multidimensional_MIRT.xlsx", content = function(f) writexl::write_xlsx(data.frame(d1=c(1,0,1,1,0), d2=c(1,1,0,1,0), d3=c(0,1,1,0,0), d4=c(1,0,1,0,1), e1=c(5,4,3,2,1), e2=c(4,4,2,3,1), e3=c(5,5,4,3,2)), f))
    output$dl_tpl_mixed <- downloadHandler(filename = function() "Template_Mixed_Format.xlsx", content = function(f) writexl::write_xlsx(data.frame(PG_1=c(1,0,1,1,0), PG_2=c(1,1,0,1,0), Essai_1=c(3,2,1,0,3), Essai_2=c(2,3,1,2,0)), f))
    
  })
}