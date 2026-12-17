# ================================================================
# 3S IRT - mod_welcome.R
# Halaman Beranda: Landing Page Satu Layar (Single-Screen, tanpa scroll)
#
# STRUKTUR (4 baris, semua dalam satu layar):
#   Baris 1  -> [Kartu Identitas 3S (40%)] + [Kartu Tentang Aplikasi (60%)]
#               Info pengembang, email, lisensi GPL>3 berada DI DALAM kartu identitas
#   Baris 2  -> 3 kartu kemampuan (IRT Lengkap / Pendukung & DSS / Viz & Ekspor)
#   Baris 3  -> Alur Kerja Analisis (6 langkah)
#   Baris 4  -> Pilihan Bahasa + Tombol Mulai
# ================================================================

# ================================================================
# UI
# ================================================================
mod_welcome_ui <- function(id) {
  ns <- NS(id)

  # Label bahasa dibangun otomatis dari kamus (mudah ditambah bahasa baru)
  lang_labels <- vapply(
    names(APP_LANGUAGES),
    function(k) paste0(APP_LANGUAGES[[k]]$flag, " ", APP_LANGUAGES[[k]]$name),
    character(1)
  )
  # Urutan: tombol ENGLISH di KIRI (paling depan), Indonesian di kanan
  lang_choices <- stats::setNames(rev(names(APP_LANGUAGES)), unname(rev(lang_labels)))

  tagList(
    div(
      class = "landing",

      # ==========================================
      # BARIS 1: Kartu Identitas 3S (40%) + Tentang Aplikasi (60%)
      # ==========================================
      div(
        class = "landing-row landing-row-top",
        uiOutput(ns("ui_identity_card")),
        uiOutput(ns("ui_about_card"))
      ),

      # ==========================================
      # BARIS 2: Empat kartu kemampuan aplikasi
      # ==========================================
      div(
        class = "landing-row landing-row-caps",
        uiOutput(ns("ui_cap_irt")),
        uiOutput(ns("ui_cap_dss")),
        uiOutput(ns("ui_cap_viz")),
        uiOutput(ns("ui_cap_sesi"))
      ),

      # ==========================================
      # BARIS 3: Alur kerja analisis
      # ==========================================
      uiOutput(ns("ui_workflow")),

      # ==========================================
      # BARIS 4: Pilihan Bahasa + Tombol Mulai
      # ==========================================
      div(
        class = "landing-bar",
        div(
          class = "landing-lang-box",
          tags$i(class = "fa fa-globe"),
          uiOutput(ns("txt_lang_select_title"), inline = TRUE),
          shinyWidgets::radioGroupButtons(
            inputId = ns("pilih_bahasa"),
            label = NULL,
            choices = lang_choices,
            selected = "en",
            status = "primary",
            size = "sm",
            individual = TRUE,
            checkIcon = list(yes = icon("check"))
          )
        ),
        actionButton(
          ns("btn_mulai_top"),
          label = tagList(
            tags$i(class = "fa fa-play-circle"),
            uiOutput(ns("txt_btn_mulai_top"), inline = TRUE)
          ),
          class = "btn btn-primary landing-start-btn"
        )
      )
    )
  )
}

# ================================================================
# SERVER
# ================================================================
mod_welcome_server <- function(id, shared, parent_session) {
  moduleServer(id, function(input, output, session) {

    # ------------------------------------------------
    # Status bahasa aktif (reactive, dipakai bersama modul lain)
    # ------------------------------------------------
    observeEvent(input$pilih_bahasa, {
      req(input$pilih_bahasa)
      shared$lang <- input$pilih_bahasa
    }, ignoreInit = TRUE)

    current_lang <- reactive({
      lang <- shared$lang
      if (is.null(lang) || !lang %in% names(APP_LANGUAGES)) lang <- "en"
      lang
    })

    # ------------------------------------------------
    # Helper render (lokal modul)
    # ------------------------------------------------
    render_check <- function(txt) {
      div(
        class = "lp-item",
        tags$i(class = "fa fa-check lp-check"),
        tags$span(txt)
      )
    }

    render_cap_card <- function(icon, color, title, items, note = NULL) {
      div(
        class = "landing-card",
        div(
          class = "landing-card-head",
          div(
            class = "landing-icon-badge",
            style = paste0("background:", color, ";"),
            tags$i(class = icon)
          ),
          tags$span(title)
        ),
        div(class = "landing-card-body", lapply(items, render_check)),
        if (!is.null(note)) div(class = "lp-card-note", note)
      )
    }

    render_flow_step <- function(num, label) {
      div(
        class = "landing-flow-step",
        span(class = "landing-flow-num", num),
        span(class = "landing-flow-label", label)
      )
    }

    # Meta di dalam kartu identitas: ikon + label kecil + nilai
    render_meta <- function(icon, label, value, value_class = NULL, tip = NULL) {
      div(
        class = "lp-meta",
        div(
          class = "lp-meta-icon",
          tags$i(class = icon, title = tip)
        ),
        div(
          class = "lp-meta-text",
          div(class = "lp-meta-label", label),
          div(
            class = paste("lp-meta-value", value_class),
            title = tip,
            value
          )
        )
      )
    }

    # ------------------------------------------------
    # Kartu identitas 3S (baris 1, kolom kiri = 40% lebar)
    # Berisi: logo 3S, judul + versi, nama panjang, tagline,
    #         pengembang, email, lisensi GPL>3
    # ------------------------------------------------
    output$ui_identity_card <- renderUI({
      l <- current_lang()
      div(
        class = "landing-card landing-card-identity",

        # Kepala: logo + nama + versi
        div(
          class = "id-head",
          tags$img(src = APP_LOGO_SRC, class = "landing-logo", alt = "Logo",
                   style = "object-fit: contain; padding: 3px; background: transparent !important; box-shadow: none !important;"),
          div(
            class = "id-head-text",
            div(
              class = "landing-title",
              "IRTcompass",
              tags$span(class = "landing-version", paste0(
                "v",
                tryCatch(as.character(packageVersion("irtcompass")),
                         error = function(e) "0.1.0")
              ))
            ),
            div(class = "landing-subtitle", tr("app_subtitle", l))
          )
        ),

        # Meta: pengembang, kontak pengembang pertama, lisensi
        # (ORCID tidak ditampilkan di tampilan aplikasi)
        div(
          class = "id-meta",
          render_meta(
            icon  = "fa fa-user-tie",
            label = tr("meta_built_by", l),
            value = tr("dev_name", l)
          ),
          render_meta(
            icon  = "fa fa-envelope",
            label = tr("meta_contact", l),
            value = tags$a(href = "mailto:haripurnomosusanto@gmail.com",
                           style = "color:inherit;", "haripurnomosusanto@gmail.com"),
            value_class = "lp-meta-mail",
            tip   = tr("contact_title", l)
          ),
          render_meta(
            icon  = "fa fa-shield-alt",
            label = tr("meta_license", l),
            value = tr("license_badge", l),
            value_class = "lp-meta-lic",
            tip   = tr("license_desc", l)
          )
        )
      )
    })

    # ------------------------------------------------
    # Kartu tentang aplikasi (baris 1, kolom kanan = 60% lebar)
    # ------------------------------------------------
    output$ui_about_card <- renderUI({
      l <- current_lang()
      div(
        class = "landing-card landing-card-about",
        div(
          class = "landing-card-head",
          div(
            class = "landing-icon-badge",
            style = "background:linear-gradient(135deg,#6366F1,#8B5CF6);",
            tags$i(class = "fa fa-info-circle")
          ),
          tags$span(tr("about_title", l))
        ),
        div(
          class = "landing-card-body",
          div(class = "landing-about-lead", tr("about_desc1", l)),
          div(class = "landing-about-lead", tr("about_desc2", l)),
          div(class = "landing-about-lead", tr("about_desc3", l)),
          div(class = "landing-about-lead", tr("about_desc4", l))
        )
      )
    })

    # ------------------------------------------------
    # Label bahasa & tombol mulai (baris 4)
    # ------------------------------------------------
    output$txt_lang_select_title <- renderUI({
      tr("lang_select_title", current_lang())
    })

    output$txt_btn_mulai_top <- renderUI({
      tr("btn_start", current_lang())
    })

    # ------------------------------------------------
    # Kemampuan aplikasi
    # ------------------------------------------------
    output$ui_cap_irt <- renderUI({
      l <- current_lang()
      render_cap_card(
        icon  = "fa fa-layer-group",
        color = "linear-gradient(135deg,#6366F1,#8B5CF6)",
        title = tr("cap_irt_title", l),
        items = tr("cap_irt_items", l),
        note  = tr("cap_irt_note", l)
      )
    })

    output$ui_cap_dss <- renderUI({
      l <- current_lang()
      render_cap_card(
        icon  = "fa fa-sliders",
        color = "linear-gradient(135deg,#06B6D4,#3B82F6)",
        title = tr("cap_dss_title", l),
        items = tr("cap_dss_items", l)
      )
    })

    output$ui_cap_viz <- renderUI({
      l <- current_lang()
      render_cap_card(
        icon  = "fa fa-chart-area",
        color = "linear-gradient(135deg,#10B981,#14B8A6)",
        title = tr("cap_viz_title", l),
        items = tr("cap_viz_items", l)
      )
    })

    output$ui_cap_sesi <- renderUI({
      l <- current_lang()
      render_cap_card(
        icon  = "fa fa-floppy-disk",
        color = "linear-gradient(135deg,#F59E0B,#EF4444)",
        title = tr("cap_sesi_title", l),
        items = tr("cap_sesi_items", l)
      )
    })

    # ------------------------------------------------
    # Alur kerja analisis
    # ------------------------------------------------
    output$ui_workflow <- renderUI({
      l <- current_lang()
      steps <- lapply(1:6, function(i) {
        list(
          render_flow_step(i, tr(paste0("step", i), l)),
          if (i < 6) tags$i(class = "fa fa-chevron-right landing-flow-arrow")
        )
      })
      div(
        class = "landing-flow-row",
        div(
          class = "landing-flow-title",
          tags$i(class = "fa fa-route"),
          tr("workflow_title", l)
        ),
        div(class = "landing-flow", steps)
      )
    })

    # ------------------------------------------------
    # Navigasi: tombol mulai -> Input Data
    # ------------------------------------------------
    observeEvent(input$btn_mulai_top, {
      updateTabsetPanel(
        session = parent_session,
        inputId = "main_nav",
        selected = "tab_input"
      )
    })

  })
}


