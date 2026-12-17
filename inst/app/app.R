# ================================================================
# 3S IRT - Software Statistika Sederhana Series Item Response Theory
# app.R - SIDEBAR ICON NAVIGATION STYLE
# ================================================================

# ================================================================
# LOAD GLOBAL
# ================================================================
source("global.R")

# ================================================================
# LOAD MODULES
# ================================================================
source("R/mod_welcome.R")
source("R/mod_input_data.R")
source("R/mod_konfigurasi.R")
source("R/mod_evaluasi.R")
source("R/pdf_report.R")
source("R/mod_hasil.R")
source("R/mod_penskoran.R")
source("R/mod_dif.R")
source("R/mod_tentang.R")
source("R/mod_referensi.R")

# ================================================================
# UI
# ================================================================
ui <- page_navbar(
  title = "",
  id = "main_nav",
  theme = app_theme,
  fillable = TRUE,
  navbar_options = navbar_options(bg = "#1e1e2e"),

  header = tagList(
    shinyjs::useShinyjs(),

    tags$head(
      # --- Jembatan i18n: terjemahan teks statis via JS (DOM walker) ---
      i18n_bridge_ui(),

      tags$link(
        href = "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:wght@300;400;500;600;700&family=IBM+Plex+Mono:wght@400;500&display=swap",
        rel = "stylesheet"
      ),
      tags$link(
        href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css",
        rel = "stylesheet"
      ),

      tags$style(HTML('
        /* ============================================= */
        /* 3S IRT — SCIENTIFIC SOFTWARE THEME            */
        /* Style: Opera Mini sidebar navigation          */
        /* ============================================= */

        :root {
          --font-main: "IBM Plex Sans", -apple-system, sans-serif;
          --font-mono: "IBM Plex Mono", monospace;

          --bg-app: #f5f5f5;
          --bg-panel: #ffffff;
          --bg-sidebar: #fafafa;
          --bg-header: #1e1e2e;
          --bg-section: #f9f9fb;
          --bg-input: #ffffff;

          --border-light: #e5e7eb;
          --border-medium: #d1d5db;
          --border-focus: #4a90d9;

          --text-primary: #1a1a2e;
          --text-secondary: #4a4a6a;
          --text-muted: #8b8ba0;
          --text-label: #2d2d4a;

          --accent: #4a90d9;
          --accent-hover: #3a7bc8;
          --accent-light: #e8f0fe;
          --success: #34a853;
          --success-light: #e6f4ea;
          --warning: #ea8600;
          --warning-light: #fef7e0;
          --danger: #d93025;
          --danger-light: #fce8e6;
          --info: #4a90d9;
          --info-light: #e8f0fe;

          --shadow-card: 0 1px 3px rgba(0,0,0,0.08);
          --shadow-card-hover: 0 2px 8px rgba(0,0,0,0.12);
          --shadow-panel: 0 1px 2px rgba(0,0,0,0.06);

          --radius: 6px;
          --radius-lg: 8px;

          --sidebar-w: 64px;
        }

        /* --- DARK MODE --- */

        /* --- DARK MODE --- */
        .dark-mode {
          --bg-app: #1a1a2e;
          --bg-panel: #16213e;
          --bg-sidebar: #0f0f1a;
          --bg-header: #0f0f1a;
          --bg-section: #1e2a4a;

          --border-light: #2a2a4a;
          --border-medium: #3a3a5a;
          --border-focus: #5ba3e9;

          --text-primary: #e0e0f0;
          --text-secondary: #a0a0c0;
          --text-muted: #7a7a9a;
          --text-label: #c0c0e0;

          --accent: #5ba3e9;
          --accent-hover: #4a90d9;
          --accent-light: #1a2a4a;
          --success: #4ade80;
          --success-light: #1a2e1a;
          --warning: #fbbf24;
          --warning-light: #2e2a1a;
          --danger: #f87171;
          --danger-light: #2e1a1a;
          --info: #5ba3e9;
          --info-light: #1a2a4a;

          --shadow-card: 0 1px 3px rgba(0,0,0,0.3);
          --shadow-card-hover: 0 2px 8px rgba(0,0,0,0.4);
          --shadow-panel: 0 1px 2px rgba(0,0,0,0.2);
        }

        .dark-mode body,
        .dark-mode {
          background: var(--bg-app) !important;
          color: var(--text-primary);
        }

        .dark-mode .sci-sidebar {
          background: var(--bg-sidebar);
          border-right-color: var(--border-light);
        }

        .dark-mode .sci-main {
          background: var(--bg-panel);
        }

        .dark-mode .output-card {
          background: var(--bg-panel);
          border-color: var(--border-medium);
        }

        .dark-mode .output-card-header {
          background: var(--bg-section);
          border-bottom-color: var(--border-light);
          color: var(--text-label);
        }

        .dark-mode .output-card-body {
          background: var(--bg-panel);
        }

        .dark-mode .card {
          background: var(--bg-panel);
          border-color: var(--border-light) !important;
        }

        .dark-mode .card-header {
          background: var(--bg-section) !important;
          border-bottom-color: var(--border-light) !important;
          color: var(--text-label) !important;
        }

        .dark-mode .metric-box {
          background: var(--bg-section);
          border-color: var(--border-light);
        }

        .dark-mode .metric-box .metric-value {
          color: var(--text-primary);
        }

        .dark-mode .form-control,
        .dark-mode .shiny-input-container input[type="text"],
        .dark-mode .shiny-input-container input[type="number"],
        .dark-mode .shiny-input-container select,
        .dark-mode .selectize-input {
          background: var(--bg-section) !important;
          border-color: var(--border-medium) !important;
          color: var(--text-primary) !important;
        }

        /* --- Dark mode: opsi & dropdown select/selectize (fix teks hitam) --- */
        .dark-mode .shiny-input-container select option,
        .dark-mode select option {
          background-color: var(--bg-panel) !important;
          color: var(--text-primary) !important;
        }
        .dark-mode .selectize-dropdown,
        .dark-mode .selectize-dropdown .option {
          background: var(--bg-panel) !important;
          color: var(--text-primary) !important;
          border-color: var(--border-medium) !important;
          text-shadow: none !important;
        }
        .dark-mode .selectize-dropdown .option.active,
        .dark-mode .selectize-dropdown .option:hover {
          background: var(--accent-light) !important;
          color: var(--text-primary) !important;
        }
        .dark-mode .selectize-input > .item,
        .dark-mode .selectize-input > .items > .item {
          background: var(--accent-light) !important;
          color: var(--text-primary) !important;
          border-color: var(--border-medium) !important;
          text-shadow: none !important;
        }

        .dark-mode .control-label,
        .dark-mode .form-label {
          color: var(--text-label) !important;
        }

        .dark-mode .radio label,
        .dark-mode .checkbox label,
        .dark-mode .shiny-input-radiogroup label,
        .dark-mode .shiny-input-checkboxgroup label {
          color: var(--text-secondary);
        }

        .dark-mode table.dataTable thead th {
          background: var(--bg-section) !important;
          color: var(--text-label) !important;
          border-bottom-color: var(--border-medium) !important;
        }

        .dark-mode table.dataTable tbody td {
          color: var(--text-primary);
          border-bottom-color: var(--border-light) !important;
        }

        .dark-mode table.dataTable tbody tr:hover td {
          background: var(--accent-light) !important;
        }

        .dark-mode .dataTables_filter input {
          background: var(--bg-section) !important;
          border-color: var(--border-medium) !important;
          color: var(--text-primary) !important;
        }

        /* --- Dark mode: override Bootstrap 5 table variables --- */
        .dark-mode .table,
        .dark-mode table.dataTable,
        .dark-mode .dt-bootstrap5 .table {
          --bs-table-bg: var(--bg-panel);
          --bs-table-color: var(--text-primary);
          --bs-table-striped-bg: var(--bg-section);
          --bs-table-striped-color: var(--text-primary);
          --bs-table-hover-bg: var(--accent-light);
          --bs-table-hover-color: var(--text-primary);
          --bs-table-border-color: var(--border-light);
          --bs-table-accent-bg: transparent;
          color: var(--text-primary) !important;
          background-color: var(--bg-panel) !important;
        }

        .dark-mode .table > :not(caption) > * > *,
        .dark-mode table.dataTable > :not(caption) > * > * {
          background-color: var(--bs-table-bg);
          color: var(--bs-table-color);
          border-bottom-color: var(--bs-table-border-color);
          box-shadow: none;
        }

        .dark-mode .table thead th,
        .dark-mode .table thead td,
        .dark-mode table.dataTable thead th,
        .dark-mode table.dataTable thead td {
          background-color: var(--bg-section) !important;
          color: var(--text-label) !important;
          border-bottom-color: var(--border-medium) !important;
        }

        .dark-mode .table-striped > tbody > tr:nth-of-type(odd) > *,
        .dark-mode table.dataTable.stripe > tbody > tr.odd > *,
        .dark-mode table.dataTable > tbody > tr.odd > * {
          --bs-table-bg-type: var(--bg-section);
          background-color: var(--bg-section) !important;
          color: var(--text-primary) !important;
        }

        .dark-mode .table-hover > tbody > tr:hover > *,
        .dark-mode table.dataTable.hover > tbody > tr:hover > *,
        .dark-mode table.dataTable > tbody > tr:hover > * {
          --bs-table-bg-state: var(--accent-light);
          background-color: var(--accent-light) !important;
          color: var(--text-primary) !important;
        }

        /* --- Dark mode: DataTables widgets --- */
        .dark-mode .dataTables_wrapper {
          color: var(--text-primary);
        }
        .dark-mode .dataTables_wrapper .dataTables_info,
        .dark-mode .dataTables_wrapper .dataTables_length,
        .dark-mode .dataTables_wrapper .dataTables_filter,
        .dark-mode .dataTables_wrapper .dataTables_processing,
        .dark-mode .dataTables_wrapper label {
          color: var(--text-muted) !important;
        }
        .dark-mode .dataTables_wrapper .dataTables_length select {
          background: var(--bg-section) !important;
          color: var(--text-primary) !important;
          border-color: var(--border-medium) !important;
        }
        .dark-mode .dataTables_wrapper .dataTables_filter input,
        .dark-mode .dataTables_wrapper input[type="search"] {
          background: var(--bg-section) !important;
          color: var(--text-primary) !important;
          border: 1px solid var(--border-medium) !important;
        }
        .dark-mode .dataTables_wrapper .table-bordered,
        .dark-mode .dataTables_wrapper .dataTable th,
        .dark-mode .dataTables_wrapper .dataTable td {
          border-color: var(--border-light) !important;
        }

        /* --- Dark mode: pagination --- */
        .dark-mode .pagination .page-item .page-link {
          background: var(--bg-section);
          color: var(--text-primary);
          border-color: var(--border-medium);
        }
        .dark-mode .pagination .page-item.active .page-link {
          background: var(--accent);
          color: #ffffff;
          border-color: var(--accent);
        }
        .dark-mode .pagination .page-item.disabled .page-link {
          background: var(--bg-panel);
          color: var(--text-muted);
          border-color: var(--border-light);
        }
        .dark-mode .pagination .page-link:hover {
          background: var(--accent-light);
          color: var(--text-primary);
        }

        /* --- Dark mode: Bootstrap alerts (fallback) --- */
        .dark-mode .alert {
          border-color: var(--border-light);
          /* Teks Bootstrap .alert-light dsb. terkunci gelap; paksa teks & latar
             mengikuti tema agar isi kartu interpretasi tidak hilang di mode gelap */
          color: var(--text-primary) !important;
          background: var(--bg-panel) !important;
        }
        .dark-mode .alert .badge,
        .dark-mode .alert strong {
          color: inherit;
        }

        /* --- Dark mode: metric box --- */
        .dark-mode .metric-box .metric-label {
          color: var(--text-muted);
        }

        .dark-mode .section-title {
          color: var(--text-primary);
          border-bottom-color: var(--accent);
        }

        .dark-mode .sci-section-title {
          color: var(--text-muted);
          border-bottom-color: var(--border-light);
        }

        .dark-mode .alert-success {
          background: var(--success-light) !important;
          color: #86efac !important;
        }

        .dark-mode .alert-warning {
          background: var(--warning-light) !important;
          color: #fde68a !important;
        }

        .dark-mode .alert-danger {
          background: var(--danger-light) !important;
          color: #fca5a5 !important;
        }

        .dark-mode .alert-info {
          background: var(--info-light) !important;
          color: #93c5fd !important;
        }

        .dark-mode textarea.form-control {
          background: var(--bg-section) !important;
          color: var(--text-primary) !important;
          border-color: var(--border-medium);
        }

        /* Bubble riwayat chat AI: teks kontras dengan latar bubble di kedua
           tema (latar memakai variabel tema, teks diwarisi dari modal terang) */
        .ai-chat-user-bubble { color: #1a2a4a; }
        .ai-chat-ai-bubble { color: #1a1a2e; }
        .dark-mode .ai-chat-user-bubble { color: #eaf2ff !important; }
        .dark-mode .ai-chat-ai-bubble { color: #e0e0f0 !important; }

        /* Placeholder jelas terlihat: abu terang di bg gelap (dark),
           abu tutup standar di background putih (light) */
        textarea.form-control::placeholder {
          color: #9a9ab5;
          opacity: 1;
        }
        .dark-mode textarea.form-control::placeholder {
          color: rgba(224, 224, 240, 0.55);
        }

        .dark-mode .app-footer {
          color: var(--text-muted);
          border-top-color: var(--border-light);
        }

        /* --- GLOBAL --- */
        * { font-family: var(--font-main) !important; }
        code, pre, .code { font-family: var(--font-mono) !important; }

        body {
          background: var(--bg-app) !important;
          color: var(--text-primary);
          font-size: 14px;
          line-height: 1.5;
          -webkit-font-smoothing: antialiased;
        }

        /* --- HIDE DEFAULT NAVBAR --- */
        .navbar { display: none !important; }

        /* --- SIDEBAR NAV (icon-only, tooltip on hover) --- */
        .app-nav-sidebar {
          position: fixed;
          top: 0; left: 0;
          width: var(--sidebar-w);
          height: 100vh;
          background: var(--bg-header);
          /* DEFAULT TERSEMBUNYI: halaman beranda (landing) tampil bersih.
             Sidebar hanya muncul saat pengguna sudah masuk ke modul aplikasi. */
          display: none !important;
          flex-direction: column;
          align-items: center;
          padding: 10px 0;
          z-index: 1100;
          overflow: hidden;
          box-shadow: 2px 0 10px rgba(0,0,0,0.15);
        }

        /* Brand */
        .nav-brand {
          display: flex;
          align-items: center;
          justify-content: center;
          padding: 0 0 12px;
          border-bottom: 1px solid rgba(255,255,255,0.1);
          margin-bottom: 6px;
          width: 100%;
          flex-shrink: 0;
        }

        .nav-brand-badge {
          background: linear-gradient(135deg, #4a90d9 0%, #7c4dff 100%);
          color: #ffffff;
          width: 34px; height: 34px;
          box-sizing: border-box;
          border-radius: 10px;
          font-weight: 800;
          font-size: 0.85em;
          letter-spacing: 0.5px;
          display: flex; align-items: center; justify-content: center;
          box-shadow: 0 4px 10px rgba(0,0,0,0.3);
        }

        /* Nav items container */
        .nav-items {
          display: flex;
          flex-direction: column;
          gap: 2px;
          width: 100%;
          flex: 1;
          overflow-y: auto;
          overflow-x: hidden;
          padding: 4px 6px;
        }

        .nav-items::-webkit-scrollbar { width: 3px; }
        .nav-items::-webkit-scrollbar-thumb { background: rgba(255,255,255,0.15); border-radius: 2px; }

        /* Nav link — emoji only */
        .nav-item-link {
          position: relative;
          display: flex;
          align-items: center;
          justify-content: center;
          padding: 10px 0;
          color: #b0b0c8;
          text-decoration: none;
          border-radius: 6px;
          transition: all 0.15s ease;
          cursor: pointer;
        }

        .nav-emoji {
          font-size: 1.3em;
          line-height: 1;
          filter: grayscale(60%);
          transition: filter 0.15s ease;
        }

        .nav-item-link:hover .nav-emoji,
        .nav-item-link.active .nav-emoji {
          filter: grayscale(0%);
        }

        .nav-item-link:hover {
          background: rgba(255,255,255,0.08);
          color: #ffffff;
        }

        .nav-item-link.active {
          background: rgba(74,144,217,0.2);
          color: #ffffff;
        }

        .nav-item-link.active::before {
          content: "";
          position: absolute;
          left: 0; top: 6px; bottom: 6px;
          width: 3px;
          background: var(--accent);
          border-radius: 0 3px 3px 0;
        }

        /* Tooltip — appears on individual icon hover */
        .nav-item-link .nav-tooltip {
          position: fixed;
          left: calc(var(--sidebar-w) + 6px);
          background: #333;
          color: white;
          padding: 5px 10px;
          border-radius: 4px;
          font-size: 0.82em;
          font-weight: 500;
          white-space: nowrap;
          opacity: 0;
          pointer-events: none;
          transition: opacity 0.12s ease;
          z-index: 9999;
        }

        .nav-item-link .nav-tooltip::before {
          content: "";
          position: absolute;
          left: -4px;
          top: 50%;
          transform: translateY(-50%);
          border: 4px solid transparent;
          border-right-color: #333;
        }

        .nav-item-link:hover .nav-tooltip {
          opacity: 1;
        }

        /* --- LAYOUT: Panel Kiri-Kanan --- */
        .sci-layout {
          display: flex;
          gap: 0;
          min-height: calc(100vh - 10px);
          margin-left: var(--sidebar-w);
        }

        .sci-sidebar {
          width: 320px;
          min-width: 320px;
          max-width: 320px;
          background: var(--bg-sidebar);
          border-right: 1px solid var(--border-light);
          padding: 20px;
          overflow-y: auto;
          max-height: calc(100vh - 10px);
        }

        .sci-main {
          flex: 1;
          background: var(--bg-panel);
          padding: 24px 28px;
          overflow-y: auto;
          max-height: calc(100vh - 10px);
        }

        /* --- SECTION (kartu ringan) --- */
        .sci-section {
          margin-bottom: 14px;
          background: var(--bg-panel);
          border: 1px solid var(--border-light);
          border-radius: var(--radius-lg);
          padding: 12px 12px 14px;
          box-shadow: 0 1px 2px rgba(0,0,0,0.04);
        }

        .sci-section-title {
          font-size: 0.78em;
          font-weight: 700;
          color: var(--text-label);
          text-transform: uppercase;
          letter-spacing: 1px;
          margin-bottom: 12px;
          padding-bottom: 6px;
          border-bottom: 1px solid var(--border-light);
        }

        /* --- CARD --- */
        .card {
          background: var(--bg-panel);
          border: 1px solid var(--border-light) !important;
          border-radius: var(--radius-lg) !important;
          box-shadow: var(--shadow-card);
          margin-bottom: 16px;
          transition: box-shadow 0.15s ease;
        }

        .card:hover {
          box-shadow: var(--shadow-card-hover);
        }

        .card-header {
          background: var(--bg-section) !important;
          border-bottom: 1px solid var(--border-light) !important;
          padding: 12px 16px !important;
          font-weight: 600;
          font-size: 0.9em;
          color: var(--text-label) !important;
        }

        .card-header i {
          color: var(--accent);
          margin-right: 6px;
        }

        .card-body {
          padding: 16px !important;
        }

        /* --- OUTPUT CARD --- */
        .output-card {
          background: var(--bg-panel);
          border: 1.5px solid var(--border-medium);
          border-radius: var(--radius-lg);
          margin-bottom: 16px;
          overflow: hidden;
          box-shadow: var(--shadow-card);
        }

        .output-card-header {
          background: var(--bg-section);
          padding: 10px 16px;
          font-weight: 600;
          font-size: 0.85em;
          color: var(--text-label);
          border-bottom: 1px solid var(--border-light);
          display: flex;
          align-items: center;
          gap: 8px;
        }

        .output-card-body {
          padding: 16px;
        }

        /* --- Bagian evaluasi model: batas antar-section lebih tegas --- */
        .eval-section {
          border: 1px solid var(--border-medium);
          border-left: 6px solid var(--accent);
          box-shadow: 0 3px 12px rgba(0, 0, 0, 0.08);
          margin-bottom: 22px;
        }

        .eval-section .output-card-header {
          padding: 12px 16px;
          background: transparent;
          border-bottom: none;
          font-size: 0.92em;
          letter-spacing: 0.2px;
          color: var(--text-primary);
        }

        .eval-section .output-card-header .section-num {
          display: inline-flex;
          align-items: center;
          justify-content: center;
          width: 24px;
          height: 24px;
          min-width: 24px;
          border-radius: 50%;
          background: var(--accent);
          color: #ffffff;
          font-weight: 800;
          font-size: 0.85em;
        }

        .eval-section .output-card-header .section-title {
          font-weight: 800;
          font-size: 1.02em;
        }

        .eval-section .output-card-body {
          padding: 20px;
        }

        /* --- Stack kartu output: jarak antar kartu seragam & jelas --- */
        .data-stack {
          display: flex;
          flex-direction: column;
          gap: 20px;
        }
        .data-stack > .output-card {
          margin-bottom: 0;
        }

        /* --- METRIC / VALUE BOX --- */
        .metric-box {
          background: var(--bg-section);
          border: 1px solid var(--border-light);
          border-radius: var(--radius);
          padding: 14px 12px;
          text-align: center;
        }

        .metric-box .metric-value {
          font-size: 1.5em;
          font-weight: 700;
          color: var(--text-primary);
          line-height: 1.2;
        }

        .metric-box .metric-label {
          font-size: 0.75em;
          color: var(--text-muted);
          margin-top: 4px;
          font-weight: 500;
          text-transform: uppercase;
          letter-spacing: 0.5px;
        }

        /* --- BUTTONS --- */
        .btn {
          border-radius: var(--radius) !important;
          font-weight: 600 !important;
          font-size: 0.88em !important;
          padding: 8px 16px !important;
          transition: all 0.15s ease !important;
          border: none !important;
          cursor: pointer;
        }

        .btn-primary {
          background: var(--accent) !important;
          color: white !important;
        }
        .btn-primary:hover {
          background: var(--accent-hover) !important;
          box-shadow: 0 2px 6px rgba(74,144,217,0.3);
        }
        .btn-primary:disabled, .btn-primary.disabled {
          background: #b0b0c8 !important;
          cursor: not-allowed;
          box-shadow: none;
        }

        .btn-success {
          background: var(--success) !important;
          color: white !important;
        }
        .btn-success:hover {
          background: #2d9249 !important;
        }

        .btn-warning {
          background: var(--warning) !important;
          color: white !important;
        }
        .btn-warning:hover {
          background: #d17a00 !important;
        }

        .btn-danger {
          background: var(--danger) !important;
          color: white !important;
        }
        .btn-danger:hover {
          background: #c42b1c !important;
        }

        .btn-secondary {
          background: #6b7280 !important;
          color: white !important;
        }
        .btn-secondary:hover {
          background: #5b626e !important;
        }

        .btn-outline-primary {
          background: transparent !important;
          border: 1.5px solid var(--accent) !important;
          color: var(--accent) !important;
        }
        .btn-outline-primary:hover {
          background: var(--accent-light) !important;
        }

        /* --- Tombol bantuan : persegi, transparan, ikon kompas biru --- */
        .btn[title="Bantuan"] {
          width: 28px !important;
          height: 28px !important;
          padding: 0 !important;
          display: inline-flex !important;
          align-items: center;
          justify-content: center;
          border-radius: 6px !important;
          background: transparent !important;
          border: none !important;
          box-shadow: none !important;
          line-height: 1 !important;
          color: #1e3a8a !important;
        }
        .btn[title="Bantuan"] svg {
          width: 17px;
          height: 17px;
          display: block;
        }
        .btn[title="Bantuan"]:hover {
          background: rgba(30,58,138,0.12) !important;
        }

        .btn-sm {
          padding: 5px 10px !important;
          font-size: 0.82em !important;
        }

        .btn-lg {
          padding: 10px 22px !important;
          font-size: 0.92em !important;
        }

        .btn-block {
          width: 100%;
        }

        /* --- ALERTS --- */
        .alert {
          border: none !important;
          border-radius: var(--radius) !important;
          padding: 12px 14px !important;
          font-size: 0.88em;
          line-height: 1.5;
          border-left: 3px solid transparent !important;
        }

        .alert-info {
          background: var(--info-light) !important;
          color: #1a56a0 !important;
          border-left-color: var(--info) !important;
        }
        .alert-success {
          background: var(--success-light) !important;
          color: #1e6e34 !important;
          border-left-color: var(--success) !important;
        }
        .alert-warning {
          background: var(--warning-light) !important;
          color: #8a5200 !important;
          border-left-color: var(--warning) !important;
        }
        .alert-danger {
          background: var(--danger-light) !important;
          color: #a52020 !important;
          border-left-color: var(--danger) !important;
        }

        /* --- INPUTS --- */
        .form-control, .shiny-input-container input[type="text"],
        .shiny-input-container input[type="number"],
        .shiny-input-container select, .selectize-input {
          background: var(--bg-input) !important;
          border: 1.5px solid var(--border-medium) !important;
          border-radius: var(--radius) !important;
          padding: 8px 10px !important;
          font-size: 0.88em !important;
          color: var(--text-primary) !important;
          transition: border-color 0.15s ease !important;
        }

        .form-control:focus, .shiny-input-container input:focus,
        .selectize-input.focus {
          border-color: var(--border-focus) !important;
          box-shadow: 0 0 0 2px rgba(74,144,217,0.15) !important;
          outline: none !important;
        }

        .control-label, .form-label {
          font-weight: 600 !important;
          font-size: 0.82em !important;
          color: var(--text-label) !important;
          margin-bottom: 4px !important;
        }

        /* --- FILE INPUT --- */
        .btn-file {
          background: var(--accent) !important;
          border: none !important;
          border-radius: var(--radius) !important;
          color: white !important;
          font-weight: 600 !important;
          font-size: 0.85em !important;
        }

        /* --- RADIO / CHECKBOX --- */
        .radio label, .checkbox label,
        .shiny-input-radiogroup label,
        .shiny-input-checkboxgroup label {
          font-weight: 500;
          font-size: 0.88em;
          color: var(--text-secondary);
          padding: 3px 0;
        }

        .form-check-input {
          border: 1.5px solid var(--border-medium) !important;
          width: 1.1em;
          height: 1.1em;
          margin-top: 0.15em;
        }

        .form-check-input:checked {
          background-color: var(--accent) !important;
          border-color: var(--accent) !important;
        }

        /* --- Radio button: persegi rounded + centang (bukan lingkaran) --- */
        .form-check-input[type="radio"],
        input.shiny-bound-input[type="radio"],
        .shiny-input-radiogroup input[type="radio"] {
          appearance: none;
          -webkit-appearance: none;
          -moz-appearance: none;
          -webkit-print-color-adjust: exact;
          print-color-adjust: exact;
          display: inline-grid !important;
          place-content: center;
          width: 1.15em !important;
          height: 1.15em !important;
          min-width: 1.15em;
          min-height: 1.15em;
          margin-top: 0.15em;
          margin-right: 0.4em;
          border-radius: 5px !important;
          border: 1.5px solid var(--border-medium) !important;
          background-color: var(--bg-panel) !important;
          background-image: none !important;
          color: #ffffff;
          font-size: 0.85em;
          font-weight: 900;
          line-height: 1;
          cursor: pointer;
          transition: background-color 0.15s ease, border-color 0.15s ease, transform 0.1s ease;
          vertical-align: middle;
        }
        .form-check-input[type="radio"]:hover,
        .shiny-input-radiogroup input[type="radio"]:hover {
          border-color: var(--accent) !important;
        }
        .form-check-input[type="radio"]:active,
        .shiny-input-radiogroup input[type="radio"]:active {
          transform: scale(0.94);
        }
        .form-check-input[type="radio"]:focus,
        .shiny-input-radiogroup input[type="radio"]:focus {
          outline: none;
          box-shadow: 0 0 0 2px var(--accent-light) !important;
          border-color: var(--accent) !important;
        }
        .form-check-input[type="radio"]:checked,
        .shiny-input-radiogroup input[type="radio"]:checked {
          background-color: var(--accent) !important;
          border-color: var(--accent) !important;
          background-image: none !important;
        }
        .form-check-input[type="radio"]:checked::after,
        .shiny-input-radiogroup input[type="radio"]:checked::after {
          content: "✓";
          display: block;
          color: #ffffff;
          font-size: 0.9em;
          font-weight: 900;
          line-height: 1;
        }
        .form-check-input[type="radio"]:disabled,
        .shiny-input-radiogroup input[type="radio"]:disabled {
          opacity: 0.55;
          cursor: not-allowed;
        }

        /* --- TABLE --- */
        table.dataTable {
          border-collapse: collapse !important;
          font-size: 0.88em;
        }

        table.dataTable thead th {
          background: var(--bg-section) !important;
          color: var(--text-label) !important;
          font-weight: 600;
          font-size: 0.82em;
          padding: 10px 12px !important;
          border-bottom: 2px solid var(--border-medium) !important;
          text-transform: uppercase;
          letter-spacing: 0.3px;
        }

        table.dataTable tbody td {
          padding: 8px 12px !important;
          border-bottom: 1px solid #f0f0f5 !important;
          color: var(--text-primary);
        }

        table.dataTable tbody tr:hover td {
          background: var(--accent-light) !important;
        }

        .dataTables_filter input {
          border: 1.5px solid var(--border-medium) !important;
          border-radius: var(--radius) !important;
          padding: 6px 10px !important;
          font-size: 0.88em !important;
        }

        .dataTables_filter input:focus {
          border-color: var(--accent) !important;
          box-shadow: 0 0 0 2px rgba(74,144,217,0.15) !important;
        }

        .dataTables_info {
          font-size: 0.8em;
          color: var(--text-muted);
        }

        .dataTables_paginate .paginate_button {
          border-radius: var(--radius) !important;
          font-size: 0.85em;
        }

        .dataTables_paginate .paginate_button.current {
          background: var(--accent) !important;
          color: white !important;
          border: none !important;
        }

        /* --- STATUS BADGE --- */
        .status-badge {
          display: inline-block;
          padding: 3px 10px;
          border-radius: 4px;
          font-size: 0.78em;
          font-weight: 600;
        }
        .badge-fit {
          background: var(--success-light);
          color: #1e6e34;
        }
        .badge-misfit {
          background: var(--danger-light);
          color: #a52020;
        }
        .badge-info {
          background: var(--info-light);
          color: #1a56a0;
        }
        .badge-warning {
          background: var(--warning-light);
          color: #8a5200;
        }

        /* --- SECTION TITLE --- */
        .section-title {
          font-size: 1.15em;
          font-weight: 700;
          color: var(--text-primary);
          margin-bottom: 16px;
          padding-bottom: 8px;
          border-bottom: 2px solid var(--accent);
          display: flex;
          align-items: center;
          gap: 8px;
        }

        .section-title i { color: var(--accent); }

        /* --- Navigasi cepat halaman Hasil Analisis --- */
        .hasil-nav {
          display: flex;
          flex-wrap: wrap;
          gap: 6px;
          justify-content: flex-end;
          margin-left: auto;
        }

        .hasil-nav .btn {
          font-size: 0.72em;
          font-weight: 600;
          padding: 4px 10px;
          white-space: nowrap;
        }

        .hasil-target {
          scroll-margin-top: 80px;
        }

        .hasil-flash {
          outline: 3px solid var(--accent);
          outline-offset: 3px;
        }

        /* --- WELCOME PAGE --- */
        .welcome-title {
          font-size: 3em;
          font-weight: 800;
          color: var(--accent);
          letter-spacing: -1px;
        }

        .welcome-subtitle {
          font-size: 1em;
          color: var(--text-muted);
          font-weight: 400;
          margin-bottom: 16px;
          letter-spacing: 0.5px;
        }

        .welcome-slogan {
          font-size: 0.92em;
          color: var(--text-secondary);
          font-style: italic;
          padding: 12px 20px;
          background: var(--bg-section);
          border-radius: var(--radius);
          border-left: 3px solid var(--accent);
          margin-bottom: 24px;
        }

        /* --- FEATURE CARD --- */
        .feature-card {
          background: var(--bg-panel);
          border: 1px solid var(--border-light);
          border-radius: var(--radius-lg);
          padding: 20px;
          text-align: center;
          transition: box-shadow 0.15s ease, transform 0.15s ease;
          height: 100%;
        }

        .feature-card:hover {
          box-shadow: var(--shadow-card-hover);
          transform: translateY(-2px);
        }

        .feature-icon { font-size: 2em; margin-bottom: 10px; }
        .feature-title {
          font-weight: 700;
          color: var(--text-primary);
          margin-bottom: 8px;
          font-size: 0.95em;
        }
        .feature-desc {
          color: var(--text-muted);
          font-size: 0.82em;
          line-height: 1.5;
        }

        /* --- SEPARATOR --- */
        .separator {
          height: 1px;
          background: var(--border-light);
          margin: 28px 0;
        }

        /* --- DEV CARD --- */
        .dev-card { text-align: center; padding: 16px; }
        .dev-name {
          font-weight: 700;
          color: var(--text-primary);
          font-size: 0.95em;
        }

        /* --- FOOTER --- */
        .app-footer {
          text-align: center;
          padding: 16px;
          color: var(--text-muted);
          font-size: 0.78em;
          margin-top: 32px;
          border-top: 1px solid var(--border-light);
        }

        /* --- TEXTAREA --- */
        textarea.form-control {
          font-family: var(--font-mono) !important;
          font-size: 0.85em !important;
          line-height: 1.5 !important;
        }

        /* --- SWITCH --- */
        .bootstrap-switch {
          border-radius: 12px !important;
        }

        /* --- SCROLLBAR --- */
        ::-webkit-scrollbar { width: 6px; height: 6px; }
        ::-webkit-scrollbar-track { background: transparent; }
        ::-webkit-scrollbar-thumb { background: #d1d5db; border-radius: 3px; }
        ::-webkit-scrollbar-thumb:hover { background: #9ca3af; }

        /* --- NOTIFICATION --- */
        .shiny-notification {
          border-radius: var(--radius) !important;
          border: none !important;
          box-shadow: 0 4px 12px rgba(0,0,0,0.15) !important;
          font-size: 0.88em;
        }

        /* --- PROGRESS --- */
        .progress {
          border-radius: 4px;
          background: #e5e7eb;
          height: 6px;
        }
        .progress-bar {
          background: var(--accent);
          border-radius: 4px;
        }

        /* --- TAB CONTENT --- */
        .tab-content { padding-top: 0; }

        /* ============================================= */
        /* LANDING PAGE (SATU LAYAR / SINGLE SCREEN)     */
        /* ============================================= */
        html { height: 100%; }
        body { height: 100%; }

        /* Panel beranda: penuh layar, tanpa padding bawaan bslib */
        .tab-pane[data-value="tab_welcome"] {
          height: 100%;
          padding: 0 !important;
          gap: 0 !important;
          overflow: hidden !important;
        }

        .landing {
          height: 100%;
          max-height: 100vh;
          margin-left: 0;
          padding: 16px 22px;
          display: flex;
          flex-direction: column;
          justify-content: center;
          gap: 14px;
          box-sizing: border-box;
          overflow: hidden;
          background:
            radial-gradient(ellipse 60% 50% at 8% 0%, rgba(99,102,241,0.13), rgba(99,102,241,0) 60%),
            radial-gradient(ellipse 55% 50% at 95% 5%, rgba(6,182,212,0.10), rgba(6,182,212,0) 60%),
            radial-gradient(ellipse 60% 55% at 50% 100%, rgba(139,92,246,0.10), rgba(139,92,246,0) 65%),
            var(--bg-app);
        }

        /* --- BARIS --- */
        .landing-row {
          flex: 0 1 auto;
          display: grid;
          gap: 14px;
          align-items: stretch;
          min-height: 0;
        }

        /* Baris 1: kartu identitas (sedikit lebih lebar) + kartu tentang 2/3 */
        .landing-row-top { grid-template-columns: 2fr 3fr; }

        /* Baris 2: empat kartu kemampuan sama lebar, satu baris penuh */
        .landing-row-caps { grid-template-columns: repeat(4, 1fr); }

        .landing-row > div { min-width: 0; }

        /* --- KARTU --- */
        .landing-card {
          height: 100%;
          box-sizing: border-box;
          display: flex;
          flex-direction: column;
          background: var(--bg-panel);
          border: 1px solid var(--border-light);
          border-radius: 16px;
          padding: 14px 16px;
          box-shadow: 0 1px 2px rgba(16,24,40,0.04), 0 10px 24px -14px rgba(16,24,40,0.22);
          transition: box-shadow 0.18s ease, transform 0.18s ease;
          overflow: hidden;
        }

        .dark-mode .landing-card {
          box-shadow: 0 1px 2px rgba(0,0,0,0.30), 0 12px 28px -16px rgba(0,0,0,0.70);
        }

        .landing-card:hover {
          box-shadow: 0 2px 4px rgba(16,24,40,0.05), 0 18px 34px -18px rgba(99,102,241,0.34);
          transform: translateY(-2px);
        }

        .landing-card-head {
          flex: 0 0 auto;
          display: flex; align-items: center; gap: 11px;
          font-size: 1.12em;
          font-weight: 700;
          color: var(--text-primary);
          padding-bottom: 10px;
          margin-bottom: 10px;
          border-bottom: 1px solid var(--border-light);
          letter-spacing: -0.1px;
        }

        .landing-icon-badge {
          flex: 0 0 34px;
          width: 34px; height: 34px;
          border-radius: 11px;
          color: #ffffff;
          font-size: 1.00em;
          display: flex; align-items: center; justify-content: center;
          box-shadow: 0 4px 10px -3px rgba(99,102,241,0.55);
        }

        /* Body kartu dibuat lebih besar & lega */
        .landing-card-body {
          font-size: 1.00em;
          line-height: 1.75;
          color: var(--text-secondary);
          overflow: hidden;
        }

        .landing-card-body p { margin: 0 0 12px 0; }

        .landing-card-about .landing-card-body {
          font-size: 1.02em;
          line-height: 1.85;
          overflow-y: auto;
        }

        .landing-about-lead { text-align: justify; }

        .landing-about-ref {
          margin-top: 10px;
          padding-top: 8px;
          border-top: 1px dashed var(--border-medium);
          font-size: 0.86em;
          line-height: 1.6;
          color: var(--text-muted);
          text-align: justify;
        }

        .landing-about-ref a {
          color: var(--accent);
          font-weight: 600;
          text-decoration: none;
        }

        .landing-about-ref a:hover { text-decoration: underline; }

        /* --- KARTU IDENTITAS 3S (kiri atas) --- */
        .landing-card-identity {
          background:
            linear-gradient(160deg, rgba(99,102,241,0.07) 0%, rgba(139,92,246,0.04) 45%, rgba(255,255,255,0) 75%),
            var(--bg-panel);
        }

        .dark-mode .landing-card-identity {
          background:
            linear-gradient(160deg, rgba(99,102,241,0.18) 0%, rgba(139,92,246,0.08) 45%, rgba(0,0,0,0) 75%),
            var(--bg-panel);
        }

        .id-head {
          display: flex; align-items: center; gap: 14px; min-width: 0;
        }

        .id-head-text { min-width: 0; }

        .landing-logo {
          flex: 0 0 60px;
          width: 60px; height: 60px;
          border-radius: 18px;
          background: linear-gradient(135deg, #6366F1 0%, #8B5CF6 55%, #06B6D4 100%);
          color: #ffffff;
          font-weight: 800;
          font-size: 1.42em;
          letter-spacing: -0.5px;
          display: flex; align-items: center; justify-content: center;
          box-shadow: 0 10px 24px -8px rgba(99,102,241,0.70);
        }

        .landing-title {
          font-size: 2.30em;
          font-weight: 800;
          line-height: 1.08;
          color: var(--text-primary);
          letter-spacing: -0.7px;
        }

        .landing-version {
          font-size: 0.48em;
          font-weight: 700;
          vertical-align: middle;
          color: #6366F1;
          background: rgba(99,102,241,0.10);
          border: 1px solid rgba(99,102,241,0.28);
          padding: 2px 9px;
          border-radius: 20px;
          margin-left: 8px;
          letter-spacing: 0.2px;
        }

        .dark-mode .landing-version {
          color: #a5b4fc;
          background: rgba(99,102,241,0.20);
          border-color: rgba(99,102,241,0.40);
        }

        .landing-subtitle {
          font-size: 0.94em;
          font-weight: 500;
          color: var(--text-secondary);
          margin-top: 5px;
          line-height: 1.38;
        }

        .landing-tagline-box {
          margin-top: 12px;
          padding: 9px 12px;
          border-radius: 12px;
          background: linear-gradient(120deg, rgba(99,102,241,0.09), rgba(6,182,212,0.07));
          border: 1px solid rgba(99,102,241,0.20);
          font-size: 0.82em;
          font-weight: 500;
          font-style: italic;
          line-height: 1.45;
          color: var(--text-secondary);
        }

        /* Meta di dalam kartu identitas */
        .id-meta {
          margin-top: 12px;
          display: flex; flex-direction: column; gap: 7px;
        }

        .lp-meta {
          display: flex; align-items: flex-start; gap: 9px; min-width: 0;
        }

        .lp-meta-icon {
          flex: 0 0 30px;
          width: 30px; height: 30px;
          border-radius: 10px;
          display: flex; align-items: center; justify-content: center;
          font-size: 0.92em;
          color: #6366F1;
          background: rgba(99,102,241,0.10);
        }

        .dark-mode .lp-meta-icon {
          color: #a5b4fc;
          background: rgba(99,102,241,0.20);
        }

        .lp-meta-text { min-width: 0; }

        .lp-meta-label {
          font-size: 0.70em;
          font-weight: 700;
          letter-spacing: 0.5px;
          text-transform: uppercase;
          color: var(--text-muted);
          line-height: 1.25;
        }

        .lp-meta-value {
          font-size: 0.92em;
          font-weight: 600;
          color: var(--text-primary);
          line-height: 1.4;
          word-break: break-word;
        }

        /* Dua email dalam satu baris, dipisah tanda titik dua */
        .lp-meta-mail {
          font-family: var(--font-mono);
          font-size: 0.80em;
          font-weight: 500;
          color: var(--text-secondary);
        }

        .lp-meta-sep {
          margin: 0 7px;
          color: var(--text-muted);
          font-weight: 700;
        }

        /* Nilai lisensi: hanya GPL>3 */
        .lp-meta-lic {
          font-weight: 800;
          letter-spacing: 0.3px;
          color: #6366F1;
        }

        .dark-mode .lp-meta-lic { color: #a5b4fc; }

        /* Catatan kaki pada kartu kemampuan (didorong ke bawah) */
        .lp-card-note {
          margin-top: auto;
          padding-top: 10px;
          border-top: 1px dashed var(--border-medium);
          font-size: 0.80em;
          font-style: italic;
          font-weight: 600;
          line-height: 1.45;
          color: var(--text-muted);
        }

        /* --- DAFTAR PONTEN KEMAMPUAN --- */
        .lp-item {
          display: flex; gap: 9px; margin-bottom: 7px; align-items: flex-start;
        }

        .lp-item:last-child { margin-bottom: 0; }

        .lp-check {
          flex: 0 0 auto;
          width: 19px; height: 19px;
          border-radius: 50%;
          display: flex; align-items: center; justify-content: center;
          font-size: 0.62em;
          color: #ffffff;
          background: linear-gradient(135deg, #10B981, #34D399);
          margin-top: 2px;
          box-shadow: 0 3px 7px -3px rgba(16,185,129,0.80);
        }

        .lp-item > span { min-width: 0; }

        /* --- ALUR KERJA --- */
        .landing-flow-row {
          flex: 0 0 auto;
          display: flex; align-items: center; gap: 14px;
          background: var(--bg-panel);
          border: 1px solid var(--border-light);
          border-radius: 16px;
          padding: 11px 16px;
          box-shadow: 0 1px 2px rgba(16,24,40,0.04), 0 10px 24px -14px rgba(16,24,40,0.22);
        }

        .dark-mode .landing-flow-row {
          box-shadow: 0 1px 2px rgba(0,0,0,0.30), 0 12px 28px -16px rgba(0,0,0,0.70);
        }

        .landing-flow-title {
          flex: 0 0 auto;
          font-size: 0.98em;
          font-weight: 700;
          color: var(--text-label);
          white-space: nowrap;
        }

        .landing-flow-title i { color: #6366F1; margin-right: 6px; }

        .landing-flow {
          flex: 1 1 auto;
          display: flex; align-items: center; gap: 8px; min-width: 0;
        }

        .landing-flow-step {
          flex: 1 1 0;
          min-width: 0;
          display: flex; align-items: center; justify-content: center; gap: 8px;
          background: linear-gradient(135deg, rgba(99,102,241,0.07), rgba(6,182,212,0.05));
          border: 1px solid rgba(99,102,241,0.20);
          border-radius: 22px;
          padding: 8px 11px;
          font-size: 0.94em;
          font-weight: 600;
          color: var(--text-secondary);
          white-space: nowrap;
          overflow: hidden;
        }

        .dark-mode .landing-flow-step {
          background: linear-gradient(135deg, rgba(99,102,241,0.16), rgba(6,182,212,0.10));
          border-color: rgba(99,102,241,0.34);
        }

        .landing-flow-num {
          flex: 0 0 20px;
          width: 20px; height: 20px;
          border-radius: 50%;
          background: linear-gradient(135deg, #6366F1, #8B5CF6);
          color: #ffffff;
          font-size: 0.80em;
          font-weight: 800;
          display: flex; align-items: center; justify-content: center;
        }

        .landing-flow-arrow {
          flex: 0 0 auto; color: var(--text-muted); font-size: 0.72em; opacity: 0.7;
        }

        /* --- BARIS BAWAH: PILIHAN BAHASA + TOMBOL MULAI --- */
        .landing-bar {
          flex: 0 0 auto;
          display: flex; align-items: center; justify-content: space-between; gap: 18px;
          background:
            linear-gradient(120deg, rgba(99,102,241,0.08) 0%, rgba(139,92,246,0.05) 50%, rgba(6,182,212,0.07) 100%),
            var(--bg-panel);
          border: 1px solid var(--border-light);
          border-radius: 16px;
          padding: 11px 18px;
          box-shadow: 0 1px 2px rgba(16,24,40,0.04), 0 10px 24px -14px rgba(16,24,40,0.22);
        }

        .dark-mode .landing-bar {
          background:
            linear-gradient(120deg, rgba(99,102,241,0.16) 0%, rgba(139,92,246,0.08) 50%, rgba(6,182,212,0.12) 100%),
            var(--bg-panel);
          box-shadow: 0 1px 2px rgba(0,0,0,0.30), 0 12px 28px -16px rgba(0,0,0,0.70);
        }

        .landing-lang-box {
          display: flex; align-items: center; gap: 12px;
          min-width: 0; flex-wrap: wrap;
          font-size: 0.98em;
          font-weight: 600;
          color: var(--text-label);
        }

        .landing-lang-box > i.fa-globe {
          color: #6366F1;
          font-size: 1.05em;
        }

        .landing-lang-box .btn-group {
          display: inline-flex; gap: 7px;
        }

        .landing-lang-box .shiny-input-container { margin: 0 !important; width: auto !important; }

        .landing-lang-box .btn-group > .btn {
          padding: 6px 16px !important;
          font-size: 0.94em !important;
          font-weight: 600;
          border-radius: 10px !important;
          margin: 0 !important;
        }

        .landing-start-btn {
          padding: 13px 34px !important;
          font-size: 1.10em !important;
          font-weight: 700;
          border-radius: 12px !important;
          border: none;
          white-space: nowrap;
          background: linear-gradient(135deg, #6366F1 0%, #8B5CF6 55%, #06B6D4 100%) !important;
          box-shadow: 0 10px 22px -8px rgba(99,102,241,0.85);
          transition: transform 0.15s ease, box-shadow 0.15s ease, filter 0.15s ease;
        }

        .landing-start-btn:hover {
          transform: translateY(-2px);
          box-shadow: 0 16px 30px -10px rgba(99,102,241,0.95);
          filter: brightness(1.06);
        }

        .landing-start-btn:active { transform: translateY(0); }

        .landing-start-btn .fa-play-circle { margin-right: 9px; }

        /* --- RESPONSIVE: SIDEBAR SELALU TAMPIL --- */
        @media (max-width: 992px) {
          .sci-layout { margin-left: var(--sidebar-w) !important; flex-direction: column; }
          .sci-sidebar {
            width: 100%; min-width: 100%; max-width: 100%;
            max-height: none;
            border-right: none;
            border-bottom: 1px solid var(--border-light);
          }
          .sci-main { max-height: none; }
        }

        /* --- SIDEBAR: label mini agar navigasi selalu terlihat --- */
        .nav-item-link {
          flex-direction: column;
          gap: 2px;
          padding: 7px 0 5px 0;
        }

        .nav-mini-label {
          font-size: 0.56em;
          line-height: 1;
          letter-spacing: 0.2px;
          text-transform: uppercase;
          color: #8f8fae;
        }

        .nav-item-link:hover .nav-mini-label,
        .nav-item-link.active .nav-mini-label { color: #ffffff; }

        .app-nav-sidebar { z-index: 2000; }

        /* --- SIDEBAR HANYA TAMPIL DI DALAM APLIKASI --- */
        /* Default: disembunyikan (lihat aturan .app-nav-sidebar di atas).
           Sidebar tampil HANYA saat panel aktif BUKAN halaman beranda. */
        body.in-app .app-nav-sidebar { display: flex !important; }

        /* Fallback CSS murni (tanpa JS): tampilkan sidebar saat panel aktif
           selain tab_welcome. Src=with query tidak interfere. */
        .container-fluid:has(> .tab-content > .tab-pane.active:not([data-value="tab_welcome"])) > .app-nav-sidebar {
          display: flex !important;
        }

        /* Saat sidebar tersembunyi, area konten melebar penuh (tanpa offset). */
        body:not(.in-app) .sci-layout { margin-left: 0 !important; }

        /* --- RESPONSIVE LANDING --- */
        @media (max-width: 1500px) {
          .landing-title { font-size: 1.78em; }
          .landing-card-body { font-size: 0.94em; line-height: 1.68; }
          .landing-card-about .landing-card-body { font-size: 0.96em; line-height: 1.76; }
          .landing-flow-step { font-size: 0.86em; }
          .landing-logo { flex-basis: 56px; width: 56px; height: 56px; font-size: 1.32em; }
          .lp-meta-value { font-size: 0.86em; }
        }

        @media (max-width: 1280px) {
          .landing { padding: 12px 14px; gap: 11px; }
          .landing-row { gap: 11px; }
          .landing-card { padding: 12px 13px; }
          .landing-title { font-size: 1.60em; }
          .landing-card-head { font-size: 1.02em; }
          .landing-card-body { font-size: 0.86em; line-height: 1.6; }
          .landing-card-about .landing-card-body { font-size: 0.88em; line-height: 1.66; }
          .landing-flow-step { font-size: 0.78em; padding: 6px 8px; }
          .landing-subtitle { font-size: 0.84em; }
          .lp-meta-value { font-size: 0.80em; }
          .landing-start-btn { padding: 10px 22px !important; font-size: 1.00em !important; }
        }

        @media (max-width: 1000px) {
          .landing { overflow-y: auto; justify-content: flex-start; }
          .landing-row-top { grid-template-columns: 1fr; }
          .landing-row-caps { grid-template-columns: 1fr; }
        }

        @media (min-width: 1001px) and (max-width: 1400px) {
          .landing-row-caps { grid-template-columns: repeat(2, 1fr); }
        }

        @media (max-height: 780px) {
          .landing { gap: 10px; padding: 11px 16px; }
          .landing-card { padding: 11px 14px; }
          .landing-title { font-size: 1.66em; }
          .landing-card-head { font-size: 1.04em; padding-bottom: 8px; margin-bottom: 8px; }
          .landing-card-body { font-size: 0.86em; line-height: 1.55; }
          .landing-card-about .landing-card-body { font-size: 0.88em; line-height: 1.6; }
          .landing-logo { flex-basis: 50px; width: 50px; height: 50px; font-size: 1.18em; border-radius: 15px; }
          .landing-flow-row { padding: 9px 13px; }
          .landing-bar { padding: 9px 14px; }
          .landing-start-btn { padding: 10px 24px !important; }
        }
      '))
    ),

    # =============================================
    # SIDEBAR NAVIGATION (icon-only)
    # =============================================
    tags$div(
      class = "app-nav-sidebar",
      id = "app_nav_sidebar",

      # Brand
      tags$div(class = "nav-brand",
        tags$span(class = "nav-brand-badge", "IC")
      ),

      # Nav items — ikon + label mini + tooltip
      tags$div(class = "nav-items",
        tags$div(class = "nav-item-link", `data-tab` = "tab_input",
          tags$span(class = "nav-emoji", "\U0001F4C1"),
          tags$span(class = "nav-mini-label", "Input"),
          tags$div(class = "nav-tooltip", "Input Data")),
        tags$div(class = "nav-item-link", `data-tab` = "tab_konfigurasi",
          tags$span(class = "nav-emoji", "\u2699\uFE0F"),
          tags$span(class = "nav-mini-label", "Konfig"),
          tags$div(class = "nav-tooltip", "Konfigurasi Analisis")),
        tags$div(class = "nav-item-link", `data-tab` = "tab_evaluasi",
          tags$span(class = "nav-emoji", "\U0001F9EA"),
          tags$span(class = "nav-mini-label", "Model"),
          tags$div(class = "nav-tooltip", "Pemilihan Model & Pemeriksaan Asumsi")),
        tags$div(class = "nav-item-link", `data-tab` = "tab_hasil",
          tags$span(class = "nav-emoji", "\U0001F4CA"),
          tags$span(class = "nav-mini-label", "Hasil"),
          tags$div(class = "nav-tooltip", "Hasil Analisis")),
        tags$div(class = "nav-item-link", `data-tab` = "tab_penskoran",
          tags$span(class = "nav-emoji", "\U0001F3AF"),
          tags$span(class = "nav-mini-label", "Skor"),
          tags$div(class = "nav-tooltip", "Penskoran")),
        tags$div(class = "nav-item-link", `data-tab` = "tab_dif",
          tags$span(class = "nav-emoji", "\u2696\uFE0F"),
          tags$span(class = "nav-mini-label", "DIF"),
          tags$div(class = "nav-tooltip", "Analisis DIF"))
      ),

      # Tombol Halaman Awal (reset) + Dark/Light mode toggle
      tags$div(
        style = "padding: 6px; border-top: 1px solid rgba(255,255,255,0.1); margin-top: auto;",

        # --- Tombol Pengaturan AI Interpretasi (di atas tombol bahasa) ---
        tags$div(
          class = "nav-item-link",
          id = "ai_settings",
          style = "padding: 8px 0;",
          tags$span(class = "nav-emoji", "\U0001F916"),
          tags$span(class = "nav-mini-label", "AI"),
          tags$div(class = "nav-tooltip", "Pengaturan Mode AI Interpretasi")
        ),

        # --- Tombol ganti bahasa GLOBAL (toggle "en"/"id", seperti Mode Siang/Malam) ---
        tags$div(
          class = "nav-item-link",
          id = "lang_toggle",
          style = "padding: 8px 0;",
          tags$span(class = "nav-emoji", id = "lang_icon", "en"),
          tags$span(class = "nav-mini-label", "Lang"),
          tags$div(class = "nav-tooltip", "Ganti Bahasa / Switch Language")
        ),

        tags$div(
          class = "nav-item-link",
          id = "nav_home_reset",
          style = "padding: 8px 0;",
          tags$span(class = "nav-emoji", "\U0001F3E0"),
          tags$span(class = "nav-mini-label", "Home"),
          tags$div(class = "nav-tooltip", "Home / Kembali ke Halaman Awal (hapus data & hasil)")
        ),
        tags$div(
          class = "nav-item-link",
          id = "theme_toggle",
          style = "padding: 8px 0;",
          tags$span(class = "nav-emoji", id = "theme_icon", "\u2600\uFE0F"),
          tags$span(class = "nav-mini-label", "Mode"),
          tags$div(class = "nav-tooltip", "Mode Siang/Malam")
        ),

        # --- Tombol Halaman Referensi (di bawah tombol Mode) ---
        tags$div(
          class = "nav-item-link",
          `data-tab` = "tab_referensi",
          style = "padding: 8px 0;",
          tags$span(class = "nav-emoji", "\U0001F4DA"),
          tags$span(class = "nav-mini-label", "Ref"),
          tags$div(class = "nav-tooltip", "Referensi (rujukan yang digunakan aplikasi)")
        )
      )
    ),

    # Tab switching JS + Dark mode toggle
    tags$script(HTML("
      $(document).ready(function() {
        var sidebar = document.getElementById('app_nav_sidebar');

        // === SIDEBAR HANYA TAMPIL SETELAH MASUK APLIKASI ===
        // Halaman beranda (landing) tampil bersih tanpa sidebar.
        // Logika: sidebar default disembunyikan oleh CSS; JS hanya menambahkan
        // kelas 'in-app' saat panel aktif bukan tab_welcome.
        function currentTabValue() {
          var pane = document.querySelector('.tab-content > .tab-pane.active');
          var val = pane ? pane.getAttribute('data-value') : null;
          if (val) return val;
          var link = document.querySelector('.nav-link.active');
          return link ? (link.getAttribute('data-value') || link.getAttribute('data-bs-value')) : null;
        }

        function updateAppChrome() {
          var val = currentTabValue();
          if (val && val !== 'tab_welcome') {
            document.body.classList.add('in-app');
          } else {
            document.body.classList.remove('in-app');
          }
        }

        // Jalankan secepat mungkin (sebelum DOM selesai) agar tidak ada kedipan sidebar
        updateAppChrome();
        if (document.readyState === 'loading') {
          document.addEventListener('DOMContentLoaded', updateAppChrome);
        }
        window.addEventListener('load', updateAppChrome);
        setTimeout(updateAppChrome, 0);
        setTimeout(updateAppChrome, 120);

        // Pantau setiap perpindahan tab (termasuk updateTabsetPanel dari R)
        var tabContent = document.querySelector('.tab-content');
        if (tabContent && window.MutationObserver) {
          new MutationObserver(updateAppChrome).observe(tabContent, {
            attributes: true, attributeFilter: ['class'], subtree: true
          });
        }

        // === DARK MODE TOGGLE ===
        var themeIcon = document.getElementById('theme_icon');
        var htmlEl = document.documentElement;

        function setDarkMode(on) {
          if (on) {
            htmlEl.classList.add('dark-mode');
            themeIcon.textContent = '\uD83C\uDF19';
          } else {
            htmlEl.classList.remove('dark-mode');
            themeIcon.textContent = '\u2600\uFE0F';
          }
          localStorage.setItem('3sirt-theme', on ? 'dark' : 'light');
        }

        // Load saved theme — DEFAULT: DARK (mode malam).
        // Hanya pilihan eksplisit 'light' yang menonaktifkannya.
        var saved = localStorage.getItem('3sirt-theme');
        if (saved !== 'light') {
          setDarkMode(true);
        }

        $('#theme_toggle').on('click', function() {
          var isDark = htmlEl.classList.contains('dark-mode');
          setDarkMode(!isDark);
        });

        // === KEMBALI KE HALAMAN AWAL (reset total) ===
        // Reload halaman -> sesi Shiny baru -> data input & hasil analisis bersih.
        $('#nav_home_reset').on('click', function() {
          if (window.confirm('Kembali ke halaman awal? Semua data dan hasil analisis akan dihapus.')) {
            window.location.reload();
          }
        });

        // === GANTI BAHASA (toggle seperti Mode Siang/Malam) ===
        // Label ikon menunjukkan bahasa AKTIF: en / id.
        Shiny.addCustomMessageHandler('3s_lang_btn', function(msg) {
          document.getElementById('lang_icon').textContent = msg.lang;
        });
        $('#lang_toggle').on('click', function() {
          var cur = (window.__3S_I18N && window.__3S_I18N.state.lang) || 'en';
          var next = (cur === 'en') ? 'id' : 'en';
          // Optimistik: label ikon langsung ganti di client (pesan
          // konfirmasi 3s_lang_btn dari server bersifat idempotent).
          document.getElementById('lang_icon').textContent = next;
          Shiny.setInputValue('lang_global', next, {priority: 'event'});
        });

        // === TAB SWITCHING ===
        $(sidebar).on('click', '.nav-item-link', function() {
          if (this.id === 'ai_settings') {
            Shiny.setInputValue('ai_settings', Date.now(), {priority: 'event'});
            return;
          }
          if (this.id === 'theme_toggle' || this.id === 'nav_home_reset' || this.id === 'lang_toggle') return;
          var tabId = $(this).data('tab');

          $(sidebar).find('.nav-item-link').removeClass('active');
          $(this).addClass('active');

          var tabLink = document.querySelector('.nav-link[data-value=\"' + tabId + '\"]');
          if (!tabLink) tabLink = document.querySelector('.nav-link[data-bs-value=\"' + tabId + '\"]');
          if (!tabLink) tabLink = document.getElementById('main_nav-' + tabId);
          if (!tabLink) {
            var allLinks = document.querySelectorAll('.nav-link');
            for (var i = 0; i < allLinks.length; i++) {
              var v = allLinks[i].getAttribute('data-value') || allLinks[i].getAttribute('data-bs-value');
              if (v === tabId) { tabLink = allLinks[i]; break; }
            }
          }

          if (tabLink) {
            if (typeof bootstrap !== 'undefined' && bootstrap.Tab) {
              new bootstrap.Tab(tabLink).show();
            } else {
              tabLink.click();
            }
          }
        });

        $(document).on('shown.bs.tab', function(e) {
          var val = $(e.target).attr('data-value') || $(e.target).attr('data-bs-value');
          if (val) {
            $(sidebar).find('.nav-item-link').removeClass('active');
            $(sidebar).find('.nav-item-link[data-tab=\"' + val + '\"]').addClass('active');
          }
          updateAppChrome();
        });
      });
    "))
  ),

  # --- TABS ---
  nav_panel(
    title = "Beranda",
    value = "tab_welcome",
    mod_welcome_ui("welcome")
  ),
  nav_panel(
    title = "Input Data",
    value = "tab_input",
    mod_input_data_ui("input_data")
  ),
  nav_panel(
    title = "Konfigurasi",
    value = "tab_konfigurasi",
    mod_konfigurasi_ui("konfigurasi")
  ),
  nav_panel(
    title = "Pemilihan Model dan Pemeriksaan Asumsi",
    value = "tab_evaluasi",
    mod_evaluasi_ui("evaluasi")
  ),
  nav_panel(
    title = "Hasil Analisis",
    value = "tab_hasil",
    mod_hasil_ui("hasil")
  ),
  nav_panel(
    title = "Penskoran",
    value = "tab_penskoran",
    mod_penskoran_ui("penskoran")
  ),
  nav_panel(
    title = "Analisis DIF",
    value = "tab_dif",
    mod_dif_ui("dif")
  ),
  nav_panel(
    title = "Tentang",
    value = "tab_tentang",
    mod_tentang_ui("tentang")
  ),
  nav_panel(
    title = "Referensi",
    value = "tab_referensi",
    mod_referensi_ui("referensi")
  )
)

# ================================================================
# SERVER
# ================================================================
server <- function(input, output, session) {

  shared <- reactiveValues(
    # --- Data Dasar ---
    raw_data = NULL, filename = NULL, data_type = NULL,
    n_peserta = NULL, n_butir = NULL, n_missing = NULL, mixed_info = NULL,
    
    # --- Konfigurasi Analisis ---
    jenis_analisis = NULL, jenis_data = NULL, jenis_instrumen = NULL,
    interp = NULL,
    sifat_model = NULL, n_dimensi = NULL, kombinasi_campuran = NULL,
    metode_estimasi = NULL, technical = list(NCYCLES = 500),
    kriteria_model = c("AIC", "BIC", "LogLik"),
    
    # --- Prior ---
    use_prior = FALSE,
    prior_a = c("norm", 1, 1), prior_d = c("norm", 0, 2),
    prior_g = c("beta", 5, 20), prior_u = c("beta", 20, 2),
    
    # --- MIRT & Butir Campuran ---
    model_syntax = NULL, itemtypes_vec = NULL,
    butir_comp1 = NULL, butir_comp2 = NULL, butir_comp3 = NULL,
    
    # --- Output Model ---
    all_models = list(), model_comparison = NULL, recommended_model = NULL,
    active_model_name = NULL, active_model_obj = NULL,
    fit_m2 = FALSE, run_models_tick = NULL,
    estimation_status = list(done = FALSE, n_ok = 0, n_fail = 0),
    generate_results_tick = NULL,
    
    # --- Output Ekstra ---
    item_params = NULL, item_fit = NULL, marginal_rel = NULL,
    theta_estimates = NULL, score_conversion = NULL,
    dif_data = NULL, dif_results = NULL,
    
    # --- Pengaturan Bahasa (i18n) ---
    lang = "en",

    # --- Seed untuk reproduksibilitas estimasi ---
    seed = 12345,

    # --- Mode AI interpretasi (opsional; API key hanya hidup di sesi ini) ---
    ai_mode          = FALSE,
    ai_active        = "gemini",
    ai_famous        = list(),
    ai_custom        = list(),
    ai_interpretasi  = list(),
    ai_chat          = list(),
    ai_connected     = character(0),
    ai_connected_session = character(0),
    ld_masuk_pdf     = TRUE,
    pdf_lampiran_butir = FALSE,
    interp_snapshot  = NULL,
    ai_cfg           = list(model = "-")
  )

  # Muat pengaturan koneksi AI yang tersimpan lokal (ai_settings.rds) agar
  # API key & slot kustom tidak perlu diisi ulang setiap sesi.
  ai_settings_apply(shared)

  mod_welcome_server("welcome", shared = shared, parent_session = session)
  mod_input_data_server("input_data", shared = shared, parent_session = session)
  mod_konfigurasi_server("konfigurasi", shared = shared, parent_session = session)
  mod_evaluasi_server("evaluasi", shared = shared, parent_session = session)
  mod_hasil_server("hasil", shared = shared, parent_session = session)
  mod_penskoran_server("penskoran", shared = shared, parent_session = session)
  mod_dif_server("dif", shared = shared, parent_session = session)
  mod_tentang_server("tentang", shared = shared, parent_session = session)
  mod_referensi_server("referensi", shared = shared, parent_session = session)

  # ================================================
  # PENGATURAN MODE AI INTERPRETASI (tombol robot sidebar)
  # Bilingual: teks ikut bahasa aktif. Provider terkenal dipakai
  # langsung; pilih "Other Provider" untuk memunculkan section
  # provider kustom (multi-slot). API key tidak pernah disimpan:
  # hanya hidup di shared sesi ini (snapshot sesi men-strip-nya).
  # ================================================
  observeEvent(input$ai_settings, {
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    showModal(modalDialog(
      title = tagList(tags$i(class = "fa-solid fa-robot"), " ",
                      tt2("Pengaturan Mode AI Interpretasi", "AI Interpretation Mode Settings")),
      size = "l", easyClose = TRUE, footer = modalButton(tt2("Tutup", "Close")),
      shinyWidgets::switchInput(
        "ai_mode_on", label = NULL,
        value = isTRUE(shared$ai_mode),
        onLabel = "ON", offLabel = "OFF", size = "small",
        onStatus = "success", offStatus = "danger", width = "100%"),
      div(style = "font-size:0.78em; color:var(--text-muted); margin: -4px 0 10px 0;",
          tt2("Mode ON: interpretasi dapat dibuat/digantikan AI; tombol AI & chat muncul di halaman Hasil/Skor/DIF.",
              "ON: interpretations can be generated/replaced by AI; AI & chat buttons appear on the Results/Scoring/DIF pages.")),
      selectInput("ai_active_choice",
                  tt2("Model aktif", "Active model"),
                  choices = local({
                    pr <- ai_providers_irt()
                    fam <- setNames(names(pr), vapply(pr, function(p) p$label, character(1)))
                    c(fam, setNames("other", tt2("Other Provider (kustom)", "Other Provider (custom)")))
                  }),
                  selected = if (grepl("^custom:", shared$ai_active %||% "")) "other"
                             else (shared$ai_active %||% "gemini"),
                  width = "100%"),
      # Panel provider terkenal / section kustom: hanya satu yang tampil.
      uiOutput("ai_famous_panel"),
      uiOutput("ai_custom_section"),
      tags$hr(),
      div(style = "display:flex; gap:8px; align-items:center; flex-wrap:wrap;",
      actionButton("ai_test", tagList(tags$i(class = "fa-solid fa-plug", style = "margin-right:5px;"),
                                      tt2("Tes Koneksi (model aktif)", "Test connection (active model)")),
                   class = "btn btn-outline-primary btn-sm"),
          actionButton("ai_save_qc", tagList(tags$i(class = "fa-solid fa-floppy-disk", style = "margin-right:5px;"),
                                             tt2("Simpan Setting", "Save Settings")),
                        class = "btn btn-success btn-sm")),
      uiOutput("ai_test_out"),
      uiOutput("ai_save_out"),
      tags$hr(),
      tags$div(style = "font-weight:700; font-size:0.85em; margin-bottom:6px;",
               tags$i(class = "fa-solid fa-bolt", style = "margin-right:6px;"),
               tt2("Koneksi Cepat", "Quick Connect")),
      div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:8px;",
          tt2("Provider yang pernah berhasil dikoneksikan (uji koneksi sukses). Klik radio untuk menjadikan provider aktif, atau tekan Koneksikan untuk menghubungkan ulang dan menguji provider tersebut. Tekan Simpan Setting di samping Tes Koneksi agar provider tetap ada di sini pada sesi berikutnya.",
              "Providers that have been successfully connected before (a successful connection test). Click a radio to make that provider active, or press Connect to reconnect and test that provider. Press Save Settings next to Test Connection to keep a provider here in future sessions.")),
      uiOutput("ai_quick_list")
    ))
  })

  # pilihan model aktif: provider terkenal + Other Provider (memunculkan kustom)
  # (dropdown statis di modal; tidak perlu render)

  observeEvent(input$ai_active_choice, {
    v <- input$ai_active_choice
    if (identical(v, "other")) {
      # Other Provider: model aktif tetap slot kustom yang tertandai
      if (!grepl("^custom:", shared$ai_active %||% "")) {
        slots <- shared$ai_custom %||% list()
        if (length(slots)) {
          shared$ai_active <- "custom:1"
        } else {
          shared$ai_active <- NULL
          showNotification(if (identical(current_lang(shared)(), "en"))
                             "No custom provider yet. Fill in the form below, then press Add."
                           else "Belum ada provider kustom. Isi form di bawah lalu tekan Tambah.",
                           type = "warning", duration = 6)
        }
      }
    } else {
      shared$ai_active <- v
    }
  }, ignoreNULL = TRUE)

  # Cache daftar model hasil "Hubungkan" per provider + pesan statusnya.
  ai_models_cache <- reactiveVal(list())
  ai_connect_msg <- reactiveVal(NULL)
  output$ai_f_connect_out <- renderUI({
    msg <- ai_connect_msg()
    if (is.null(msg)) return(NULL)
    cls <- switch(msg$type %||% "", ok = "#28a745", error = "#dc3545", "#6c757d")
    div(style = paste0("color:", cls, "; font-size:0.85em; margin:4px 0 8px 0;"), msg$text)
  })

  # panel provider terkenal; hilang saat Other Provider
  output$ai_famous_panel <- renderUI({
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    act <- shared$ai_active %||% "gemini"
    if (grepl("^custom:", act) || identical(input$ai_active_choice, "other"))
      return(NULL)
    p <- ai_provider_irt(act)
    if (is.null(p)) return(NULL)
    f <- (shared$ai_famous %||% list())[[act]] %||% list()
    # Cara 1 (provider terkenal): isi API Key, tekan Hubungkan, daftar model
    # dari provider muncul untuk dipilih. Sebelum terhubung / bila gagal,
    # nama model tetap dapat diketik manual seperti sebelumnya.
    cached <- (ai_models_cache() %||% list())[[act]] %||% character(0)
    cur_model <- if (nzchar(f$model %||% "")) f$model else p$model
    tagList(
      passwordInput("ai_f_key", "API Key",
                    value = "",
                    placeholder = tt2("Hanya hidup di sesi ini; tidak disimpan",
                                      "Lives only in this session; never stored"),
                    width = "100%"),
      actionButton("ai_f_connect",
                   tagList(tags$i(class = "fa-solid fa-plug", style = "margin-right:5px;"),
                           tt2("Hubungkan & Muat Daftar Model", "Connect & Fetch Model List")),
                   class = "btn btn-outline-primary btn-sm",
                   style = "margin-bottom:8px;"),
      uiOutput("ai_f_connect_out"),
      if (length(cached)) {
        selectInput("ai_f_model_sel", tt2("Pilih model (dari provider)", "Choose model (from provider)"),
                    choices = cached,
                    selected = if (cur_model %in% cached) cur_model else cached[1],
                    width = "100%")
      } else {
        textInput("ai_f_model", tt2("Nama model", "Model name"),
                  value = cur_model, width = "100%")
      },
      div(style = "font-size:0.75em; color:var(--text-muted);",
          if (nzchar(p$key_link %||% "")) tagList(
            if (lang_en) "Get an API key: " else "Dapatkan API key: ",
            tags$a(href = p$key_link, target = "_blank", p$key_link)) else "")
    )
  })

  # Tombol Hubungkan (Cara 1): ambil daftar model dari provider terkenal
  # memakai API key yang sedang diisi, lalu tampilkan sebagai dropdown.
  observeEvent(input$ai_f_connect, {
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    act <- shared$ai_active %||% "gemini"
    if (grepl("^custom:", act) || identical(input$ai_active_choice, "other")) return()
    stored <- (shared$ai_famous %||% list())[[act]] %||% list()
    key_now <- input$ai_f_key %||% ""
    if (!nzchar(key_now)) key_now <- stored$key %||% ""
    base_now <- input$ai_f_base %||% stored$base_url %||% NULL
    if (is.null(base_now) || !nzchar(trimws(base_now))) base_now <- NULL
    if (!nzchar(key_now)) {
      ai_connect_msg(list(type = "error",
                          text = tt2("\u26A0 Isi API Key terlebih dahulu, lalu tekan Hubungkan.",
                                     "\u26A0 Enter the API Key first, then press Connect.")))
      return()
    }
    ai_connect_msg(list(type = "muted",
                        text = tt2("Menghubungkan ke provider\u2026", "Connecting to provider\u2026")))
    r <- ai_fetch_models(act, key_now, base_now)
    if (isTRUE(r$ok)) {
      cache <- ai_models_cache()
      cache[[act]] <- r$models
      ai_models_cache(cache)
      ai_connect_msg(list(type = "ok",
                          text = paste0("\u2705 ", tt2("Terhubung \u2014 ", "Connected \u2014 "),
                                        length(r$models), " ",
                                        tt2("model dimuat. Pilih model pada daftar di bawah.",
                                            "models loaded. Choose a model in the list below."))))
    } else {
      ai_connect_msg(list(type = "error",
                          text = paste0("\u26A0 ", tt2("Gagal memuat daftar model: ", "Failed to load model list: "),
                                        r$message,
                                        tt2(" \u2014 nama model tetap dapat diketik manual seperti biasa.",
                                            " \u2014 the model name can still be typed manually as usual."))))
    }
  })

  observeEvent(list(input$ai_f_model, input$ai_f_model_sel, input$ai_f_key, input$ai_f_base), {
    act <- shared$ai_active %||% "gemini"
    if (grepl("^custom:", act) || identical(input$ai_active_choice, "other")) return()
    model_now <- input$ai_f_model_sel %||% input$ai_f_model
    if (is.null(model_now)) return()
    fam <- shared$ai_famous %||% list()
    fam[[act]] <- list(
      model    = model_now,
      key      = if (is.null(input$ai_f_key) || !nzchar(input$ai_f_key))
                   ((fam[[act]] %||% list())$key %||% "") else input$ai_f_key,
      base_url = input$ai_f_base %||% ""
    )
    shared$ai_famous <- fam
  })

  # SECTION KUSTOM: hanya tampil saat Other Provider dipilih
  output$ai_custom_section <- renderUI({
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    if (!identical(input$ai_active_choice, "other")) return(NULL)
    tagList(
      tags$hr(),
      tags$div(style = "font-weight:700; font-size:0.85em; margin-bottom:6px;",
               tags$i(class = "fa-solid fa-plus", style = "margin-right:6px;"),
               tt2("Provider Kustom (mis. platform gratisan yang tidak terkenal)",
                   "Custom Provider (e.g. lesser-known free-tier platforms)")),
      div(style = "font-size:0.75em; color:var(--text-muted); margin-bottom:8px;",
          tt2("Isi 4 kolom lalu tekan Tambah. Nama provider opsional; Base URL wajib (endpoint OpenAI-compatible); pilih model yang digratiskan provider tersebut.",
              "Fill the 4 fields then press Add. Provider name is optional; Base URL is required (OpenAI-compatible endpoint); choose the model the provider offers for free.")),
      fluidRow(
        column(4, textInput("ai_c_nama",
                            tt2("Nama provider (opsional)", "Provider name (optional)"),
                            value = "")),
        column(8, textInput("ai_c_base", tt2("Base URL", "Base URL"),
                            value = "", placeholder = "https://\u2026/v1")),
        column(6, passwordInput("ai_c_key", "API Key", value = "")),
        column(6, textInput("ai_c_model", tt2("Model", "Model"),
                            value = "", placeholder = tt2("mis. qwen-turbo", "e.g. qwen-turbo")))
      ),
      actionButton("ai_c_add",
                   tagList(tags$i(class = "fa-solid fa-plus", style = "margin-right:5px;"),
                           tt2("Tambah Provider Kustom", "Add Custom Provider")),
                   class = "btn btn-success btn-sm"),
      tags$br(),
      uiOutput("ai_custom_list")
    )
  })

  # tambah provider kustom
  observeEvent(input$ai_c_add, {
    lang_en <- identical(current_lang(shared)(), "en")
    base <- trimws(input$ai_c_base %||% "")
    model <- trimws(input$ai_c_model %||% "")
    if (!nzchar(base) || !nzchar(model)) {
      showNotification(if (lang_en) "Base URL and Model are required for a custom provider."
                       else "Base URL dan Model wajib diisi untuk provider kustom.",
                       type = "warning", duration = 6)
      return()
    }
    slots <- shared$ai_custom %||% list()
    slots[[length(slots) + 1L]] <- list(
      nama = trimws(input$ai_c_nama %||% ""), base_url = base,
      key = input$ai_c_key %||% "", model = model)
    shared$ai_custom <- slots
    shared$ai_active <- paste0("custom:", length(slots))
    showNotification(if (lang_en) "Custom provider added and set as the active model."
                     else "Provider kustom ditambahkan dan dijadikan model aktif.",
                     type = "message", duration = 6)
  })

  # daftar slot kustom (aktifkan / hapus)
  output$ai_custom_list <- renderUI({
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    slots <- shared$ai_custom %||% list()
    if (!length(slots)) return(NULL)
    act <- shared$ai_active
    tagList(lapply(seq_along(slots), function(i) {
      s <- slots[[i]]
      nm <- if (nzchar(s$nama %||% "")) s$nama else paste0(tt2("Kustom", "Custom"), " ", i)
      aktif <- identical(act, paste0("custom:", i))
      div(style = "display:flex; justify-content:space-between; align-items:center; border:1px solid var(--border-light); border-radius:8px; padding:6px 10px; margin-bottom:4px; font-size:0.8em;",
          span(tags$strong(nm), " \u2014 ", s$model, " | ", s$base_url,
               if (aktif) paste0(" \u2705 ", tt2("aktif", "active")) else ""),
          span(
            if (!aktif)
              actionButton(paste0("ai_c_use_", i), tt2("Aktifkan", "Activate"),
                           class = "btn btn-outline-primary btn-sm", style = "margin-right:4px;") else NULL,
            actionButton(paste0("ai_c_del_", i), tags$i(class = "fa-solid fa-trash"),
                         class = "btn btn-outline-danger btn-sm"))
      )
    }))
  })
  for (i in seq_len(8L)) local({
    ii <- i
    observeEvent(input[[paste0("ai_c_use_", ii)]], {
      slots <- shared$ai_custom %||% list()
      if (ii <= length(slots)) shared$ai_active <- paste0("custom:", ii)
    })
    observeEvent(input[[paste0("ai_c_del_", ii)]], {
      slots <- shared$ai_custom %||% list()
      if (ii > length(slots)) return()
      slots[[ii]] <- NULL
      shared$ai_custom <- slots
      if (identical(shared$ai_active, paste0("custom:", ii))) shared$ai_active <- "gemini"
    })
  })

  observeEvent(input$ai_mode_on, {
    shared$ai_mode <- isTRUE(input$ai_mode_on)
  })

  # Tiap perubahan pengaturan koneksi AI langsung ditulis ke berkas lokal
  # ai_settings.rds (di luar snapshot workspace) agar setting tersimpan.
  observe({
    ai_settings_save(shared$ai_famous, shared$ai_custom,
                     shared$ai_active, shared$ai_mode, shared$ai_connected)
  })

  # ---- Koneksi Cepat: satu baris per provider yang PERNAH berhasil ----
  # ---- dikoneksikan (uji koneksi sukses). Selama provider belum pernah ----
  # ---- berhasil diuji, ia tidak tampil di sini sama sekali.            ----
  # Radio di kanan = jadikan provider aktif; tombol Koneksikan di sampingnya
  # = aktifkan provider tsb (mode AI dinyalakan) lalu uji koneksi ke sana.
  ai_quick_status <- reactiveVal(list())

  # Sidik jari slot kustom untuk registri "pernah terkoneksi" (tanpa API key).
  qc_fingerprint <- function(s)
    paste0("custom|", s$nama %||% "", "|", s$base_url %||% "", "|", s$model %||% "")

  # Kunci registri untuk provider aktif (id terkenal / sidik jari slot kustom).
  qc_registry_key <- function(key) {
    if (grepl("^custom:", key %||% "")) {
      idx <- suppressWarnings(as.integer(sub("^custom:", "", key)))
      slots <- shared$ai_custom %||% list()
      if (is.null(idx) || idx < 1L || idx > length(slots)) return(NULL)
      qc_fingerprint(slots[[idx]])
    } else if (!is.null(key) && nzchar(key)) key else NULL
  }

  # Catat provider aktif sebagai pernah-terkoneksi SESI INI (dipanggil HANYA
  # setelah uji koneksi sukses). Belum persisten: baru masuk ai_connected
  # (tersimpan antar sesi) setelah tombol Simpan Setting ditekan.
  qc_register_connected <- function(key) {
    rk <- qc_registry_key(key)
    if (is.null(rk)) return(invisible(NULL))
    cur <- shared$ai_connected_session %||% character(0)
    if (!(rk %in% cur)) shared$ai_connected_session <- c(cur, rk)
    invisible(NULL)
  }

  qc_connect <- function(key) {
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    shared$ai_active <- key
    updateSelectInput(session, "ai_active_choice",
                      selected = if (grepl("^custom:", key)) "other" else key)
    if (!isTRUE(shared$ai_mode)) {
      shared$ai_mode <- TRUE
      shinyWidgets::updateSwitchInput(session, "ai_mode_on", value = TRUE)
    }
    cfg <- ai_resolve_cfg(shared)
    shared$ai_cfg <- cfg %||% list(model = "-")
    st <- ai_quick_status() %||% list()
    st[[key]] <- list(type = "muted",
                      text = tt2("Menghubungkan\u2026", "Connecting\u2026"))
    ai_quick_status(st)
    if (!ai_cfg_ok(shared)) {
      st <- ai_quick_status() %||% list()
      st[[key]] <- list(type = "error",
                        text = tt2("\u26A0 Pengaturan belum lengkap: isi API key dan nama model pada panel di atas.",
                                   "\u26A0 Settings incomplete: enter the API key and model name in the panel above."))
      ai_quick_status(st)
      return(invisible(NULL))
    }
    r <- tryCatch(ai_request_one(cfg, "Reply with exactly: OK", NULL, temperature = 0),
                  error = function(e) list(ok = FALSE, message = conditionMessage(e)))
    if (isTRUE(r$ok)) qc_register_connected(key)
    st <- ai_quick_status() %||% list()
    st[[key]] <- if (isTRUE(r$ok))
      list(type = "ok",
           text = paste0("\u2705 ", tt2("Terhubung", "Connected"),
                         " (", cfg$label, " \u2014 ", cfg$model, ")"))
    else
      list(type = "error", text = paste0("\u26A0 ", r$message))
    ai_quick_status(st)
    invisible(NULL)
  }

  output$ai_quick_list <- renderUI({
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    prov <- ai_providers_irt()
    fam <- shared$ai_famous %||% list()
    cus <- shared$ai_custom %||% list()
    act <- shared$ai_active %||% "gemini"
    stt <- ai_quick_status() %||% list()
    rows <- list()
    add_row <- function(key, label, sub, btn_id, saved = TRUE) {
      aktif <- identical(act, key)
      radio <- if (aktif)
        tags$input(type = "radio", name = "ai_quick_radio", value = key,
                   checked = "checked",
                   style = "width:16px; height:16px; margin:0; cursor:pointer;")
      else
        tags$input(type = "radio", name = "ai_quick_radio", value = key,
                   style = "width:16px; height:16px; margin:0; cursor:pointer;")
      st <- stt[[key]]
      status_div <- if (!is.null(st)) {
        cls <- switch(st$type %||% "", ok = "#28a745", error = "#dc3545", "#6c757d")
        div(style = paste0("color:", cls, "; font-size:0.78em; margin-top:3px;"),
            st$text)
      } else NULL
      rows[[length(rows) + 1L]] <<- div(
        style = "border:1px solid var(--border-light); border-radius:8px; padding:8px 10px; margin-bottom:6px;",
        div(style = "display:flex; align-items:center; gap:10px;",
            span(style = "flex:1; min-width:0;",
                 tags$strong(label),
                 if (nzchar(sub %||% ""))
                   span(style = "color:var(--text-muted); font-size:0.82em;",
                        " \u2014 ", sub) else NULL,
                 if (!saved)
                   span(style = "color:var(--text-muted); font-size:0.78em;",
                        " (", tt2("belum disimpan", "unsaved"), ")") else NULL),
            radio,
            actionButton(btn_id,
                         tagList(tags$i(class = "fa-solid fa-plug",
                                        style = "margin-right:5px;"),
                                 tt2("Koneksikan", "Connect")),
                         class = "btn btn-outline-primary btn-sm")),
        status_div)
    }
    saved_conn <- shared$ai_connected %||% character(0)
    conn <- union(saved_conn,
                  shared$ai_connected_session %||% character(0))
    for (pid in names(prov)) {
      f <- fam[[pid]] %||% list()
      # Tampil bila pernah berhasil diuji (sesi ini) atau sudah disimpan.
      if (pid %in% conn)
        add_row(pid, prov[[pid]]$label,
                if (nzchar(f$model %||% "")) f$model else prov[[pid]]$model,
                paste0("ai_qc_", pid), saved = pid %in% saved_conn)
    }
    for (i in seq_along(cus)) {
      s <- cus[[i]]
      if (!(qc_fingerprint(s) %in% conn)) next
      nm <- if (nzchar(s$nama %||% "")) s$nama else paste0(tt2("Kustom", "Custom"), " ", i)
      sub <- paste0(s$model %||% "", " | ", s$base_url %||% "")
      add_row(paste0("custom:", i), nm,
              if (identical(trimws(sub), "|")) "" else sub,
              paste0("ai_qc_custom", i),
              saved = qc_fingerprint(s) %in% saved_conn)
    }
    if (!length(rows))
      return(div(style = "color:var(--text-muted); font-size:0.85em;",
                 tt2("Belum ada provider yang terkoneksi. Isi pengaturan di atas, lalu tekan Tes Koneksi \u2014 provider yang berhasil akan muncul di sini; tekan Simpan Setting agar menetap pada sesi berikutnya.",
                     "No provider has been connected yet. Fill in the settings above, then press Test Connection \u2014 providers that succeed will appear here; press Save Settings to keep them in future sessions.")))
    tagList(rows)
  })

  # Radio Koneksi Cepat: jadikan provider terpilih sebagai model aktif.
  observeEvent(input$ai_quick_radio, {
    v <- input$ai_quick_radio
    if (is.null(v) || !nzchar(v)) return()
    shared$ai_active <- v
    updateSelectInput(session, "ai_active_choice",
                      selected = if (grepl("^custom:", v)) "other" else v)
    cfg <- ai_resolve_cfg(shared)
    shared$ai_cfg <- cfg %||% list(model = "-")
  })

  for (pid in names(ai_providers_irt())) local({
    pp <- pid
    observeEvent(input[[paste0("ai_qc_", pp)]],
                 qc_connect(pp), ignoreInit = TRUE)
  })
  for (i in seq_len(8L)) local({
    ii <- i
    observeEvent(input[[paste0("ai_qc_custom", ii)]],
                 qc_connect(paste0("custom:", ii)), ignoreInit = TRUE)
  })

  # Simpan Setting (di samping Tes Koneksi): kunci provider aktif yang sudah
  # berhasil diuji pada sesi ini ke registri persisten ai_connected, agar
  # tetap muncul di Koneksi Cepat pada sesi berikutnya. Tanpa tombol ini,
  # provider hanya tampil selama sesi berjalan.
  observeEvent(input$ai_save_qc, {
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    out <- function(type, txt) {
      cls <- switch(type, ok = "var(--success)", error = "var(--danger)",
                    "var(--text-muted)")
      output$ai_save_out <- renderUI(
        div(style = paste0("color:", cls, "; font-size:0.85em; margin-top:6px;"),
            txt))
    }
    rk <- qc_registry_key(shared$ai_active %||% "gemini")
    if (is.null(rk)) {
      out("error", tt2("\u26A0 Tidak ada provider aktif yang valid untuk disimpan.",
                       "\u26A0 No valid active provider to save."))
      return(invisible(NULL))
    }
    if (rk %in% (shared$ai_connected %||% character(0))) {
      out("muted", tt2("Sudah tersimpan di Koneksi Cepat.",
                       "Already saved in Quick Connect."))
      return(invisible(NULL))
    }
    if (!(rk %in% (shared$ai_connected_session %||% character(0)))) {
      out("error", tt2("\u26A0 Provider aktif belum berhasil diuji pada sesi ini. Tekan Tes Koneksi sampai berhasil, lalu Simpan Setting.",
                       "\u26A0 The active provider has not passed a connection test in this session yet. Press Test Connection until it succeeds, then Save Settings."))
      return(invisible(NULL))
    }
    shared$ai_connected <- c(shared$ai_connected %||% character(0), rk)
    out("ok", tt2("\u2705 Tersimpan. Provider ini akan selalu muncul di Koneksi Cepat pada sesi berikutnya.",
                  "\u2705 Saved. This provider will always appear in Quick Connect in future sessions."))
    invisible(NULL)
  })

  # label model aktif untuk badge tampilan/laporan
  observeEvent(c(input$ai_active_choice, input$ai_f_model, input$ai_f_model_sel), {
    cfg <- ai_resolve_cfg(shared)
    shared$ai_cfg <- cfg %||% list(model = "-")
  })

  observeEvent(input$ai_test, {
    lang_en <- identical(current_lang(shared)(), "en")
    tt2 <- function(id_txt, en_txt) if (lang_en) en_txt else id_txt
    if (!ai_cfg_ok(shared)) {
      output$ai_test_out <- renderUI(div(style = "color:var(--danger); font-size:0.85em; margin-top:6px;",
                                         tt2("Pengaturan belum lengkap: pilih model aktif, isi model + API key (atau Base URL untuk kustom), lalu aktifkan Mode AI.",
                                             "Settings incomplete: pick the active model, fill model + API key (or Base URL for custom), then enable AI mode.")))
      return()
    }
    cfg <- ai_resolve_cfg(shared)
    output$ai_test_out <- renderUI(div(style = "color:var(--text-muted); font-size:0.85em; margin-top:6px;",
                                       tt2("Menguji\u2026", "Testing\u2026")))
    r <- tryCatch(
      ai_request_one(cfg, "Reply with exactly: OK", NULL, temperature = 0),
      error = function(e) list(ok = FALSE, message = conditionMessage(e)))
    if (isTRUE(r$ok)) qc_register_connected(shared$ai_active %||% "gemini")
    output$ai_test_out <- renderUI(
      if (isTRUE(r$ok))
        div(style = "color:var(--success); font-size:0.85em; margin-top:6px;",
            "\u2705 ", tt2("Koneksi berhasil", "Connection OK"),
            " (", cfg$label, " \u2014 ", cfg$model, ")")
      else
        div(style = "color:var(--danger); font-size:0.85em; margin-top:6px;",
            "\u26A0 ", r$message))
  })

  # ================================================================
  # i18n: sinkronisasi tombol bahasa GLOBAL di sidebar <-> shared$lang
  # ================================================================
  # 1. Klik toggle bahasa di sidebar -> simpan + selaraskan pemilih Beranda
  observeEvent(input$lang_global, {
    if (!is.null(input$lang_global) &&
        input$lang_global %in% names(APP_LANGUAGES) &&
        !identical(input$lang_global, shared$lang)) {
      shared$lang <- input$lang_global
      shinyWidgets::updateRadioGroupButtons(
        session, "welcome-pilih_bahasa", selected = input$lang_global
      )
    }
  }, ignoreInit = TRUE)

  # ================================================================
  # i18n: teruskan perubahan bahasa ke jembatan JavaScript
  # (menukar seluruh text node + atribut di DOM secara otomatis)
  # + update label ikon tombol bahasa di sidebar ("en"/"id")
  # ================================================================
  observe({
    lang_now <- shared$lang %||% "en"
    session$sendCustomMessage("3s_lang", list(lang = lang_now))
    session$sendCustomMessage("3s_lang_btn", list(lang = lang_now))
  })
}

# maxRequestSize: workspace .rds (model + data + skor) bisa > 5 MB default
shinyApp(ui = ui, server = server,
         options = list(shiny.maxRequestSize = 200 * 1024^2))
