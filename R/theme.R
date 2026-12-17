# ================================================================
# IRTcompass - theme.R
# Tema bslib/Bootstrap 5 aplikasi.
# ================================================================

#' Tema aplikasi
#'
#' Membangun tema 'bslib' Bootstrap 5 yang dipakai aplikasi.
#'
#' @return Objek tema 'bslib'.
#' @keywords internal
app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C3E50",
    secondary = "#18BC9C",
    success = "#18BC9C",
    info = "#3498DB",
    warning = "#F39C12",
    danger = "#E74C3C",
    base_font = bslib::font_google("Inter"),
    heading_font = bslib::font_google("Inter"),
    code_font = bslib::font_google("Fira Code"),
    font_scale = 0.9
  )
}

