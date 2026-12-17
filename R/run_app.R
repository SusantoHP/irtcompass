# ================================================================
# IRTcompass - run_app.R
# Meluncurkan aplikasi Shiny IRTcompass dari dalam paket.
# ================================================================

#' Menjalankan aplikasi IRTcompass
#'
#' Meluncurkan aplikasi Shiny IRTcompass (analisis IRT lengkap dengan
#' pendukung keputusan, laporan PDF, sesi analisis, dan asisten AI
#' interpretasi opsional). Seluruh dependensi dilampirkan otomatis.
#'
#' @param port Port server Shiny; NULL memakai port acak.
#' @param launch.browser Tampilkan aplikasi di browser (default TRUE
#'   saat interaktif).
#'
#' @return Tidak mengembalikan nilai; aplikasi berjalan sampai dihentikan.
#' @export
#' @examples
#' \dontrun{
#' irtcompass()
#' run_app()
#' }
run_app <- function(port = NULL, launch.browser = interactive()) {
  deps <- c("shiny", "bslib", "mirt", "psych", "readxl", "DT", "ggplot2",
            "dplyr", "tidyr", "writexl", "shinyjs", "shinyWidgets",
            "htmltools", "plotly")
  for (p in deps) {
    if (!requireNamespace(p, quietly = TRUE))
      stop(sprintf("Paket '%s' diperlukan tetapi tidak terpasang.", p))
  }
  suppressPackageStartupMessages(
    lapply(deps, function(p) library(p, character.only = TRUE,
                                     warn.conflicts = FALSE))
  )
  app_dir <- system.file("app", package = "irtcompass")
  if (!nzchar(app_dir)) stop("Aset aplikasi tidak ditemukan; instal paket irtcompass dengan lengkap.")
  args <- list(appDir = app_dir, launch.browser = launch.browser)
  if (!is.null(port)) args$port <- port
  do.call(shiny::runApp, args)
  invisible(NULL)
}

#' @rdname run_app
#' @export
irtcompass <- function(port = NULL, launch.browser = interactive()) {
  run_app(port = port, launch.browser = launch.browser)
}

