# ================================================================
# MESIN LAPORAN PDF - IRTcompass
# ================================================================
# Dipakai modul Hasil (tombol Download All Results). Render dua pass:
#   pass 1 -> gambar ke berkas buangan untuk mengukur pemotongan halaman
#             dan membangun indeks (seksi / subjudul / tabel / gambar);
#   pass 2 -> gambar final, sampul + daftar isi bernomor benar, lalu body.
# Hanya memakai grid + ggplot2 (sudah jadi dependensi aplikasi).
#
# Semua teks chrome laporan lewat tr_text() supaya ikut bahasa aktif.

PDF_STYLE <- list(
  page_w = 10, page_h = 7,
  m_top = 0.74, m_bottom = 0.60, m_left = 0.62, m_right = 0.62,
  fs_body = 10,   lh_body = 1.34,
  fs_h2   = 11,   lh_h2   = 1.3,
  fs_tbl  = 8.6,  fs_note = 8.2, fs_cap = 9.4,
  pad_tbl = 0.055,
  col_ink    = "#111827",
  col_muted  = "#6b7280",
  col_head   = "#0f2a5e",
  col_accent = "#4a90d9",
  col_rule   = "#d8dee9",
  col_strong = "#1f2a44",
  col_zebra  = "#f6f8fc",
  fam = "Arial"
)

# --- pemilihan tipeface ------------------------------------------------
# cairo_pdf di Windows hanya bisa memakai TrueType yang terdaftar di sistem;
# keluarga yang tidak dikenal diam-diam diganti Arial. Karena tidak ada
# paket font (showtext/sysfonts) dan memasang font ke registri Windows
# mengubah sistem pengguna, pemilihan dilakukan lewat probe metrik:
# keluarga yang terpasang menghasilkan lebar teks berbeda dari fallback.
# Urutan kandidat dibuat sepadan mungkin dengan Inter yang dipakai di UI.
pdf_font_candidates <- function() {
  as.character(getOption("irtcompass.pdf_font",
                         c("Inter", "Segoe UI Variable Text", "Segoe UI",
                           "Cantarell", "Noto Sans", "Candara", "Trebuchet MS",
                           "Franklin Gothic Medium", "Arial")))
}

pdf_metric_sig <- function(fam) {
  f <- tempfile(fileext = ".pdf")
  sig <- tryCatch({
    grDevices::cairo_pdf(f, width = 3, height = 2, family = fam)
    grid::grid.newpage()
    c(graphics::strwidth("Hamburgefons 0123456789", units = "inches", cex = 10 / 12),
      graphics::strwidth("ilililil MMMMMM wwwwww", units = "inches", cex = 10 / 12))
  }, error = function(e) NULL)
  try(grDevices::dev.off(), silent = TRUE)
  unlink(f)
  sig
}

.pdf_font_cache <- new.env(parent = emptyenv())

pdf_font_family <- function(refresh = FALSE) {
  if (!is.null(.pdf_font_cache$fam) && !refresh) return(.pdf_font_cache$fam)
  base <- pdf_metric_sig("IRTcompassNoSuchFace")
  fam <- "Arial"
  if (length(base) == 2L) {
    for (cand in pdf_font_candidates()) {
      if (identical(tolower(cand), "arial")) { fam <- "Arial"; break }
      sig <- pdf_metric_sig(cand)
      if (length(sig) == 2L && any(abs(sig - base) > 1e-3)) { fam <- cand; break }
    }
  }
  .pdf_font_cache$fam <- fam
  fam
}

PDF_STYLE$fam <- pdf_font_family()

# --- konversi inci <-> npc (origin kiri-bawah) -------------------
pdf_x  <- function(inc, st) inc / st$pwm
pdf_y  <- function(inc, st) 1 - inc / st$phm
pdf_h  <- function(inc, st) inc / st$phm
pdf_wi <- function(inc, st) inc / st$pwm
pdf_lh <- function(fs, lh = PDF_STYLE$lh_body) fs * lh / 72

# Lebar teks dalam inci pada device aktif. grid::convertWidth() tidak
# menerima gp, jadi pakai metrik device (ps default 12pt -> cex = fs/12).
pdf_w_in <- function(txt, fs, fam = PDF_STYLE$fam) {
  suppressWarnings(graphics::strwidth(as.character(txt), units = "inches",
                                      cex = fs / 12))
}

# strwidth() graphics hanya tahu face plain, jadi header tebal selalu
# terukur lebih pendek dari cetakan aslinya dan bisa meluber keluar kolom.
# Face tebal diukur lewat metrik device yang sebenarnya (grid stringWidth).
pdf_w_bold <- function(txt, fs, fam = PDF_STYLE$fam) {
  txt <- as.character(txt)
  if (!length(txt) || all(!nzchar(txt))) return(0)
  vp <- grid::viewport(x = 0, y = 0, width = 1, height = 1,
                       gp = grid::gpar(fontsize = fs, fontfamily = fam,
                                       fontface = "bold"))
  grid::pushViewport(vp)
  on.exit(grid::popViewport(), add = TRUE)
  as.numeric(grid::convertWidth(grid::stringWidth(txt[nzchar(txt)]),
                               "inches", TRUE))
}

# Kalibrasi jumlah karakter per baris untuk ukuran font tertentu.
pdf_chars <- function(fs, avail_in) {
  w <- max(pdf_w_in("n", fs))
  max(12L, floor(avail_in / max(w, 1e-4)))
}

pdf_wrap <- function(txt, fs, avail_in, ex_indent = 0) {
  txt <- as.character(txt)
  if (!length(txt) || !nzchar(trimws(txt))) return("")
  ch <- pdf_chars(fs, avail_in - ex_indent)
  unlist(strwrap(txt, width = ch, exdent = if (ex_indent > 0) 2L else 0L))
}

pdf_trunc <- function(txt, fs, avail_in) {
  txt <- as.character(txt)[1]
  ch <- pdf_chars(fs, avail_in)
  if (nchar(txt) <= ch) return(txt)
  paste0(substr(txt, 1, max(1L, ch - 1L)), "\u2026")
}

# --- status & format sel -----------------------------------------
pdf_status_class <- function(s) {
  if (is.na(s)) return("neutral")
  low <- tolower(as.character(s))
  if (grepl("konstan|bermasalah|gagal|pelanggaran|misfit|fail|tidak|constant|problem", low)) return("bad")
  if (grepl("perhatian|warning|sebanding|indikasi|direkomendasikan|rekomendasi|hati|attention|caution", low)) return("warn")
  if (grepl("aman|aktif|terpenuhi|pass|ok|passing|fit|safe|active", low)) return("good")
  "neutral"
}

pdf_status_deco <- function(cls) {
  if (cls == "bad")      list(bg = "#fdeaea", fg = "#a52020", bd = "#f2b8b5")
  else if (cls == "warn") list(bg = "#fdf6e3", fg = "#8a5200", bd = "#f0dca8")
  else if (cls == "good") list(bg = "#e9f7ee", fg = "#1e6e34", bd = "#b7e3c6")
  else                    list(bg = NA_character_, fg = PDF_STYLE$col_ink, bd = NA_character_)
}

# Hilangkan tanda centang/silang emoji dari UI; status tetap terbaca.
pdf_status_clean <- function(s) {
  s <- gsub("[\u2705\u274C\u2611\u2612\u2714\u2716]", "", as.character(s))
  trimws(s)
}

# Satu kolom -> vektor karakter dengan desimal seragam (rata kanan).
pdf_fmt_column <- function(x) {
  if (is.logical(x)) return(ifelse(is.na(x), "", ifelse(x, "TRUE", "FALSE")))
  if (!is.numeric(x)) return(ifelse(is.na(x), "", pdf_status_clean(x)))
  xx <- suppressWarnings(as.numeric(x))
  ok <- is.finite(xx)
  dec <- 0L
  if (any(ok)) {
    raw <- format(xx[ok], trim = TRUE, scientific = FALSE, digits = 7)
    dec <- max(vapply(raw, function(s)
      if (grepl("[.]", s)) nchar(sub(".*[.]", "", s)) else 0L, integer(1)))
    dec <- min(dec, 3L)
  }
  out <- rep("", length(xx))
  out[ok] <- formatC(xx[ok], format = "f", digits = dec, big.mark = ",")
  out[!ok] <- ifelse(is.na(xx[!ok]), "", as.character(xx[!ok]))
  out
}

pdf_is_numeric_col <- function(x) is.numeric(x) || is.logical(x)

# Kolom yang sudah diformat menjadi teks angka (mis. hasil f3/formatC) tetap
# harus rata kanan; kelas R-nya character sehingga tidak tertangkap deteksi di
# atas.
pdf_num_re <- "^[+-]?([0-9]{1,3}(,[0-9]{3})+|[0-9]+)(\\.[0-9]+)?$"
pdf_is_numeric_text <- function(s) {
  s <- s[!is.na(s) & nzchar(s)]
  length(s) > 0 && all(grepl(pdf_num_re, s))
}

# --- rencana kolom tabel -----------------------------------------
# Lebar alami tiap kolom = teks terlebar (header atau sel). Kalau total
# melebihi lebar halaman, font dikecilkan lalu sisa kekurangan dibagi
# proporsional dan sel teks panjang di-wrap.
pdf_col_plan <- function(mat_cells, header, fs0, avail_in, pad, fam = PDF_STYLE$fam,
                         numeric = rep(FALSE, length(header))) {
  p <- length(header)
  meas <- function(fs) {
    vapply(seq_len(p), function(j) {
      s <- unlist(mat_cells[[j]])
      wc <- if (length(s)) max(pdf_w_in(s, fs, fam)) else 0
      # header dicetak tebal: ukur dengan metrik face tebal
      wh <- pdf_w_bold(header[j], fs, fam)
      max(wc, wh) + 2 * pad
    }, numeric(1))
  }
  fs <- fs0
  w <- meas(fs)
  if (sum(w) > avail_in) {
    fs <- max(7.2, fs * min(1, avail_in / sum(w))^0.55)
    w <- meas(fs)
  }
  if (sum(w) > avail_in) {
    over <- sum(w) - avail_in
    shrinkable <- pmax(w - 0.62, 0)
    if (sum(shrinkable) <= 0) shrinkable <- w
    w <- w - over * shrinkable / sum(shrinkable)
    w <- pmax(w, 0.42)
    w <- w * avail_in / sum(w)
  } else if (avail_in - sum(w) > 0.25) {
    # Ruang napas seragam dulu, lalu sisa lebar hanya menambah kolom teks
    # murni (dibatasi). Kolom angka dibiarkan selebar isinya supaya desimal
    # tidak menganga; tabel boleh lebih sempit dari area halaman.
    extra <- avail_in - sum(w)
    per <- min(0.40, extra / p)
    w <- w + per
    extra <- extra - per * p
    idx <- which(!numeric)
    if (extra > 0.2 && length(idx)) {
      cap <- pmin(w[idx] * 2.2, 2.8)
      add <- pmax(0, cap - w[idx])
      take <- pmin(extra / length(idx), add)
      w[idx] <- w[idx] + take
    }
  }
  chars <- floor((w - 2 * pad) / max(pdf_w_in("n", fs, fam), 1e-4))
  list(fs = fs, w = w, chars = pmax(chars, 4L))
}

pdf_wrap_cell <- function(s, chars) {
  if (!nzchar(s)) return("")
  strwrap(s, width = chars)
}

# ================================================================
# FACTORY
# ================================================================
pdf_report_new <- function(lang = "id",
                           doc_title = NULL,
                           report_subtitle = NULL,
                           meta = list(),
                           style = PDF_STYLE,
                           footer_note = NULL) {
  tp <- function(x) tr_text(x, lang)
  st <- new.env()
  st$s   <- style
  st$phm <- style$page_h
  st$pwm <- style$page_w
  st$items <- list()
  st$l <- list(sec = 0L, sub = 0L, tbl = 0L, fig = 0L)
  st$index <- list(isi = list(), obj = list())
  st$page <- 1L
  st$y <- 0
  st$sec_only <- FALSE
  st$cur_sec <- NA_character_
  st$doc_title <- doc_title %||% tp("Laporan Analisis Item Response Theory")
  st$subtitle <- report_subtitle
  st$meta <- meta
  st$footer_note <- footer_note
  st$total_pages <- NA_integer_
  st$body_start <- 2L

  # geometri area isi ------------------------------------------------
  geo <- function() {
    list(
      left   = st$s$m_left,
      right  = st$pwm - st$s$m_right,
      top    = st$s$m_top,
      bottom = st$phm - st$s$m_bottom,
      w      = st$pwm - st$s$m_left - st$s$m_right,
      h      = st$phm - st$s$m_top - st$s$m_bottom
    )
  }

  # --- chrome halaman ----------------------------------------------
  page_frame <- function() {
    g <- geo()
    grid::grid.rect(x = 0.5, y = 0.5, width = 1, height = 1, just = "center",
                    gp = grid::gpar(fill = "white", col = NA))
    grid::grid.segments(pdf_x(g$left, st), pdf_y(0.46, st),
                        pdf_x(g$right, st), pdf_y(0.46, st),
                        gp = grid::gpar(col = st$s$col_rule, lwd = 0.6))
    grid::grid.segments(pdf_x(g$left, st), pdf_y(0.42, st),
                        pdf_x(g$left, st) + 0.9 / st$pwm, pdf_y(0.42, st),
                        gp = grid::gpar(col = st$s$col_accent, lwd = 1.8))
    grid::grid.text(st$cur_sec %||% "", x = pdf_x(g$left, st), y = pdf_y(0.34, st),
                    just = c("left", "top"),
                    gp = grid::gpar(fontsize = 7.6, col = st$s$col_muted))
    lbl <- tp("Halaman")
    pg <- sprintf("%s %d%s", lbl, st$page,
                  if (is.finite(st$total_pages)) sprintf(" / %d", st$total_pages) else "")
    grid::grid.text(pg, x = pdf_x(g$right, st), y = pdf_y(0.34, st),
                    just = c("right", "top"),
                    gp = grid::gpar(fontsize = 7.6, col = st$s$col_muted))
    st$y <<- g$top
    st$sec_only <<- FALSE
  }

  new_page <- function() {
    grid::grid.newpage()
    st$page <- st$page + 1L
    page_frame()
  }

  space <- function(h_in) {
    g <- geo()
    if (st$y + h_in > g$bottom) new_page()
    TRUE
  }

  # --- primitif konten ---------------------------------------------
  draw_lines <- function(lines, x, fs, lh = st$s$lh_body, col = st$s$col_ink,
                         face = "plain", hang = 0) {
    g <- geo()
    st$sec_only <- FALSE
    step <- pdf_lh(fs, lh)
    for (ln in lines) {
      space(step * 1.02)
      grid::grid.text(ln, x = pdf_x(x, st), y = pdf_y(st$y, st),
                      just = c("left", "top"),
                      gp = grid::gpar(fontsize = fs, col = col, fontface = face,
                                      fontfamily = st$s$fam))
      st$y <<- st$y + step
    }
    if (hang > 0) st$y <<- st$y + hang
  }

  it_heading <- function(txt) {
    g <- geo()
    fs <- st$s$fs_h2
    step <- pdf_lh(fs, st$s$lh_h2)
    # heading tidak boleh yatim: sisakan ruang +-0.5 inci untuk isi setelahnya
    space(step + 0.20 + 0.5)
    st$y <- st$y + 0.10
    grid::grid.text(txt, x = pdf_x(g$left, st), y = pdf_y(st$y, st),
                    just = c("left", "top"),
                    gp = grid::gpar(fontsize = fs, col = st$s$col_head,
                                    fontface = "bold", fontfamily = st$s$fam))
    st$y <- st$y + step + 0.06
  }

  it_para <- function(txt, gap = 0.06) {
    g <- geo()
    fs <- st$s$fs_body
    lines <- pdf_wrap(txt, fs, g$w)
    draw_lines(lines, g$left, fs)
    st$y <- st$y + gap
  }

  it_bullets <- function(items, gap = 0.06) {
    g <- geo()
    fs <- st$s$fs_body
    ind <- 0.20
    for (b in items) {
      lines <- pdf_wrap(b, fs, g$w - ind, ex_indent = ind)
      if (length(lines) == 0) lines <- ""
      space(pdf_lh(fs))
      grid::grid.text("\u2022", x = pdf_x(g$left, st), y = pdf_y(st$y + 0.005, st),
                      just = c("left", "top"),
                      gp = grid::gpar(fontsize = fs, col = st$s$col_accent,
                                      fontfamily = st$s$fam))
      draw_lines(lines, g$left + ind, fs)
    }
    st$y <- st$y + gap
  }

  it_kv <- function(pairs, gap = 0.04) {
    g <- geo()
    fs <- st$s$fs_body
    lab_w <- 2.15
    step <- pdf_lh(fs)
    for (pr in pairs) {
      lab <- as.character(pr[1]); val <- as.character(pr[min(2, length(pr))])
      space(step)
      grid::grid.text(lab, x = pdf_x(g$left, st), y = pdf_y(st$y, st),
                      just = c("left", "top"),
                      gp = grid::gpar(fontsize = fs, col = st$s$col_muted,
                                      fontfamily = st$s$fam))
      lines <- pdf_wrap(val, fs, g$w - lab_w)
      draw_lines(lines, g$left + lab_w, fs)
    }
    st$y <- st$y + gap
  }

  # --- tabel bergaris APA ------------------------------------------
  # Tabel boleh memotong halaman: saat ruang habis, garis penutup digambar,
  # halaman baru dibuka, lalu header diulang dengan label "(lanjutan)".
  draw_table <- function(mat, header, align, plan, status_col) {
    fs <- plan$fs
    pad <- st$s$pad_tbl
    st$sec_only <- FALSE
    step <- pdf_lh(fs, 1.22)
    g <- geo()
    xs <- g$left + cumsum(c(0, plan$w))
    xL <- xs[1]; xR <- xs[length(xs)]
    rule <- function(y, w, col)
      grid::grid.segments(pdf_x(xL, st), pdf_y(y, st), pdf_x(xR, st), pdf_y(y, st),
                          gp = grid::gpar(col = col, lwd = w))
    hdr_lines <- lapply(seq_along(header), function(j)
      pdf_wrap_cell(header[j], plan$chars[j]))
    hdr_n <- max(lengths(hdr_lines))

    # posisi x kiri teks supaya benar-benar rata sesuai alignment
    # (grid.text hanya tahu titik awal, jadi lebarnya diukur dulu)
    place <- function(al, j, txt, bold = FALSE) {
      w <- if (bold) max(pdf_w_bold(txt, fs, st$s$fam)) else max(pdf_w_in(txt, fs, st$s$fam))
      if (al == "right") xs[j + 1] - pad - w
      else if (al == "center") (xs[j] + xs[j + 1]) / 2 - w / 2
      else xs[j] + pad
    }

    draw_header <- function(cont) {
      if (cont) {
        grid::grid.text(tp("(lanjutan)"), x = pdf_x(xL, st), y = pdf_y(st$y, st),
                        just = c("left", "top"),
                        gp = grid::gpar(fontsize = fs, col = st$s$col_muted,
                                        fontface = "italic", fontfamily = st$s$fam))
        st$y <- st$y + step
      }
      rule(st$y, 0.9, st$s$col_strong)
      yy <- st$y + pad
      for (j in seq_along(header))
        for (k in seq_along(hdr_lines[[j]]))
          grid::grid.text(hdr_lines[[j]][k],
                          x = pdf_x(place(align[j], j, hdr_lines[[j]][k], TRUE), st),
                          y = pdf_y(yy + (k - 1) * step, st), just = c("left", "top"),
                          gp = grid::gpar(fontsize = fs, col = st$s$col_head,
                                          fontface = "bold", fontfamily = st$s$fam))
      st$y <- yy + hdr_n * step + pad
      rule(st$y, 0.6, st$s$col_rule)
    }

    cont <- FALSE
    draw_header(cont)
    for (i in seq_len(nrow(mat))) {
      cell_lines <- lapply(seq_along(header), function(j)
        pdf_wrap_cell(mat[i, j], plan$chars[j]))
      rh <- max(lengths(cell_lines)) * step + 2 * pad
      if (st$y + rh > g$bottom) {
        rule(st$y, 0.9, st$s$col_strong)
        new_page()
        cont <- TRUE
        draw_header(cont)
        if (st$y + rh > geo()$bottom) {
          # baris lebih tinggi dari satu halaman penuh: potong manual
          cell_lines <- lapply(cell_lines, function(s)
            if (length(s) <= 1) s else s[seq_len(max(1L, floor((g$h - 2 * pad) / step)))])
          rh <- max(lengths(cell_lines)) * step + 2 * pad
        }
      }
      if (i %% 2 == 0)
        grid::grid.rect(x = pdf_x((xL + xR) / 2, st), y = pdf_y(st$y + rh / 2, st),
                        width = pdf_wi(xR - xL, st), height = pdf_h(rh, st),
                        just = "center",
                        gp = grid::gpar(fill = st$s$col_zebra, col = NA))
      yy <- st$y + pad
      for (j in seq_along(header)) {
        if (!is.null(status_col) && j == status_col) {
          txt <- cell_lines[[j]][1]
          deco <- pdf_status_deco(pdf_status_class(txt))
          tw <- max(pdf_w_bold(txt, fs, st$s$fam))
          bw <- tw + 0.18
          bx <- (xs[j] + xs[j + 1]) / 2 - bw / 2
          if (bx < xs[j] + 0.02) bx <- xs[j] + 0.02
          if (!is.na(deco$bg))
            grid::grid.roundrect(pdf_x(bx, st), pdf_y(yy - 0.012, st),
                                 width = pdf_wi(bw, st), height = pdf_h(step * 1.18, st),
                                 just = c("left", "top"), r = grid::unit(0.035, "inches"),
                                 gp = grid::gpar(fill = deco$bg, col = deco$bd, lwd = 0.5))
          grid::grid.text(txt, x = pdf_x(bx + 0.09, st), y = pdf_y(yy, st),
                          just = c("left", "top"),
                          gp = grid::gpar(fontsize = fs, col = deco$fg,
                                          fontface = "bold", fontfamily = st$s$fam))
        } else {
          for (k in seq_along(cell_lines[[j]])) {
            txt <- cell_lines[[j]][k]
            grid::grid.text(txt, x = pdf_x(place(align[j], j, txt), st),
                            y = pdf_y(yy + (k - 1) * step, st), just = c("left", "top"),
                            gp = grid::gpar(fontsize = fs, col = st$s$col_ink,
                                            fontfamily = st$s$fam))
          }
        }
      }
      st$y <- st$y + rh
    }
    rule(st$y, 0.9, st$s$col_strong)
    invisible(NULL)
  }

  it_table <- function(df, caption = NULL, note = NULL, status_cols = NULL,
                       min_font = 7.4) {
    g <- geo()
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    if (!nrow(df)) {
      st$cap_page <- st$page
      if (!is.null(caption)) {
        for (ln in pdf_wrap(caption, st$s$fs_cap, g$w)) {
          space(pdf_lh(st$s$fs_cap) * 1.02)
          grid::grid.text(ln, x = pdf_x(g$left, st), y = pdf_y(st$y, st),
                          just = c("left", "top"),
                          gp = grid::gpar(fontsize = st$s$fs_cap, col = st$s$col_ink,
                                          fontfamily = st$s$fam))
          st$y <- st$y + pdf_lh(st$s$fs_cap)
        }
      }
      draw_lines(tp("Tidak ada baris yang memenuhi kriteria."), g$left,
                 st$s$fs_note, col = st$s$col_muted)
      st$y <- st$y + 0.10
      return(invisible(NULL))
    }
    header <- names(df)
    header_disp <- tp(header)
    mat <- as.data.frame(lapply(df, pdf_fmt_column), stringsAsFactors = FALSE)
    names(mat) <- header_disp
    is_num <- vapply(seq_along(header_disp), function(j)
      pdf_is_numeric_col(df[[j]]) || pdf_is_numeric_text(unlist(mat[[j]])),
      logical(1))
    # nilai teks ikut diterjemahkan bila persis ada di kamus; angka dan label
    # yang tidak dikenal tetap apa adanya
    for (j in which(!is_num)) mat[[j]] <- tp(as.character(mat[[j]]))
    align <- ifelse(is_num, "right", "left")
    sc <- NULL
    for (nm in status_cols) {
      w <- which(header == nm)
      if (length(w) == 1) {
        sc <- w
        align[w] <- "center"
      }
    }
    fs0 <- max(min_font, st$s$fs_tbl)
    cap_lines <- if (!is.null(caption)) pdf_wrap(caption, st$s$fs_cap, g$w) else character(0)
    cap_h <- length(cap_lines) * pdf_lh(st$s$fs_cap) + 0.10

    # jangan tinggalkan caption sendirian di dasar halaman: minta ruang
    # minimal untuk header tabel + satu baris data
    space(0.16 + cap_h + pdf_lh(fs0) * 4 + 0.24)
    st$y <- st$y + 0.10
    for (ln in cap_lines) {
      grid::grid.text(ln, x = pdf_x(g$left, st), y = pdf_y(st$y, st), just = c("left", "top"),
                      gp = grid::gpar(fontsize = st$s$fs_cap, col = st$s$col_ink,
                                      fontfamily = st$s$fam))
      st$y <- st$y + pdf_lh(st$s$fs_cap)
    }
    plan <- pdf_col_plan(lapply(mat, as.character), header_disp, fs0, g$w, st$s$pad_tbl,
                         st$s$fam, is_num)
    if (!is.null(sc)) {
      # kolom status: satu baris utuh (tidak di-wrap) + pil perlu ruang
      need <- max(pdf_w_in(unlist(mat[, sc]), plan$fs, st$s$fam),
                  pdf_w_in(header_disp[sc], plan$fs, st$s$fam) * 1.12) + 0.24
      if (need > plan$w[sc]) {
        donors <- setdiff(seq_along(plan$w), sc)
        excess <- pmax(plan$w[donors] - 0.72, 0)
        give <- if (sum(excess) <= need - plan$w[sc]) excess
                 else excess * ((need - plan$w[sc]) / sum(excess))
        if (sum(give) > 0) {
          plan$w[donors] <- plan$w[donors] - give
          plan$w[sc] <- plan$w[sc] + sum(give)
          cw <- max(pdf_w_in("n", plan$fs, st$s$fam), 1e-4)
          plan$chars[donors] <- pmax(6L, floor((plan$w[donors] - 2 * st$s$pad_tbl) / cw))
        }
      }
      plan$chars[sc] <- 10000L
    }
    st$y <- st$y + 0.04
    st$cap_page <- st$page
    draw_table(mat, header_disp, align, plan, sc)
    if (!is.null(note)) {
      st$y <- st$y + 0.06
      nl <- pdf_wrap(paste0(tp("Catatan"), ": ", note), st$s$fs_note, g$w)
      draw_lines(nl, g$left, st$s$fs_note, col = st$s$col_muted)
    }
    st$y <- st$y + 0.10
    invisible(NULL)
  }

  it_figure <- function(expr, caption = NULL, note = NULL) {
    g <- geo()
    cap_lines <- if (!is.null(caption)) pdf_wrap(caption, st$s$fs_cap, g$w) else character(0)
    cap_h <- length(cap_lines) * pdf_lh(st$s$fs_cap)
    note_lines <- if (!is.null(note)) pdf_wrap(paste0(tp("Catatan"), ": ", note),
                                               st$s$fs_note, g$w) else character(0)
    note_h <- length(note_lines) * pdf_lh(st$s$fs_note)
    avail_w <- g$w

    obj <- expr()
    if (inherits(obj, "ggplot")) {
      obj <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(obj))
    }
    if (is.null(obj)) {
      obj <- grid::textGrob(tp("Tidak ada data untuk digambar."),
                            gp = grid::gpar(fontsize = 11, col = st$s$col_muted))
    }
    # Ukuran alami grob hanya bermakna kalau seluruhnya absolut. gtable
    # ggplot memakai unit "null" untuk panelnya, jadi hanya sebagian kolom
    # yang terukur (hasilnya: panel kecil, teks raksasa). Untuk kasus itu,
    # pakai kotak target penuh; grid otomatis men-skalakan teksnya.
    nat <- tryCatch({
      wu <- obj$widths
      hu <- obj$heights
      if (is.null(wu) || is.null(hu) ||
          any(grid::unitType(wu) %in% c("null", "npc")) ||
          any(grid::unitType(hu) %in% c("null", "npc"))) NULL
      else list(w = sum(grid::convertUnit(wu, "inches", valueOnly = TRUE)),
                h = sum(grid::convertUnit(hu, "inches", valueOnly = TRUE)))
    }, error = function(e) NULL)
    if (is.null(nat) || !is.finite(nat$w) || nat$w <= 0 ||
        !is.finite(nat$h) || nat$h <= 0) {
      nat <- list(w = avail_w, h = avail_w * 0.68, flex = TRUE)
    } else {
      nat$flex <- FALSE
    }
    # Tinggi yang tersedia tergantung dari mana gambar mulai: halaman kosong
    # (baru dibuka oleh rp$section) masih punya hampir seluruh tingginya.
    size_at <- function(top0) {
      ah <- max(g$bottom - top0 - cap_h - note_h - 0.24, 1.0)
      nh <- if (nat$flex) min(ah, nat$h) else nat$h
      k <- min(avail_w / nat$w, ah / nh, 1.25)
      list(w = nat$w * k, h = nh * k)
    }
    top0 <- st$y
    if (!isTRUE(st$sec_only)) {
      new_page(); g <- geo(); top0 <- g$top
    }
    sz <- size_at(top0)
    if (top0 + sz$h + cap_h + note_h + 0.24 > g$bottom) {
      new_page(); g <- geo(); top0 <- g$top
      sz <- size_at(top0)
    }
    st$sec_only <- FALSE
    w_in <- sz$w; h_in <- sz$h

    vp <- grid::viewport(x = pdf_x(g$left + w_in / 2, st),
                         y = pdf_y(top0 + h_in / 2, st),
                         width = pdf_wi(w_in, st), height = pdf_h(h_in, st))
    grid::pushViewport(vp)
    grid::grid.draw(obj)
    grid::popViewport()
    st$y <- top0 + h_in + 0.14
    for (ln in cap_lines) {
      grid::grid.text(ln, x = pdf_x(g$left, st), y = pdf_y(st$y, st), just = c("left", "top"),
                      gp = grid::gpar(fontsize = st$s$fs_cap, col = st$s$col_ink,
                                      fontfamily = st$s$fam))
      st$y <- st$y + pdf_lh(st$s$fs_cap)
    }
    for (ln in note_lines) {
      grid::grid.text(ln, x = pdf_x(g$left, st), y = pdf_y(st$y, st), just = c("left", "top"),
                      gp = grid::gpar(fontsize = st$s$fs_note, col = st$s$col_muted,
                                      fontfamily = st$s$fam))
      st$y <- st$y + pdf_lh(st$s$fs_note)
    }
    invisible(NULL)
  }

  # --- penjadwalan item --------------------------------------------
  add <- function(fn) st$items[[length(st$items) + 1L]] <<- fn

  # --- eksekusi ------------------------------------------------------
  run_items <- function() {
    st$l <- list(sec = 0L, sub = 0L, tbl = 0L, fig = 0L)
    st$page <- st$body_start - 1L
    st$cur_sec <- NA_character_
    for (fn in st$items) fn()
  }

  draw_cover <- function() {
    grid::grid.newpage()
    g <- geo()
    grid::grid.rect(x = 0.5, y = 0.5, width = 1, height = 1, just = "center",
                    gp = grid::gpar(fill = "white", col = NA))

    txt <- function(s, x, y, fs, col, just = c("left", "top"),
                    face = "plain", fam = st$s$fam)
      grid::grid.text(as.character(s), x = pdf_x(x, st), y = pdf_y(y, st),
                      just = just,
                      gp = grid::gpar(fontsize = fs, col = col, fontface = face,
                                      fontfamily = fam))
    # pita penuh: lebar halaman tanpa margin
    band <- function(y0, h, fill)
      grid::grid.rect(x = 0, y = pdf_y(y0, st), width = 1, height = pdf_h(h, st),
                      just = c("left", "top"), gp = grid::gpar(fill = fill, col = NA))

    # ---- pita kepala ----
    band(0, 1.42, st$s$col_head)
    band(1.42, 0.055, st$s$col_accent)
    wm1 <- "IRT"; wm2 <- "compass"
    txt(wm1, g$left, 0.40, 21, "white", face = "bold")
    grid::grid.text(wm2, x = pdf_x(g$left + pdf_w_bold(wm1, 21, st$s$fam), st),
                    y = pdf_y(0.40, st), just = c("left", "top"),
                    gp = grid::gpar(fontsize = 21, col = "#9dc0ee", fontfamily = st$s$fam))
    if (length(st$subtitle) == 1L && !is.na(st$subtitle) && nzchar(st$subtitle))
      txt(pdf_trunc(st$subtitle, 9.4, g$w - 2.6), g$left, 1.00, 9.4, "#b9cdf0")

    # ---- blok judul ----
    col_w <- 5.78
    yy <- 1.86
    ttl_lines <- pdf_wrap(st$doc_title, 22, col_w)
    for (ln in ttl_lines) {
      txt(ln, g$left, yy, 22, st$s$col_head, face = "bold")
      yy <- yy + pdf_lh(22, 1.16)
    }
    yy <- yy + 0.06
    grid::grid.segments(pdf_x(g$left, st), pdf_y(yy, st),
                        pdf_x(g$left + 0.95, st), pdf_y(yy, st),
                        gp = grid::gpar(col = st$s$col_accent, lwd = 2.4))
    yy <- yy + 0.22

    # ---- lembar spesifikasi (meta) ----
    yy <- max(yy + 0.30, 3.30)
    lab_w <- 1.66
    grid::grid.segments(pdf_x(g$left, st), pdf_y(yy, st),
                        pdf_x(g$left + col_w, st), pdf_y(yy, st),
                        gp = grid::gpar(col = st$s$col_head, lwd = 1.0))
    yy <- yy + 0.16
    for (pr in st$meta) {
      lab <- as.character(pr[1]); val <- as.character(pr[min(2, length(pr))])
      txt(toupper(lab), g$left, yy, 7.6, st$s$col_muted)
      lines <- pdf_wrap(val, 10.2, col_w - lab_w)
      step <- pdf_lh(10.2, 1.22)
      for (k in seq_along(lines))
        txt(lines[k], g$left + lab_w, yy + (k - 1) * step, 10.2, st$s$col_ink)
      yy <- yy + max(length(lines) * step, pdf_lh(7.6)) + 0.09
      grid::grid.segments(pdf_x(g$left, st), pdf_y(yy, st),
                          pdf_x(g$left + col_w, st), pdf_y(yy, st),
                          gp = grid::gpar(col = st$s$col_rule, lwd = 0.5))
      yy <- yy + 0.11
    }

    # ---- kartu motif: kurva karakteristik item ----
    cx0 <- 6.86; cx1 <- g$right; cy0 <- 1.86; cy1 <- 4.86
    grid::grid.rect(x = pdf_x(cx0, st), y = pdf_y(cy0, st),
                    width = pdf_wi(cx1 - cx0, st), height = pdf_h(cy1 - cy0, st),
                    just = c("left", "top"),
                    gp = grid::gpar(fill = st$s$col_zebra, col = st$s$col_rule, lwd = 0.6))
    txt(toupper(tp("Kurva Karakteristik Butir")), cx0 + 0.22, cy0 + 0.19, 7.4,
        st$s$col_muted)
    ix0 <- cx0 + 0.26; ix1 <- cx1 - 0.20
    iy0 <- cy0 + 0.66; iy1 <- cy1 - 0.42
    mx <- function(t) ix0 + (t + 3) / 6 * (ix1 - ix0)
    my <- function(p) iy1 - p * (iy1 - iy0)
    for (gv in c(0.25, 0.75))
      grid::grid.segments(pdf_x(ix0, st), pdf_y(my(gv), st), pdf_x(ix1, st), pdf_y(my(gv), st),
                          gp = grid::gpar(col = "#e3e9f3", lwd = 0.5))
    grid::grid.segments(pdf_x(ix0, st), pdf_y(my(0.5), st), pdf_x(ix1, st), pdf_y(my(0.5), st),
                        gp = grid::gpar(col = "#cdd8e8", lwd = 0.6, linetype = "dashed"))
    for (tv in c(-2, -1, 0, 1, 2))
      grid::grid.segments(pdf_x(mx(tv), st), pdf_y(iy1, st), pdf_x(mx(tv), st), pdf_y(iy1 + 0.06, st),
                          gp = grid::gpar(col = st$s$col_muted, lwd = 0.5))
    for (tv in c(-3, 0, 3))
      txt(as.character(tv), mx(tv), iy1 + 0.09, 6.8, st$s$col_muted,
          just = c("center", "top"))
    txt("0.5", ix0 - 0.03, my(0.5), 6.6, st$s$col_muted, just = c("right", "center"))
    theta <- seq(-3, 3, length.out = 91L)
    icc <- function(a, b, t = theta) 1 / (1 + exp(-a * (t - b)))
    kurva <- list(list(a = 1.15, b = -0.85, col = "#a8c4e6", lwd = 1.2),
                  list(a = 0.95, b =  0.20, col = st$s$col_accent, lwd = 1.9),
                  list(a = 0.70, b =  1.30, col = st$s$col_head, lwd = 1.2))
    for (kv in kurva) {
      p <- icc(kv$a, kv$b)
      grid::grid.polyline(x = pdf_x(mx(theta), st), y = pdf_y(my(p), st),
                          gp = grid::gpar(col = kv$col, lwd = kv$lwd, lineend = "round"))
    }
    grid::grid.points(x = pdf_x(mx(c(-1.2, 1.0)), st),
                      y = pdf_y(my(icc(0.95, 0.20, c(-1.2, 1.0))), st),
                      pch = 21, size = grid::unit(0.075, "inches"),
                      gp = grid::gpar(fill = "white", col = st$s$col_accent, lwd = 1.0))
    grid::grid.segments(pdf_x(ix0, st), pdf_y(iy1, st), pdf_x(ix1, st), pdf_y(iy1, st),
                        gp = grid::gpar(col = st$s$col_muted, lwd = 0.7))
    grid::grid.segments(pdf_x(ix0, st), pdf_y(iy1, st), pdf_x(ix0, st), pdf_y(iy0, st),
                        gp = grid::gpar(col = st$s$col_muted, lwd = 0.7))
    txt("\u03b8", (ix0 + ix1) / 2, iy1 + 0.28, 9.5, st$s$col_muted,
        just = c("center", "top"))

    # ---- pita kaki ----
    band(6.55, 0.45, st$s$col_head)
    foot <- head(pdf_wrap(st$footer_note %||%
                            tp("Dihasilkan otomatis oleh IRTcompass (bahasa R + Shiny)."),
                          8.2, g$w - 1.6), 2)
    for (k in seq_along(foot))
      txt(foot[k], g$left, 6.66 + (k - 1) * pdf_lh(8.2, 1.2), 8.2, "#c6d8f2")
    txt("IRTcompass", g$right, 6.70, 10.5, "white", just = c("right", "top"),
        face = "bold")
  }

  # daftar isi: judul + entri (1 baris per entri, dipotong bila perlu)
  toc_lines <- function(index) {
    g <- geo()
    out <- list()
    push <- function(txt, page, lvl) out[[length(out) + 1L]] <<-
      list(txt = pdf_trunc(txt, 9.6, g$w - 1.0), page = page, lvl = lvl)
    push(tp("DAFTAR ISI"), NA_integer_, "head")
    # Entri tabel & gambar menempel langsung di bawah entri induknya:
    # objek pada subseksi tampil di bawah heading subseksi itu, objek tanpa
    # subseksi tampil di bawah heading seksi. Tidak ada daftar terpisah.
    matched <- logical(length(index$obj))
    for (e in index$isi) {
      push(e$title, e$page, if (e$lvl == 1) "l1" else "l2")
      sub_target <- if (e$lvl == 1) 0L else e$sub %||% 0L
      for (j in seq_along(index$obj)) {
        o <- index$obj[[j]]
        if (isTRUE(o$sec == e$sec) && isTRUE((o$sub %||% 0L) == sub_target)) {
          push(o$label, o$page, "l3")
          matched[j] <- TRUE
        }
      }
    }
    # Pengaman: objek tanpa induk yang cocok tetap ditampilkan di akhir.
    for (j in seq_along(index$obj)) {
      if (!matched[j]) push(index$obj[[j]]$label, index$obj[[j]]$page, "l3")
    }
    out
  }

  # langkah & kapasitas baris daftar isi (dipakai bersama oleh penghitung
  # dan penggambar, supaya jumlah halaman TOC selalu cocok)
  toc_metrics <- function() {
    g <- geo()
    step <- pdf_lh(9.6, 1.5)
    list(step = step, per = max(1L, floor((g$h - 0.20) / step)))
  }

  toc_page_count <- function(index) {
    m <- toc_metrics()
    max(1L, ceiling(length(toc_lines(index)) / m$per))
  }

  draw_toc <- function(index) {
    lines <- toc_lines(index)
    m <- toc_metrics()
    g <- geo()
    st$cur_sec <<- tp("Daftar Isi")
    chunks <- split(seq_along(lines), ceiling(seq_along(lines) / m$per))
    for (pg in seq_along(chunks)) {
      new_page()
      st$y <- st$y + 0.06
      for (ii in chunks[[pg]]) {
        e <- lines[[ii]]
        fs <- if (e$lvl == "head") 9.4 else if (e$lvl == "l1") 10 else 9.4
        face <- if (e$lvl %in% c("head", "l1")) "bold" else "plain"
        col <- if (e$lvl == "head") st$s$col_accent else
          if (e$lvl == "l1") st$s$col_head else st$s$col_ink
        ind <- if (e$lvl == "l2") 0.24 else if (e$lvl == "l3") 0.48 else 0
        grid::grid.text(e$txt, x = pdf_x(g$left + ind, st), y = pdf_y(st$y, st),
                        just = c("left", "top"),
                        gp = grid::gpar(fontsize = fs, col = col, fontface = face,
                                        fontfamily = st$s$fam))
        if (!is.na(e$page)) {
          pn <- as.character(e$page)
          tw <- if (face == "bold") max(pdf_w_bold(e$txt, fs, st$s$fam)) else max(pdf_w_in(e$txt, fs, st$s$fam))
          pw <- max(pdf_w_in(pn, fs, st$s$fam))
          x1 <- g$left + ind + tw + 0.16
          x2 <- g$right - pw - 0.06
          if (x2 > x1 + 0.12)
            grid::grid.segments(pdf_x(x1, st), pdf_y(st$y + 0.085, st),
                                pdf_x(x2, st), pdf_y(st$y + 0.085, st),
                                gp = grid::gpar(col = st$s$col_rule, lwd = 0.5,
                                                linetype = "dotted"))
          grid::grid.text(pn, x = pdf_x(g$right, st), y = pdf_y(st$y, st),
                          just = c("right", "top"),
                          gp = grid::gpar(fontsize = fs, col = st$s$col_muted,
                                          fontfamily = st$s$fam))
        }
        st$y <- st$y + m$step
      }
    }
  }

  build <- function(file, device = NULL) {
    # device bisa diganti (mis. png) untuk keperluan pemeriksaan visual;
    # koordinat npc tidak berubah selama ukuran halaman inchi-nya sama.
    open_dev <- device %||% function(path) {
      grDevices::cairo_pdf(path, width = st$s$page_w, height = st$s$page_h,
                           family = st$s$fam)
    }
    # ---- pass 1: ukur pemotongan halaman + bangun indeks ----
    tmp <- tempfile(fileext = ".pdf")
    open_dev(tmp)
    on.exit({ try(grDevices::dev.off(), silent = TRUE); unlink(tmp) }, add = TRUE)
    st$index <- list(isi = list(), obj = list())
    st$body_start <- 2L
    draw_cover()
    run_items()
    idx1 <- st$index
    last_page <- st$page
    tp1 <- toc_page_count(idx1)
    st$total_pages <- last_page + tp1
    idx2 <- list(
      isi = lapply(idx1$isi, function(e) { e$page <- e$page + tp1; e }),
      obj = lapply(idx1$obj, function(o) { o$page <- o$page + tp1; o })
    )

    # ---- pass 2: final (sampul + daftar isi + body bernomor benar) ----
    grDevices::dev.off()
    open_dev(file)
    on.exit(try(grDevices::dev.off(), silent = TRUE), add = TRUE)
    draw_cover()
    st$body_start <- 2L + tp1
    st$page <- 1L
    draw_toc(idx2)
    st$index <- list(isi = list(), obj = list())
    run_items()
    invisible(file)
  }

  # --- API publik ----------------------------------------------------
  # Setiap argumen dipaksa (force) saat pendaftaran, bukan saat render.
  # Tanpa ini, teks yang dibangun di dalam loop (mis. caption per lembar)
  # akan memakai nilai variabel loop pada iterasi terakhir.
  rp <- list()
  rp$section <- function(title) {
    force(title)
    add(function() {
      st$l$sec <- st$l$sec + 1L
      st$l$sub <- 0L
      st$l$tbl <- 0L
      st$l$fig <- 0L
      ttl <- paste0(st$l$sec, ". ", toupper(as.character(title)))
      st$cur_sec <<- ttl
      new_page()
      g <- geo()
      grid::grid.text(ttl, x = pdf_x(g$left, st), y = pdf_y(st$y, st),
                      just = c("left", "top"),
                      gp = grid::gpar(fontsize = 15, col = st$s$col_head, fontface = "bold",
                                      fontfamily = st$s$fam))
      st$y <- st$y + pdf_lh(15, 1.2) + 0.06
      grid::grid.segments(pdf_x(g$left, st), pdf_y(st$y, st), pdf_x(g$right, st),
                          pdf_y(st$y, st), gp = grid::gpar(col = st$s$col_accent, lwd = 1.2))
      st$y <- st$y + 0.16
      st$sec_only <- TRUE
      st$index$isi[[length(st$index$isi) + 1L]] <<- list(title = ttl, page = st$page, lvl = 1L,
                                                        sec = st$l$sec, sub = 0L)
    })
    invisible(NULL)
  }
  rp$heading <- function(title) {
    force(title)
    add(function() {
      st$l$sub <- st$l$sub + 1L
      ttl <- paste0(st$l$sec, ".", st$l$sub, "  ", as.character(title))
      it_heading(ttl)
      st$index$isi[[length(st$index$isi) + 1L]] <<- list(title = ttl, page = st$page, lvl = 2L,
                                                        sec = st$l$sec, sub = st$l$sub)
    })
    invisible(NULL)
  }
  rp$para <- function(txt) { force(txt); add(function() it_para(txt)); invisible(NULL) }
  rp$bullets <- function(items) { force(items); add(function() it_bullets(items)); invisible(NULL) }
  rp$kv <- function(pairs) { force(pairs); add(function() it_kv(pairs)); invisible(NULL) }
  rp$spacer <- function(h = 0.08) { add(function() { st$y <- st$y + h }); invisible(NULL) }
  rp$table <- function(df, caption = NULL, note = NULL, status_cols = NULL) {
    force(df); force(caption); force(note); force(status_cols)
    add(function() {
      st$l$tbl <- st$l$tbl + 1L
      cap <- if (is.null(caption)) NULL else
        paste0(tp("Tabel"), " ", st$l$sec, ".", st$l$tbl, "  ", caption)
      if (!is.null(cap))
        st$index$obj[[length(st$index$obj) + 1L]] <<-
          list(label = cap, page = NA_integer_, kind = "tbl",
               sec = st$l$sec, sub = st$l$sub)
      it_table(df, cap, note, status_cols)
      if (!is.null(cap)) {
        k <- length(st$index$obj)
        st$index$obj[[k]]$page <- st$cap_page %||% st$page
      }
    })
    invisible(NULL)
  }
  rp$figure <- function(expr, caption = NULL, note = NULL) {
    force(caption); force(note)
    e <- expr
    add(function() {
      st$l$fig <- st$l$fig + 1L
      cap <- if (is.null(caption)) NULL else
        paste0(tp("Gambar"), " ", st$l$sec, ".", st$l$fig, "  ", caption)
      if (!is.null(cap))
        st$index$obj[[length(st$index$obj) + 1L]] <<-
          list(label = cap, page = NA_integer_, kind = "fig",
               sec = st$l$sec, sub = st$l$sub)
      it_figure(e, cap, note)
      if (!is.null(cap)) {
        k <- length(st$index$obj)
        st$index$obj[[k]]$page <- st$page
      }
    })
    invisible(NULL)
  }
  rp$build <- build
  rp$style <- st$s
  rp
}
