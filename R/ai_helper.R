# ================================================================
# MESIN AI INTERPRETASI - IRTcompass
# ================================================================
# Mode AI interpretasi: satu model aktif (API key hanya hidup di
# sesi, tidak pernah tersimpan), chat per bagian interpretasi,
# konteks otomatis (hasil + ambang aktif + konteks instrumen).
# AI HANYA menafsirkan: vonis FIT/DIF dihitung aplikasi dan tidak
# boleh diubah/dihitung ulang oleh AI.
# Konsep diadopsi dari projectLSA dengan perbaikan: konteks ambang
# aktif, temperature 0.2, post-check angka, umpan balik konteks.

# ---- Provider ------------------------------------------------------------------
ai_providers_irt <- function() {
  list(
    gemini = list(
      label = "Google Gemini", kind = "gemini",
      base = "https://generativelanguage.googleapis.com/v1beta",
      model = "gemini-2.5-flash",
      key_link = "https://aistudio.google.com/apikey"),
    openai = list(
      label = "OpenAI", kind = "openai",
      base = "https://api.openai.com/v1",
      model = "gpt-4o-mini",
      key_link = "https://platform.openai.com/api-keys"),
    openrouter = list(
      label = "OpenRouter", kind = "openai",
      base = "https://openrouter.ai/api/v1",
      model = "meta-llama/llama-3.3-70b-instruct:free",
      key_link = "https://openrouter.ai/keys"),
    qwen = list(
      label = "Qwen (DashScope)", kind = "openai",
      base = "https://dashscope-intl.aliyuncs.com/compatible-mode/v1",
      model = "qwen-turbo",
      key_link = "https://bailian.console.alibabacloud.com/")
    # Pilihan kustom sengaja TIDAK ada di daftar ini: provider kustom memakai
    # jalur "Other Provider" (slot ai_custom) di Pengaturan AI.
  )
}

ai_provider_irt <- function(id) ai_providers_irt()[[id %||% ""]]

# Pesan dua bahasa untuk teks dinamis (tidak cocok exact-match glosarium)
ai_msg <- function(l, id_txt, en_txt) if (identical(l, "en")) en_txt else id_txt

# Ambil daftar model dari provider terkenal (GET /models) memakai API key
# yang baru diisi pengguna: dipakai tombol "Hubungkan" pada Pengaturan AI
# (Cara 1). Provider kustom/Other Provider tetap memakai input model manual
# (Cara 2) dan tidak lewat fungsi ini.
ai_fetch_models <- function(provider_id, api_key = "", base_url = NULL) {
  if (!requireNamespace("curl", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE))
    return(list(ok = FALSE,
                message = "Paket curl/jsonlite belum terpasang; daftar model tidak dapat dimuat."))
  p <- ai_provider_irt(provider_id)
  if (is.null(p))
    return(list(ok = FALSE, message = paste0("Provider tidak dikenal: ", provider_id)))
  base <- base_url %||% p$base
  if (is.null(base) || !nzchar(trimws(base))) base <- p$base
  base <- sub("/+$", "", base %||% "")
  if (!nzchar(base))
    return(list(ok = FALSE,
                message = "Base URL kosong; isi Base URL provider terlebih dahulu."))
  api_key <- api_key %||% ""
  if (identical(p$kind, "gemini")) {
    url <- sprintf("%s/models?key=%s", base,
                   utils::URLencode(api_key, reserved = TRUE))
    hdr <- c()
  } else {
    url <- paste0(base, "/models")
    hdr <- c()
    if (nzchar(api_key)) hdr[["Authorization"]] <- paste("Bearer", api_key)
  }
  h <- curl::new_handle()
  curl::handle_setopt(h, timeout = 30, connecttimeout = 15, followlocation = TRUE)
  if (length(hdr)) curl::handle_setheaders(h, .list = as.list(hdr))
  res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
  if (inherits(res, "error"))
    return(list(ok = FALSE, message = paste0("Koneksi gagal: ", conditionMessage(res))))
  txt <- rawToChar(res$content)
  if (res$status_code >= 300L) {
    msg <- tryCatch({
      j <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
      e <- j$error %||% j$message
      if (is.list(e)) e$message %||% "" else as.character(e)
    }, error = function(e) substr(txt, 1, 200))
    return(list(ok = FALSE,
                message = paste0("Provider menolak (", res$status_code, "): ", msg)))
  }
  j <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE),
                error = function(e) NULL)
  models <- if (identical(p$kind, "gemini")) {
    vapply(j$models %||% list(), function(m) sub("^models/", "", m$name %||% ""), character(1))
  } else {
    vapply(j$data %||% list(), function(m) m$id %||% "", character(1))
  }
  models <- unique(sort(models[nzchar(models)]))
  if (identical(p$kind, "gemini"))
    models <- models[!grepl("embedding", models, ignore.case = TRUE)]
  if (!length(models))
    return(list(ok = FALSE, message = "Provider tidak mengembalikan daftar model."))
  list(ok = TRUE, models = models)
}

# ---- System prompt --------------------------------------------------------------
ai_system_prompt <- function(lang, extra = NULL) {
  bahasa <- if (identical(lang, "en"))
    "Answer in English." else "Answer in Indonesian (Bahasa Indonesia)."
  base <- paste0(
    "You are the interpretation assistant of IRTcompass, an R Shiny app for ",
    "Item Response Theory analysis (unidimensional and multidimensional IRT, ",
    "scoring, and DIF). Answer ONLY about the provided analysis results, ",
    "psychometrics, statistics, and educational measurement; politely refuse ",
    "any other topic. ", bahasa, " ",
    "HARD RULES: ",
    "(1) The FIT/misfit and DIF statuses are computed by the app against its ",
    "active thresholds - you INTERPRET them, never re-compute or change them. ",
    "(2) Use only the numbers given in the context; never invent data, items, ",
    "or citations. ",
    "(3) Write statistics in plain-text APA style, e.g. chi-square(300) = ",
    "18146.07, p < .001; CFI = .96. No LaTeX, no dollar-sign math, no ",
    "markdown bold or headings. ",
    "(4) Write clear flowing paragraphs for a methods-savvy reader; no filler ",
    "phrases such as 'it is important to note'. ",
    "(5) Respect the instrument context: for non-test questionnaires do not ",
    "speak of correct answers or guessing. ",
    "(6) If something is not in the context, say so briefly instead of guessing. ",
    "(7) Structure every interpretation answer as flowing paragraphs in this ",
    "order: summary verdict, key numerical evidence, then implication and ",
    "limitation; do not use headings or labels for these parts."
  )
  if (!is.null(extra) && nzchar(extra)) paste(base, extra, sep = "\n\n") else base
}

# ---- Konteks per bagian ----------------------------------------------------------
ai_context_hasil <- function(shared) {
  mod <- shared$active_model_obj
  cdf <- shared$item_params
  cfg <- interp_cfg(shared)
  amb <- paste(vapply(IRT_AMBANG_META, function(m)
    paste0(m$label_id, " = ", th_val(cfg, m$key)), character(1)), collapse = "; ")
  paste0(
    "MODEL: ", shared$active_model_name %||% "-", "\n",
    "N peserta: ", shared$n_peserta %||% "-",
    " | N butir: ", shared$n_butir %||% "-", "\n",
    "KONTEKS INSTRUMEN: ",
    if (identical(interp_konteks(shared), "non_tes"))
      "non-tes (angket/skala; kosakata 'jawaban benar/tebakan' tidak sah)"
    else "tes (hasil belajar)", "\n",
    "PARAMETER BUTIR & STATUS FIT (dihitung aplikasi, jangan diubah):\n",
    if (!is.null(cdf)) paste(capture.output(print(cdf, max = 60)), collapse = "\n") else "-\n",
    "\nAMBANG AKTIF (dipakai aplikasi untuk semua vonis): ", amb
  )
}

ai_context_skor <- function(shared) {
  te <- shared$theta_estimates
  ringkas <- NULL
  if (!is.null(te)) {
    tcols <- grep("^Theta", names(te), value = TRUE)
    ringkas <- paste(vapply(tcols, function(tc) {
      v <- suppressWarnings(as.numeric(te[[tc]]))
      sprintf("%s: rerata %.3f, SD %.3f, min %.3f, max %.3f", tc,
              mean(v, na.rm = TRUE), stats::sd(v, na.rm = TRUE),
              min(v, na.rm = TRUE), max(v, na.rm = TRUE))
    }, character(1)), collapse = "\n")
  }
  conv <- shared$score_conversion
  paste0(
    "MODEL: ", shared$active_model_name %||% "-", "\n",
    "METODE ESTIMASI SKOR: ", shared$metode_estimasi %||% "-", "\n",
    "RINGKASAN THETA PER DIMENSI (profil, bukan skor total):\n",
    ringkas %||% "-\n",
    "\nKONVERSI 0-100: ",
    if (!is.null(conv)) paste0("tersedia (rentang sesuai setelan pengguna).") else "belum dijalankan"
  )
}

ai_context_dif <- function(shared) {
  dd <- shared$dif_results
  mt <- shared$dif_meta
  if (is.null(dd)) return("-")
  paste0(
    "METODE: ", if (identical(mt$family %||% "", "mirt")) "LRT MIRT" else (mt$method %||% "-"),
    " | KELOMPOK: ", if (!is.null(mt$groups)) paste(mt$groups, collapse = " vs ") else "-",
    " | ALPHA: ", format(mt$alpha %||% 0.05, nsmall = 3), "\n",
    "ANCHOR (tidak diuji): ", if (length(mt$anchors %||% character(0))) paste(mt$anchors, collapse = ", ") else "-",
    " | KONVERGENSI: ", if (isTRUE(mt$converged)) "penuh" else "BELUM penuh", "\n",
    "HASIL DIF (status dihitung aplikasi, Holm dalam butir lalu FDR antar butir; jangan diubah):\n",
    paste(capture.output(print(dd, max = 60)), collapse = "\n")
  )
}

ai_context_unidim <- function(shared) {
  uni <- shared$unidim_results
  cfg <- interp_cfg(shared)
  head <- paste0(
    "MODEL: ", shared$active_model_name %||% "-", " | JENIS ANALISIS: ",
    shared$jenis_analisis %||% "-", "\n",
    "N peserta: ", shared$n_peserta %||% "-", " | N butir: ", shared$n_butir %||% "-", "\n",
    "AMBANG EVR aplikasi: ", th_val(cfg, "rasio_eigen"),
    " | ECV esensial: 0.70 | DETECT: <0.20 esensial, 0.20-0.40 lemah, >0.40 moderat-kuat\n")
  if (is.null(uni))
    return(paste0(head, "UJI UNIDIMENSIONALITAS: belum dijalankan pada sesi ini (tombol Cek Unidimensionalitas di halaman Pemilihan Model)."))
  if (!is.null(uni$error))
    return(paste0(head, "UJI UNIDIMENSIONALITAS GAGAL: ", uni$error))
  rows <- uni$rows
  baris <- if (!is.null(rows) && nrow(rows)) paste(capture.output(print(rows, max = 60)), collapse = "\n") else "-"
  dets <- uni$details
  det_txt <- if (!is.null(dets) && length(dets)) paste(vapply(seq_along(dets), function(k) {
    d <- dets[[k]]; nm <- names(dets)[k] %||% paste0("Dimensi ", k)
    paste0(nm, ": MAP m=", d$step_1_map$m_min %||% "-",
           " (nilai ", d$step_1_map$map_min_value %||% "-",
           ") | EVR=", d$step_2_evr$evr %||% "-",
           " (lambda1=", d$step_2_evr$eigenvalue_1 %||% "-", ", lambda2=", d$step_2_evr$eigenvalue_2 %||% "-", ")",
           " | ECV=", d$step_3_ecv$ecv_value %||% "-",
           " | DETECT=", if (isTRUE(d$step_4_detect$available)) d$step_4_detect$detect else "tidak tersedia",
           " | Analisis paralel menyarankan ", d$step_0_parallel$n_factors_pa %||% "-",
           " faktor | Vonis: ", d$final_verdict$status %||% "-",
           " | Basis vonis: ", d$final_verdict$rule_basis %||% "-")
  }, character(1)), collapse = "\n") else "-"
  paste0(head,
         "HASIL UJI UNIDIMENSIONALITAS per dimensi (dihitung aplikasi, jangan diubah):\n",
         baris, "\nRINCIAN PER DIMENSI:\n", det_txt)
}

ai_context_ld <- function(shared) {
  ld <- shared$ld_results
  cfg <- interp_cfg(shared)
  meth <- ld$method %||% "-"
  thr <- if (identical(meth, "LD")) paste0("alpha LD = ", th_val(cfg, "alpha_ld"))
    else paste0("|Q3| > ", th_val(cfg, "q3_flag"))
  head <- paste0(
    "MODEL: ", shared$active_model_name %||% "-", "\n",
    "METODE INDEPENDENSI LOKAL: ", meth, " | AMBANG: ", thr, "\n")
  if (is.null(ld))
    return(paste0(head, "UJI INDEPENDENSI LOKAL: belum dijalankan pada sesi ini (tombol Cek Independensi Lokal di halaman Pemilihan Model)."))
  if (!is.null(ld$error))
    return(paste0(head, "UJI INDEPENDENSI LOKAL GAGAL: ", ld$error))
  prs <- ld$pairs
  prs_txt <- if (is.data.frame(prs) && nrow(prs)) paste(capture.output(print(head(as.data.frame(prs), 30), max = 30)), collapse = "\n") else "-"
  paste0(head,
         "RINGKASAN: ", ld$n_flag %||% "-", " dari ", ld$n_pairs %||% "-",
         " pasangan butir melampaui kriteria | statistik terbesar: ",
         ld$max_label %||% "-", " = ", ld$max_val %||% "-", "\n",
         "PASANGAN TERINDIKASI (dihitung aplikasi, jangan diubah):\n", prs_txt)
}

# ---- Eksekusi --------------------------------------------------------------------
# Resolusi konfigurasi model AKTIF:
#   shared$ai_active: id provider terkenal ("gemini"...) atau "custom:<idx>"
#   shared$ai_famous: list per provider terkenal (model, key, base_url)
#   shared$ai_custom: list slot kustom (nama, base_url, key, model)
ai_resolve_cfg <- function(shared) {
  act <- shared$ai_active %||% "gemini"
  if (grepl("^custom:", act)) {
    idx <- suppressWarnings(as.integer(sub("^custom:", "", act)))
    slots <- shared$ai_custom %||% list()
    s <- if (!is.null(idx) && idx >= 1L && idx <= length(slots)) slots[[idx]] else NULL
    if (is.null(s)) return(NULL)
    return(list(
      provider = "custom",
      label    = if (nzchar(s$nama %||% "")) s$nama else paste0("Kustom ", idx),
      model    = s$model %||% "",
      key      = s$key %||% "",
      base_url = s$base_url %||% ""
    ))
  }
  f <- (shared$ai_famous %||% list())[[act]] %||% list()
  p <- ai_provider_irt(act)
  if (is.null(p)) return(NULL)
  list(
    provider = act,
    label    = p$label,
    model    = if (nzchar(f$model %||% "")) f$model else p$model,
    key      = f$key %||% "",
    base_url = if (nzchar(f$base_url %||% "")) f$base_url else p$base
  )
}

ai_cfg_ok <- function(shared) {
  cfg <- ai_resolve_cfg(shared)
  if (is.null(cfg) || !isTRUE(shared$ai_mode)) return(FALSE)
  if (is.null(cfg$model) || !nzchar(cfg$model)) return(FALSE)
  if (identical(cfg$provider, "custom")) return(nzchar(cfg$base_url %||% ""))
  nzchar(cfg$key %||% "")
}

ai_request_one <- function(cfg, prompt, system, temperature = 0.2,
                           max_tokens = 4096, timeout = 120, lang = "id") {
  tt <- function(id_txt, en_txt) ai_msg(lang, id_txt, en_txt)
  if (!requireNamespace("curl", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE))
    return(list(ok = FALSE,
                message = tt("Paket curl/jsonlite belum terpasang; fitur AI tidak dapat dipakai.",
                             "Packages curl/jsonlite are not installed; AI features are unavailable.")))
  p <- ai_provider_irt(cfg$provider)
  kind <- p$kind
  base <- sub("/+$", "", if (identical(cfg$provider, "custom")) cfg$base_url else p$base)
  sys <- if (is.null(system) || !nzchar(system)) ai_system_prompt(NULL) else system
  model_id <- cfg$model %||% ""
  # Konfigurasi thinking Gemini: 2.5-flash dapat dimatikan total (cepat);
  # keluarga Gemini 3 memakai level "low" bila API mendukung, dan bila
  # ditolak akan diulang tanpa thinkingConfig (lihat fallback di bawah).
  thinking_mode <- "none"
  if (identical(kind, "gemini")) {
    url <- sprintf("%s/models/%s:generateContent", base,
                   utils::URLencode(model_id, reserved = TRUE))
    hdr <- c(`Content-Type` = "application/json", `x-goog-api-key` = cfg$key %||% "")
    if (grepl("gemini-2\\.5-flash", model_id, ignore.case = TRUE)) thinking_mode <- "budget0"
    else if (grepl("gemini-3", model_id, ignore.case = TRUE)) thinking_mode <- "level_low"
  } else {
    url <- paste0(base, "/chat/completions")
    hdr <- c(`Content-Type` = "application/json")
    if (nzchar(cfg$key %||% "")) hdr[["Authorization"]] <- paste("Bearer", cfg$key)
  }
  openai_max_field <- "max_tokens"
  include_temperature <- TRUE
  use_thinking <- TRUE
  cur_max <- max_tokens
  attempt <- 0L
  last_reason <- ""
  repeat {
    attempt <- attempt + 1L
    if (identical(kind, "gemini")) {
      gc <- list(temperature = temperature, maxOutputTokens = cur_max)
      if (isTRUE(use_thinking)) {
        if (identical(thinking_mode, "budget0"))
          gc$thinkingConfig <- list(thinkingBudget = 0)
        else if (identical(thinking_mode, "level_low"))
          gc$thinkingConfig <- list(thinkingLevel = "low")
      }
      body <- list(
        contents = list(list(role = "user", parts = list(list(text = prompt)))),
        generationConfig = gc,
        systemInstruction = list(parts = list(list(text = sys)))
      )
    } else {
      body <- list(
        model = model_id,
        messages = list(
          list(role = "system", content = sys),
          list(role = "user", content = prompt)
        )
      )
      if (isTRUE(include_temperature)) body$temperature <- temperature
      body[[openai_max_field]] <- cur_max
    }
    h <- curl::new_handle()
    curl::handle_setopt(h, post = TRUE,
                        postfields = as.character(jsonlite::toJSON(body, auto_unbox = TRUE)),
                        timeout = timeout, connecttimeout = 15, followlocation = TRUE)
    curl::handle_setheaders(h, .list = as.list(hdr))
    res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
    if (inherits(res, "error"))
      return(list(ok = FALSE, message = paste0(tt("Koneksi gagal: ", "Connection failed: "),
                                               conditionMessage(res))))
    txt <- rawToChar(res$content)
    if (res$status_code >= 300L) {
      msg <- tryCatch({
        j <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
        e <- j$error %||% j$message
        if (is.list(e)) e$message %||% "" else as.character(e)
      }, error = function(e) substr(txt, 1, 300))
      # Fallback parameter: sebagian model menolak thinkingConfig, temperature,
      # atau nama field max_tokens; ulangi dengan parameter yang kompatibel.
      retry <- FALSE
      if (identical(kind, "gemini") && isTRUE(use_thinking) &&
          grepl("thinking|unknown name|invalid json|unsupported|not supported",
                msg, ignore.case = TRUE)) {
        use_thinking <- FALSE; retry <- TRUE
      }
      if (!identical(kind, "gemini")) {
        if (identical(openai_max_field, "max_tokens") &&
            grepl("max_completion_tokens", msg, fixed = TRUE)) {
          openai_max_field <- "max_completion_tokens"; retry <- TRUE
        } else if (isTRUE(include_temperature) &&
                   grepl("temperature", msg, ignore.case = TRUE) &&
                   grepl("unsupported|not support|does not support", msg, ignore.case = TRUE)) {
          include_temperature <- FALSE; retry <- TRUE
        }
      }
      if (retry && attempt < 4L) next
      return(list(ok = FALSE, message = paste0(tt("Provider menolak (", "Provider rejected ("),
                                               res$status_code, "): ", msg)))
    }
    j <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
    if (identical(kind, "gemini")) {
      cand <- tryCatch(j$candidates[[1]], error = function(e) NULL)
      parts <- tryCatch(cand$content$parts, error = function(e) NULL)
      out <- if (is.null(parts)) NULL else
        paste(vapply(parts, function(x) if (isTRUE(x$thought)) "" else as.character(x$text %||% ""),
                     character(1)), collapse = "")
      finish <- tryCatch(as.character(cand$finishReason %||% ""), error = function(e) "")
      block <- tryCatch(as.character(j$promptFeedback$blockReason %||% ""), error = function(e) "")
      reason <- trimws(paste0(if (nzchar(finish)) paste0("finishReason=", finish) else "",
                              if (nzchar(block)) paste0(" blockReason=", block) else ""))
    } else {
      ch <- tryCatch(j$choices[[1]], error = function(e) NULL)
      ct <- tryCatch(ch$message$content, error = function(e) NULL)
      if (is.list(ct))
        ct <- paste(vapply(ct, function(x) as.character(x$text %||% ""), character(1)), collapse = "")
      out <- if (is.null(ct)) NULL else as.character(ct)[1]
      finish <- tryCatch(as.character(ch$finish_reason %||% ""), error = function(e) "")
      reason <- if (nzchar(finish)) paste0("finishReason=", finish) else ""
    }
    if (!is.null(out) && length(out) == 1L && nzchar(trimws(out)))
      return(list(ok = TRUE, text = trimws(out)))
    last_reason <- reason
    # Teks kosong/terpotong: ulangi sekali dengan batas token lebih besar
    # (model reasoning memakai sebagian jatah output untuk token pikirannya).
    if (attempt < 2L) {
      cur_max <- min(max(4096L, cur_max * 2L), 8192L)
      next
    }
    break
  }
  list(ok = FALSE, message = paste0(
    tt("Model tidak mengembalikan teks", "The model returned no text"),
    if (nzchar(last_reason)) paste0(" (", last_reason, ")") else "",
    " \u2014 ", tt("coba model lain atau naikkan batas token.",
                  "try another model or raise the token limit.")))
}

# Post-check: angka dalam jawaban harus ada di konteks
ai_postcheck <- function(answer, context, lang = "id") {
  nums <- regmatches(answer, gregexpr("[0-9]+(?:[.][0-9]+)?", answer))[[1]]
  nums <- unique(nums[nchar(nums) >= 2L])
  ctx_num <- regmatches(context, gregexpr("[0-9]+(?:[.][0-9]+)?", context))[[1]]
  tak_ada <- nums[!nums %in% ctx_num]
  if (length(tak_ada) == 0L) NULL else
    paste0(ai_msg(lang,
                  "\u26A0 Angka berikut tidak ditemukan di konteks, periksa: ",
                  "\u26A0 The following numbers were not found in the context, check: "),
           paste(utils::head(tak_ada, 8), collapse = ", "))
}

# Satu permintaan interpretasi/chat
ai_ask <- function(shared, prompt, context, extra_system = NULL, lang = NULL) {
  lang <- lang %||% shared$lang %||% "id"
  if (!ai_cfg_ok(shared))
    return(list(ok = FALSE,
                message = ai_msg(lang,
                                 "Mode AI belum aktif atau pengaturan belum lengkap (buka Pengaturan AI).",
                                 "AI mode is not active or settings are incomplete (open AI Settings).")))
  cfg <- ai_resolve_cfg(shared)
  sys <- ai_system_prompt(lang, extra_system)
  r <- ai_request_one(cfg, prompt, sys, lang = lang)
  if (!isTRUE(r$ok)) return(r)
  list(ok = TRUE, text = r$text, note = ai_postcheck(r$text, context, lang = lang),
       via = cfg$model %||% "")
}

# ---- Chat state ------------------------------------------------------------------
ai_chat_get <- function(shared, key) shared$ai_chat[[key]] %||% list()

ai_chat_add <- function(shared, key, role, text) {
  hist <- ai_chat_get(shared, key)
  hist[[length(hist) + 1L]] <- list(role = role, text = text)
  shared$ai_chat[[key]] <- hist
  invisible(NULL)
}

ai_chat_render <- function(chat, l = "id", ns = NULL, suffix = "",
                           selected_text = NULL, ctx = NULL) {
  if (length(chat) == 0) return(
    div(style = "color: var(--text-muted); font-size: 0.85em; padding: 10px;",
        tr_text("Belum ada percakapan. Ajukan pertanyaan tentang hasil dan interpretasi.", l)))
  tagList(lapply(seq_along(chat), function(i) {
    m <- chat[[i]]
    if (identical(m$role, "user")) {
      div(style = "text-align:right; margin-bottom:8px;",
          span(class = "ai-chat-user-bubble", style = "display:inline-block; max-width:85%; text-align:left; background:var(--accent-light, #e8f0fe); padding:8px 12px; border-radius:12px 12px 2px 12px; font-size:0.9em;", m$text))
    } else {
      is_err <- startsWith(as.character(m$text), paste0("(", "\u26A0"))
      is_sel <- !is.null(selected_text) && nzchar(selected_text) &&
        identical(as.character(m$text), as.character(selected_text))
      ctrl <- if (is_err) {
        div(style = "font-size:0.74em; color:var(--text-muted); margin-top:3px;",
            tr_text("Pesan galat tidak dapat dipakai.", l))
      } else if (is_sel) {
        div(style = "margin-top:4px;",
            tags$span(class = "btn btn-success btn-sm",
                      style = "font-size:0.76em; padding:2px 10px; pointer-events:none;",
                      tags$i(class = "fa-solid fa-circle-check", style = "margin-right:5px;"),
                      tr_text("Dipakai untuk laporan", l)))
      } else {
        note_now <- if (!is.null(ctx) && nzchar(ctx))
          tryCatch(ai_postcheck(m$text, ctx, lang = l), error = function(e) NULL) else NULL
        btn <- actionButton(
          ns(paste0("ai_use_msg", suffix, "_", i)),
          tagList(tags$i(class = "fa-solid fa-circle-check", style = "margin-right:5px;"),
                  tr_text("Pakai untuk laporan", l)),
          class = "btn btn-outline-success btn-sm",
          style = "font-size:0.76em; padding:2px 10px;",
          disabled = !is.null(note_now),
          title = if (!is.null(note_now)) tr_text("Angka pada jawaban ini tidak cocok dengan konteks", l) else NULL)
        tagList(
          div(style = "margin-top:4px;", btn),
          if (!is.null(note_now))
            div(style = "font-size:0.74em; color:var(--text-muted); margin-top:2px;", note_now)
        )
      }
      div(style = "text-align:left; margin-bottom:10px;",
          span(class = "ai-chat-ai-bubble", style = "display:inline-block; max-width:88%; text-align:left; background:var(--bg-section, #f6f8fc); border:1px solid var(--border-light); padding:8px 12px; border-radius:12px 12px 12px 2px; font-size:0.9em; white-space:pre-wrap;", m$text),
          ctrl)
    }
  }))
}

# ---- Modal chat (UI + server; dipakai tiap modul) --------------------------------
# suffix membedakan id internal bila dua chat hidup dalam modul yang sama
# (mis. Unidimensionalitas & Independensi Lokal di halaman Pemilihan Model).
ai_chat_modal_ui <- function(ns, key_label, chips = character(0), l = "id", use_aktif = TRUE, suffix = "") {
  chip_id <- function(i) paste0("ai_chip", suffix, "_", i)
  modalDialog(
    title = tagList(tags$i(class = "fa-solid fa-comments"),
                    " ", tr_text("Chat Interpretasi", l), " \u2014 ", tr_text(key_label, l)),
    size = "l", easyClose = TRUE, footer = NULL,
    div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:10px;",
        tags$i(class = "fa-solid fa-paperclip", style = "margin-right:5px;"),
        tr_text("Konteks aktif: hasil analisis bagian ini + ambang aktif + model. AI tidak mengubah status FIT/DIF.", l)),
    div(style = "max-height: 45vh; overflow-y:auto; padding:6px; border:1px solid var(--border-light); border-radius:8px; margin-bottom:10px;",
        uiOutput(ns(paste0("ai_chat_body", suffix)))),
    if (length(chips)) div(style = "margin-bottom:8px;",
      lapply(seq_along(chips), function(i)
        actionButton(ns(chip_id(i)), tr_text(chips[i], l),
                     class = "btn btn-outline-secondary btn-sm", style = "margin: 0 4px 4px 0; font-size:0.78em;"))),
    div(style = "display:flex; gap:8px; align-items:flex-start;",
        textAreaInput(ns(paste0("ai_chat_in", suffix)), NULL,
                      placeholder = tr_text("Ketik pertanyaan\u2026", l),
                      rows = 2, width = "100%"),
        actionButton(ns(paste0("ai_chat_send", suffix)), tagList(tags$i(class = "fa-solid fa-paper-plane")),
                     class = "btn btn-primary")),
    tags$div(style = "margin-top:10px; text-align:left;",
             div(style = "font-size:0.78em; color:var(--text-muted); margin-bottom:6px;",
                 tr_text("Klik \"Pakai untuk laporan\" pada jawaban AI yang ingin dipakai di laporan; jawaban terpilih ditandai.", l)),
             actionButton(ns(paste0("ai_chat_use", suffix)),
                          tagList(tags$i(class = "fa-solid fa-circle-check", style = "margin-right:5px;"),
                                  tr_text("Pakai jawaban terakhir", l)),
                          disabled = !isTRUE(use_aktif),
                          class = "btn btn-success btn-sm"))
  )
}

# Server chat: dipanggil dari modul dengan context_fn() dan chips
ai_chat_server <- function(input, output, session, shared, key, key_label,
                           context_fn, chips = character(0), l_fn = function() "id",
                           suffix = "") {
  ns <- session$ns
  chip_id <- function(i) paste0("ai_chip", suffix, "_", i)

  # Post-check jawaban AI terakhir terhadap konteks saat ini (guardrail:
  # jawaban berangka di luar konteks TIDAK boleh dipakai untuk laporan).
  ai_last_note <- function() {
    hist <- ai_chat_get(shared, key)
    last <- Filter(function(m) identical(m$role, "ai"), hist)
    if (!length(last)) return(list(has = FALSE, note = NULL))
    ctx_now <- tryCatch(context_fn(), error = function(e) "")
    list(has = TRUE, note = ai_postcheck(last[[length(last)]]$text, ctx_now, lang = l_fn()))
  }
  upd_use_btn <- function() {
    st <- ai_last_note()
    tryCatch({
      if (isTRUE(st$has) && is.null(st$note)) shinyjs::enable(session$ns(paste0("ai_chat_use", suffix)))
      else shinyjs::disable(session$ns(paste0("ai_chat_use", suffix)))
    }, error = function(e) NULL)
  }

  observeEvent(input[[paste0("ai_chat_open", suffix)]], {
    # Chat hanya tersedia saat Mode AI aktif.
    if (!isTRUE(shared$ai_mode)) return()
    st0 <- ai_last_note()
    showModal(ai_chat_modal_ui(ns, key_label, chips, l_fn(),
                               use_aktif = isTRUE(st0$has) && is.null(st0$note),
                               suffix = suffix))
    upd_use_btn()
  })

  render_body <- function() {
    ctx_now <- tryCatch(context_fn(), error = function(e) "")
    ai_chat_render(ai_chat_get(shared, key), l_fn(), ns = ns, suffix = suffix,
                   selected_text = shared$ai_interpretasi[[key]], ctx = ctx_now)
  }
  refresh_body <- function() {
    tryCatch({
      output[[paste0("ai_chat_body", suffix)]] <- renderUI({ render_body() })
    }, error = function(e) NULL)
  }

  output[[paste0("ai_chat_body", suffix)]] <- renderUI({
    render_body()
  })

  # Pakai jawaban AI tertentu (indeks pesan di riwayat chat) sebagai
  # interpretasi bagian ini — dipakai tombol per-jawaban dan tombol terakhir.
  use_answer <- function(idx, close_modal = FALSE) {
    l_use <- l_fn()
    hist <- ai_chat_get(shared, key)
    if (length(idx) != 1L || is.na(idx) || idx < 1L || idx > length(hist))
      return(invisible(NULL))
    m <- hist[[idx]]
    if (!identical(m$role, "ai")) return(invisible(NULL))
    txt <- as.character(m$text)
    if (startsWith(as.character(txt), paste0("(", "\u26A0"))) {
      showNotification(ai_msg(l_use,
                              "Jawaban terpilih adalah pesan galat, bukan interpretasi; minta jawaban baru.",
                              "The selected answer is an error message, not an interpretation; request a new answer."),
                       type = "warning", duration = 6)
      return(invisible(NULL))
    }
    ctx_now <- tryCatch(context_fn(), error = function(e) "")
    note_now <- ai_postcheck(txt, ctx_now, lang = l_use)
    if (!is.null(note_now)) {
      showNotification(paste0(ai_msg(l_use,
                                     "Jawaban AI belum dapat dipakai untuk laporan: ",
                                     "The AI answer cannot yet be used for the report: "),
                              note_now,
                              ai_msg(l_use,
                                     " Minta jawaban baru yang hanya memakai angka dari konteks.",
                                     " Ask for a new answer that uses only numbers from the context.")),
                       type = "error", duration = 8)
      return(invisible(NULL))
    }
    shared$ai_interpretasi[[key]] <- txt
    shared$ai_use_tick <- Sys.time()
    if (isTRUE(close_modal)) removeModal()
    refresh_body()
    showNotification(tr_text("Interpretasi bagian ini kini memakai jawaban AI (ikut masuk laporan).", l_use),
                     type = "message", duration = 7)
    invisible(NULL)
  }

  # Tombol "Pakai untuk laporan" pada tiap jawaban AI di riwayat chat
  for (i in seq_len(200L)) local({
    ii <- i
    observeEvent(input[[paste0("ai_use_msg", suffix, "_", ii)]],
                 use_answer(ii), ignoreInit = TRUE)
  })

  # kirim (tombol atau chip)
  send <- function(txt) {
    txt <- trimws(txt)
    if (!nzchar(txt)) return()
    l_chat <- l_fn()
    if (!ai_cfg_ok(shared)) {
      showNotification(ai_msg(l_chat,
                              "Mode AI belum aktif / pengaturan belum lengkap. Buka Pengaturan AI di sidebar.",
                              "AI mode is not active / settings are incomplete. Open AI Settings in the sidebar."),
                       type = "warning", duration = 6)
      return()
    }
    ctx <- tryCatch(context_fn(), error = function(e) "")
    ai_chat_add(shared, key, "user", txt)
    hist <- ai_chat_get(shared, key)
    # Batasi riwayat yang dikirim ke model (12 pesan terakhir) agar prompt
    # tidak membengkak dan respons tetap cepat.
    hist_prompt <- utils::tail(hist, 12L)
    instr <- ai_msg(l_chat,
      "Lanjutkan sebagai asisten (balas PESAN TERAKHIR saja). Susun jawaban sebagai paragraf mengalir dengan urutan: (1) ringkasan vonis, (2) bukti numerik terpenting dari konteks, (3) implikasi dan keterbatasan. Tanpa judul atau label bagian.",
      "Continue as the assistant (answer the LAST MESSAGE only). Write flowing paragraphs in this order: (1) summary verdict, (2) key numerical evidence from the context, (3) implication and limitation. No headings or section labels.")
    prompt <- paste0("KONTEKS HASIL:\n", ctx, "\n\nRIWAYAT PERCAKAPAN:\n",
                     paste(vapply(hist_prompt, function(m) paste0(toupper(m$role), ": ", m$text), character(1)),
                           collapse = "\n"),
                     "\n\n", instr)
    withProgress(message = tr_text("AI sedang menulis\u2026", l_chat), value = 0.4, {
      r <- tryCatch(ai_ask(shared, prompt, ctx, lang = l_chat), error = function(e)
        list(ok = FALSE, message = conditionMessage(e)))
    })
    if (isTRUE(r$ok)) {
      txt_out <- r$text
      if (!is.null(r$note)) txt_out <- paste0(txt_out, "\n\n", r$note)
      ai_chat_add(shared, key, "ai", txt_out)
    } else {
      ai_chat_add(shared, key, "ai", paste0("(\u26A0 ", r$message, ")"))
    }
    # refresh body modal
    refresh_body()
    upd_use_btn()
  }

  observeEvent(input[[paste0("ai_chat_send", suffix)]], send(input[[paste0("ai_chat_in", suffix)]]))
  observeEvent(input[[paste0("ai_chat_in", suffix)]], {
    txt_in <- input[[paste0("ai_chat_in", suffix)]]
    if (!is.null(txt_in) && grepl("\n$", txt_in)) send(txt_in)
  }, ignoreNULL = TRUE)
  for (i in seq_along(chips)) local({
    ii <- i
    observeEvent(input[[chip_id(ii)]], send(tr_text(chips[ii], l_fn())))
  })

  # tombol bawah: pakai jawaban AI terakhir sebagai interpretasi bagian ini
  observeEvent(input[[paste0("ai_chat_use", suffix)]], {
    hist <- ai_chat_get(shared, key)
    ai_idx <- which(vapply(hist, function(m) identical(m$role, "ai"), logical(1)))
    if (!length(ai_idx)) {
      showNotification(tr_text("Belum ada jawaban AI untuk dipakai.", l_fn()),
                       type = "warning", duration = 5)
      return()
    }
    use_answer(ai_idx[length(ai_idx)], close_modal = TRUE)
  })
}

# Tombol toolbar AI (ditaruh di kartu interpretasi).
# Hanya tampil/aktif saat Mode AI ON (aktif = isTRUE(shared$ai_mode)).
ai_toolbar_ui <- function(ns, l = "id", suffix = "", aktif = TRUE) {
  if (!isTRUE(aktif)) return(NULL)
  div(
    style = "display:flex; justify-content:flex-end; gap:8px; margin-top:8px;",
    conditionalPanel(
      condition = "true",  # panel dikendalikan pemanggil bila perlu
      tagList(
        actionButton(ns(paste0("btn_ai_interp", suffix)),
                     tagList(tags$i(class = "fa-solid fa-robot", style = "margin-right:5px;"),
                             tr_text("Interpretasi AI", l)),
                     class = "btn btn-outline-primary btn-sm"),
        actionButton(ns(paste0("ai_chat_open", suffix)),
                     tagList(tags$i(class = "fa-solid fa-comments", style = "margin-right:5px;"),
                             tr_text("Chat", l)),
                     class = "btn btn-outline-secondary btn-sm")
      )
    )
  )
}
