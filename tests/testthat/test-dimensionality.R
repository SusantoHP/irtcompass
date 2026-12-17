# Uji dimensi: matriks 24 aturan, DETECT terpisah uni/multi, narasi dwibahasa.
# Simulasi deterministik (seed tetap); DETECT memerlukan paket sirt (Suggests).

test_that("lookup 24 kombinasi lengkap dan konsisten", {
  grid <- expand.grid(m = 0:1, e = 0:1, c = 0:1, d = 1:3)
  for (i in seq_len(nrow(grid))) {
    v <- irtcompass:::.dim_verdict_24(grid$m[i] == 1, grid$e[i] == 1,
                                     grid$c[i] == 1, grid$d[i])
    expect_false(is.null(v))
    expect_true(v$badge %in% c("success", "info", "warning", "danger"))
    expect_equal(v$irt_safe,
                 v$recommendation %in% c("Gunakan 1D-IRT",
                                         "Gunakan 1D-IRT (Abaikan MAP)"))
  }
  # Aman hanya pada baris yang secara eksplisit merekomendasikan 1D-IRT.
  expect_true(irtcompass:::.dim_verdict_24(TRUE, TRUE, TRUE, 1L)$irt_safe)
  expect_false(irtcompass:::.dim_verdict_24(TRUE, TRUE, TRUE, 3L)$irt_safe)
  expect_false(irtcompass:::.dim_verdict_24(FALSE, FALSE, FALSE, 3L)$irt_safe)
})

sim_dim <- function(N = 600L, I = 20L, multi = FALSE, seed = 42L) {
  set.seed(seed)
  b <- seq(-1.5, 1.5, length.out = I)
  if (!multi) {
    th <- stats::rnorm(N)
    d <- as.data.frame(lapply(b, function(bb)
      stats::rbinom(N, 1, stats::plogis(th - bb))))
  } else {
    h <- I %/% 2L
    F1 <- stats::rnorm(N); F2 <- 0.3 * F1 + sqrt(0.91) * stats::rnorm(N)
    d <- as.data.frame(matrix(0L, N, I))
    for (j in 1:h) d[[j]] <- stats::rbinom(N, 1, stats::plogis(F1 - b[j]))
    for (j in (h + 1L):I) d[[j]] <- stats::rbinom(N, 1, stats::plogis(F2 - b[j]))
  }
  names(d) <- paste0("I", seq_len(I))
  d
}

test_that("DETECT + vonis 24: unidimensi aman, multidimensi tidak", {
  skip_if_not_installed("sirt")
  ru <- irtcompass:::check_dimensionality(sim_dim(multi = FALSE), n_parallel = 20L)
  rm_ <- irtcompass:::check_dimensionality(sim_dim(multi = TRUE), n_parallel = 20L)
  expect_true(ru$step_4_detect$available)
  expect_true(rm_$step_4_detect$available)
  expect_lt(ru$step_4_detect$detect, 0.20)
  expect_gt(rm_$step_4_detect$detect, 0.40)
  expect_true(ru$final_verdict$irt_safe)
  expect_false(rm_$final_verdict$irt_safe)
  expect_equal(ru$final_verdict$rule_basis, "24 (MAP-EVR-ECV-DETECT)")
  expect_equal(ru$step_3_ecv$threshold, 0.70)
  expect_length(ru$scree$eigenvalues, 20L)
  expect_length(ru$scree$parallel_95, 20L)
  expect_true(all(is.finite(ru$scree$parallel_95)))
})

test_that("scree plot dapat dibangun penuh (layer terevaluasi)", {
  p <- irtcompass:::build_scree_pa_plot(
    list(Keseluruhan = list(scree = list(eigenvalues = c(5, 1, 0.5),
                                         parallel_95 = c(1.2, 1.1, 1.0)))),
    "id")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("narasi unidimensi dwibahasa menyebut DETECT dan rekomendasi", {
  detail <- list(
    step_1_map = list(m_min = 1L),
    step_2_evr = list(evr = 4.2),
    step_3_ecv = list(ecv_value = 0.82),
    step_4_detect = list(detect = 0.08),
    step_0_parallel = list(n_factors_pa = 1L),
    final_verdict = list(status = "Strictly Unidimensional", irt_safe = TRUE,
                         recommendation = "Gunakan 1D-IRT",
                         recommendation_en = "Use 1D-IRT"))
  nid <- irtcompass:::interp_unidim_narrative(detail, "id")
  nen <- irtcompass:::interp_unidim_narrative(detail, "en")
  expect_true(grepl("DETECT", nid$synthesis, fixed = TRUE))
  expect_true(grepl("DETECT", nen$synthesis, fixed = TRUE))
  expect_true(grepl("Sejalan dengan hasil Velicer's MAP", nid$synthesis, fixed = TRUE))
  expect_true(grepl("In line with Velicer's MAP", nen$synthesis, fixed = TRUE))
  expect_true(grepl("Gunakan 1D-IRT", nid$recommendation, fixed = TRUE))
  expect_true(grepl("Use 1D-IRT", nen$recommendation, fixed = TRUE))
})
