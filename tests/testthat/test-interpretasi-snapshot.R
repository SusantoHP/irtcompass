# Snapshot teks interpretasi: perubahan redaksi builder harus disengaja
# (perbarui snapshot dengan snapshot_accept() bila memang dikehendaki).
cfg <- irtcompass:::interp_cfg(list(interp = NULL))
t_tes <- irtcompass:::ik_terms("tes")

test_that("reliabilitas: verdict per tier (ID/EN)", {
  expect_snapshot(irtcompass:::interp_rel_text(0.85, cfg, "id"))
  expect_snapshot(irtcompass:::interp_rel_text(0.85, cfg, "en"))
  expect_snapshot(irtcompass:::interp_rel_text(0.55, cfg, "id"))
})

test_that("kecocokan butir: alpha nominal tanpa koreksi", {
  expect_snapshot(irtcompass:::interp_fit_text(20, 2, 0.05, 0.05, cfg, "id"))
  expect_snapshot(irtcompass:::interp_alfa_label(cfg, 20, "en"))
})

test_that("TIF: pita presisi berbasis reliabilitas", {
  expect_snapshot(irtcompass:::interp_tif_text(
    seq(-2, 2, by = 0.5), c(0.5, 2, 5, 9, 11, 9, 5, 2, 0.5), cfg, "id", t_tes))
})

test_that("butir dikotomus: teks per butir", {
  expect_snapshot(irtcompass:::interp_item_text(
    "I1", 1.2, 0.3, cfg, "id", t_tes, fit = "FIT", alpha_eff = 0.05))
  expect_snapshot(irtcompass:::interp_item_text(
    "I2", 0.2, -2.0, cfg, "en", t_tes, fit = "Tidak FIT", alpha_eff = 0.05))
})

test_that("sebaran theta dan metode estimasi", {
  expect_snapshot(irtcompass:::interp_theta_sebaran_text(
    c(-1.2, -0.4, 0.1, 0.3, 0.8, 1.4, -0.2, 0.6), cfg, "id", t_tes, "EAP"))
  expect_snapshot(irtcompass:::interp_metode_theta_text("EAP", "en"))
})

test_that("DIF: vonis dan magnitudo per butir", {
  fake_dif <- data.frame(
    Item = "I3", Parameter = "d1", Statistic = 12.34, adj_p = 0.004,
    Delta_b = 0.42, Status = "\u26A0 DIF", stringsAsFactors = FALSE)
  expect_snapshot(irtcompass:::interp_dif_text(
    n_items = 8, n_sig = 1, alpha = 0.05, metode = "lrt", l = "id",
    dif_df = fake_dif))
})

test_that("unidimensionalitas deskriptif", {
  expect_snapshot(irtcompass:::interp_uni_text(c(10, 2, 1), cfg, "id"))
})

test_that("magnitudo misfit per butir", {
  fake_fit <- data.frame(
    Item = c("I1", "I2"), ChiSquare = c(23.456, 4.2),
    p_value = c(0.0004, 0.4),
    Status = c("\u274C Tidak FIT", "\u2714 FIT"), stringsAsFactors = FALSE)
  expect_snapshot(irtcompass:::interp_misfit_magnitudes(fake_fit, "id"))
})

test_that("peta TIF multidimensi: narasi grid", {
  df_grid <- data.frame(
    ThetaX = c(-1, 0, 1, -1, 0, 1),
    ThetaY = c(-1, -1, -1, 1, 1, 1),
    Information = c(1, 4, 2, 3, 11, 6))
  expect_snapshot(irtcompass:::interp_mirt_map_text(df_grid, cfg, "id"))
})

test_that("Wright map: cakupan dan celah butir", {
  locs <- data.frame(
    Item = c("I1", "I2", "I3"), Dimensi = c("F1", "F1", "F1"),
    b = c(-1.5, -0.2, 1.8), stringsAsFactors = FALSE)
  expect_snapshot(irtcompass:::interp_wright_text(
    list(c(-2, -1, 0, 1, 2, 2.5)), locs, cfg, "id"))
})
