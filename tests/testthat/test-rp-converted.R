# coef(item, rp = ) 對換算過的 item：在校準的量尺上算 RP，再套用同樣的連結
# （和「先算 RP 的門檻表再換算」相同）

rp_items <- function() {
  set.seed(11)
  betas <- list(a1 = c(-1.5, -0.5), a2 = c(-0.5, 0.5), a3 = 0, a4 = c(0.5, 1.2), a5 = -1, a6 = 1)
  X1 <- kits_sim(rnorm(400), betas, seed = 1)
  X2 <- kits_sim(rnorm(400, 0.6, 1.1), betas, seed = 2)
  item1 <- kits_item(X1, scale = "lan M03")
  item2 <- kits_item(X2, scale = "lan M36")
  link <- suppressMessages(kits_linking(item2, item1, n_boot = 0))
  list(item1 = item1, item2 = item2, link = link)
}

test_that("RP thresholds of a converted item equal the converted RP thresholds", {
  r <- rp_items()
  conv <- suppressMessages(kits_convert(r$item2, r$link))
  for (rp in c(0.65, 0.8)) {
    got <- coef(conv, rp = rp)
    want <- suppressMessages(kits_convert(coef(r$item2, rp = rp), r$link))
    expect_equal(got$thr, want$thr, tolerance = 1e-12)
    expect_equal(got$thr_se, want$thr_se, tolerance = 1e-12)
    expect_identical(attr(got, "rp"), rp)
    expect_identical(kits_scale(got), kits_scale(conv$thresholds))
  }
  # RP50 走同一條路，等於換算後的門檻
  back <- kits:::item_thresholds_rp(conv, 0.5)
  for (i in seq_len(nrow(conv$info$links))) {
    back <- kits:::convert_one(back, conv$info$links$intercept[i], conv$info$links$slope[i])
  }
  expect_equal(back$thr, coef(conv)$thr, tolerance = 1e-10)
})

test_that("a converted item gives an RP item table", {
  r <- rp_items()
  conv <- suppressMessages(kits_convert(r$item2, r$link))
  tab <- as.data.frame(conv, what = "table", rp = 0.8)
  expect_identical(attr(tab, "rp"), 0.8)
  thr80 <- coef(conv, rp = 0.8)
  first <- thr80[thr80$item_score == 1, ]
  expect_equal(tab$D[match(first$item_id, tab$item_id)], first$thr, tolerance = 1e-12)
})
