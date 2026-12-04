test_that("kits_item() stops when no fixed item stays in the calibration", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = -3)
  old <- kits_item(kits_sim(seq(-3, 3, length.out = 400), betas, seed = 1), scale = "old")
  X2 <- kits_sim(seq(-1, 5, length.out = 400), betas, seed = 2, prefix = "q")
  X2[, "a5"] <- 1L   # everyone passes the only fixed item: it is left out
  fix <- coef(old)[coef(old)$item_id == "a5", ]
  expect_error(suppressMessages(kits_item(X2, fixed_params = fix)), "stays in the calibration",
               class = "kits_error_fit")
  # one fixed item that stays is enough
  fix2 <- coef(old)[coef(old)$item_id %in% c("a5", "a1"), ]
  item <- suppressMessages(kits_item(X2, fixed_params = fix2))
  expect_equal(item$scale, "old")
  expect_equal(coef(item)$beta[coef(item)$item_id == "a1"], fix2$beta[fix2$item_id == "a1"])
})
