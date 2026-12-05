# 0.34.0: names fixed before 1.0 (kits_info() -> kits_provenance(), both gone in 1.0); first arguments x / item;
# data_from, data_to; kits_dif_combine() takes two or more cohorts. Old names warn and still work.

dep <- function(expr) expect_warning(expr, class = "kits_warning_deprecated")

betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
X <- kits_sim(seq(-3, 3, length.out = 300), betas, seed = 1)
item <- kits_item(X, scale = "demo")

test_that("kits 1.0: kits_info() and kits_provenance() are gone; the record is x$info", {
  expect_false(any(c("kits_info", "kits_provenance") %in% getNamespaceExports("kits")))
  expect_s3_class(item$info, "kits_info")
})

test_that("old first-argument names still work, with a warning, and positional arguments stay in place", {
  D <- c(10, 12, 15, 20, 22, 25)
  wave <- rep(c(12, 24), 3)
  dep(a <- kits_norm_screen(d = D, wave))
  expect_identical(a$waves, kits_norm_screen(D, wave)$waves)
  expect_identical(a$normed, kits_norm_screen(x = D, wave_m = wave)$normed)
  s <- kits_subj(X, item, persons = data.frame(visit_id = rownames(X), wave_m = rep(c(12, 24), 150)))
  dep(v <- kits_vertical(s = s))
  expect_identical(v, kits_vertical(x = s))   # the recorded call names `x`
})

test_that("kits_dif_combine(): two cohorts as before, three or more by the same rule", {
  d1 <- dplyr::tibble(item_id = c("a1", "a2", "a3", "a4"), dif = c(0.1, 0.5, 0.4, -0.5))
  d2 <- dplyr::tibble(item_id = c("a1", "a2", "a3", "a5"), dif = c(0.2, 0.1, -0.2, 0.6))
  d3 <- dplyr::tibble(item_id = c("a1", "a2", "a5"), dif = c(-0.4, 0.2, 0.1))
  two <- kits_dif_combine(d1, d2)
  expect_identical(names(two), c("item_id", "dif_d1", "dif_d2", "dir_d1", "dir_d2", "DIF"))
  expect_identical(two$DIF, c("none", "favors girls", "inconsistent", "favors boys", "favors girls"))
  three <- kits_dif_combine(M03 = d1, M36 = d2, M60 = d3)
  expect_identical(names(three)[2:4], c("dif_M03", "dif_M36", "dif_M60"))
  # a1: 0.1, 0.2, -0.4 -> opposite signs, one beyond 0.3; a2: all positive, beyond -> girls
  expect_identical(three$DIF[three$item_id == "a1"], "inconsistent")
  expect_identical(three$DIF[three$item_id == "a2"], "favors girls")
  expect_identical(three$DIF[three$item_id == "a4"], "favors boys")
  expect_error(kits_dif_combine(d1), "at least two", class = "kits_error_input")
  expect_error(kits_dif_combine(d1, d2, d3, cohorts = c("x", "y")), "3 different names", class = "kits_error_input")
  dep(old <- kits_dif_combine(d1 = d1, d2 = d2))
  expect_identical(old, two)
})
