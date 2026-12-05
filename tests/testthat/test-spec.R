# 0.35.0：物件規格（第三代 kits 的規格裡 1.0 不會改的部分）。每個主要函數的結果都要通過 validate_kits()

set.seed(11)
betas <- list(a1 = -2, a2 = -1, a3 = c(-0.5, 0.5), a4 = 0, a5 = c(0.5, 1.5), a6 = 2, a7 = 3)
A <- kits_sim(rnorm(500, 0), betas[1:5], seed = 1)
B <- kits_sim(rnorm(500, 2), betas[3:7], prefix = "q", seed = 2)

test_that("the main results pass the spec", {
  ia <- kits_item(A, scale = "A")
  ib <- kits_item(B, scale = "B")
  age <- runif(800, 3, 24)
  D <- 20 + 15 * log(age) + rnorm(800, 0, 3)
  objs <- list(
    resp = kits_resp(A),
    item = ia,
    subj = kits_subj(A, ia),
    kits = kits_omni(A),
    link = kits_linking(ib, ia, n_boot = 10),
    link_anchors = suppressWarnings(kits_linking(list(
      lan = kits_item(kits_resp(dplyr::filter(kitm03$responses, domain == "lan")), scale = "lan M03"),
      motor = kits_item(kits_resp(dplyr::filter(kitm03$responses, domain == "motor")), scale = "motor M03")),
      kits_anchors())),
    converted = kits_convert(kits_subj(B, ib), kits_linking(ib, ia, n_boot = 10)),
    drift = suppressMessages(kits_drift(A, ia)),
    norms = kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1)),
    dif = suppressMessages(kits_dif(A, ia, group = rep(c("b", "g"), 250)))
  )
  for (nm in names(objs)) {
    expect_no_error(validate_kits(objs[[nm]]), message = nm)
  }
})

test_that("kits_link keeps n_failed: a count with resamples, NA without (spec 2.5)", {
  ia <- kits_item(A, scale = "A")
  ib <- kits_item(B, scale = "B")
  boot <- kits_linking(ib, ia, n_boot = 10)
  expect_true("n_failed" %in% names(boot))
  expect_true(is.numeric(boot$n_failed) && boot$n_failed >= 0)
  expect_equal(nrow(boot$draws), 10 - boot$n_failed)
  none <- kits_linking(ib, ia)
  expect_true("n_failed" %in% names(none))
  expect_true(is.na(none$n_failed))
  bad <- boot
  bad$n_failed <- NULL
  expect_error(validate_kits(bad), "n_failed", class = "kits_error_spec")
})

test_that("validate_kits names what is missing", {
  ia <- kits_item(A, scale = "A")
  bad <- ia
  bad$design <- NULL
  expect_error(validate_kits(bad), "design", class = "kits_error_spec")
  bad <- ia
  bad$diagnostics$id <- NA
  expect_error(validate_kits(bad), "no id", class = "kits_error_spec")
  expect_error(validate_kits(data.frame(a = 1)), "not a kits result", class = "kits_error_spec")
})
