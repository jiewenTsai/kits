# 0.32.4: algo_esf() uses psychotools; psychotools also gives an outside check of the CML

test_that("algo_esf() (psychotools) equals the CML polynomial of kits", {
  betas <- list(a1 = c(-1, 0.5), a2 = 0.3, a3 = c(-0.5, 0, 1), a4 = -0.2, a5 = c(2, 3))
  esf <- algo_esf(betas)
  expect_equal(esf$log_gamma, kits:::cml_log_gamma(betas), tolerance = 1e-12)
  for (i in names(betas)) {
    rest <- kits:::cml_log_gamma(betas[setdiff(names(betas), i)])
    expect_equal(esf$log_gamma_rest[i, seq_along(rest)], rest, tolerance = 1e-12)
  }
  # one item: P(X = x | r) is 1 at x = r
  one <- algo_esf(list(a1 = c(-1, 0.5)))
  expect_equal(one$prob$a1, diag(3), tolerance = 1e-14)
})

test_that("kits_item() equals psychotools::pcmodel() (CML of the PCM)", {
  betas <- list(a1 = c(-1, 0.5), a2 = 0.3, a3 = c(-0.5, 0, 1), a4 = -0.2)
  X <- kits_sim(stats::rnorm(500), betas, seed = 2)
  item <- suppressMessages(kits_item(X, scale = "s"))
  tp <- psychotools::threshpar(psychotools::pcmodel(X), type = "mode", ref = NULL)
  beta <- unlist(tp, use.names = FALSE)
  k <- item$fit$coef
  # pcmodel() stops optim() at its own tolerance
  expect_equal(k$beta - mean(k$beta), beta - mean(beta), tolerance = 1e-5)
  expect_equal(k$beta_se, unname(sqrt(diag(vcov(tp)))), tolerance = 1e-5)
})
