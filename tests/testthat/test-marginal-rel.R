test_that("kits_marginal_rel() integrates the conditional reliability over N(mu, sigma^2)", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = c(-0.5, 0.5))
  X <- kits_sim(stats::rnorm(600, 0.5, 0.8), betas, seed = 3)
  item <- kits_item(X)
  r <- rel_of(X, item)
  expect_s3_class(r, "kits_marginal_rel")
  expect_equal(nrow(r), 1)
  # the same integral by a rectangle sum on a fine grid
  info <- kits_information(item)
  grid <- seq(r$mean - 10 * r$sd, r$mean + 10 * r$sd, length.out = 20001)
  s2 <- r$sd^2
  by_hand <- sum(s2 * info(grid) / (s2 * info(grid) + 1) * stats::dnorm(grid, r$mean, r$sd)) * diff(grid[1:2])
  expect_equal(r$marginal, by_hand, tolerance = 1e-6)
  expect_equal(r$error_var, (1 - r$bechger) * stats::var(kits_subj(X, item)$theta))
  expect_true(r$converged)
})

test_that("kits_marginal_rel() weights the item patterns by their persons", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
  X <- kits_sim(stats::rnorm(400), betas, seed = 4)
  X[1:200, "a4"] <- NA
  item <- kits_item(X)
  r <- rel_of(X, item)
  expect_equal(r$n_patterns, 2)
  parms <- param_frame(item)
  one <- marginal_rel_of(r$mean, r$sd, parms, c("a1", "a2", "a3"))
  two <- marginal_rel_of(r$mean, r$sd, parms, c("a1", "a2", "a3", "a4"))
  expect_equal(r$marginal, (200 * one + 200 * two) / 400)
  expect_lt(one, two)
})

test_that("kits_marginal_rel() notes many perfect scores", {
  betas <- list(a1 = -2, a2 = -1.5, a3 = -1)
  X <- kits_sim(stats::rnorm(300, 1.5), betas, seed = 5)
  r <- rel_of(X, kits_item(X))
  d <- attr(r, "diagnostics")
  expect_gt(r$perfect, 0.15)
  expect_equal(d$status[d$check == "share of perfect"], "note")
  expect_error(kits_marginal_rel(X, kits_item(X), wave = 1), class = "kits_error_input")
})

test_that("kits_marginal_rel() gives rho_B of Bechger et al. (2003) by the raw scores", {
  taus <- list(i1 = c(-1, 0.2), i2 = c(-0.6, 0.5), i3 = c(-0.3, 0.9), i4 = c(0, 1.2))
  parms <- data.frame(item_id = rep(names(taus), lengths(taus)),
                      item_score = unlist(lapply(taus, seq_along)), beta = unlist(taus))
  # the worked example: N(0.8, 0.9^2) gives rho_B = .546
  expect_equal(bechger_rel_of(0.8, 0.9, param_frame(parms), list(names(taus)), 1), 0.546053, tolerance = 1e-5)
  # by hand on a fine grid: Var(E[WLE | theta]) / Var(WLE)
  theta <- seq(0.8 - 8 * 0.9, 0.8 + 8 * 0.9, length.out = 4001)
  w <- stats::dnorm(theta, 0.8, 0.9) / sum(stats::dnorm(theta, 0.8, 0.9))
  wle <- algo_jme(taus)$theta
  p <- algo_lw(theta, taus)
  true <- as.vector(p %*% wle)
  var_true <- sum(w * true^2) - sum(w * true)^2
  var_wle <- sum(w * as.vector(p %*% wle^2)) - sum(w * true)^2
  expect_equal(bechger_rel_of(0.8, 0.9, param_frame(parms), list(names(taus)), 1), var_true / var_wle,
               tolerance = 1e-6)
  # in the result, next to the marginal reliability
  X <- kits_sim(stats::rnorm(500, 0.8, 0.9), taus, seed = 6)
  r <- kits_marginal_rel(X, parms)
  expect_equal(r$bechger, bechger_rel_of(r$mean, r$sd, param_frame(parms), list(names(taus)), 1))
})

test_that("rho_B of two item patterns mixes the true scores, weighted by persons", {
  taus <- list(i1 = c(-1, 0.2), i2 = c(-0.6, 0.5), i3 = c(-0.3, 0.9), i4 = c(0, 1.2))
  parms <- param_frame(data.frame(item_id = rep(names(taus), lengths(taus)),
                                  item_score = unlist(lapply(taus, seq_along)), beta = unlist(taus)))
  short <- bechger_rel_of(0, 1, parms, list(c("i1", "i2", "i3")), 1)
  full <- bechger_rel_of(0, 1, parms, list(names(taus)), 1)
  both <- bechger_rel_of(0, 1, parms, list(c("i1", "i2", "i3"), names(taus)), c(1, 1))
  expect_lt(short, full)
  expect_gt(both, short)
  expect_lt(both, full)
})

test_that("lw_of_sets() shares common leading items and equals lw_of_probs() set by set", {
  betas <- list(a = c(-1, 0), b = 0.5, c = c(0, 1), d = -0.5, e = c(-0.5, 0.5, 1))
  theta <- seq(-3, 3, length.out = 31)
  P <- lapply(betas, \(b) kits:::algo_pcm(theta, b)$P)
  sets <- list(c("a", "b", "c"), c("a", "b", "c", "d", "e"), c("b", "e"), c("a", "c", "e"), "d", c("a", "b", "c"))
  got <- kits:::lw_of_sets(P, sets, length(theta))
  want <- lapply(sets, \(s) kits:::lw_of_probs(P[s], length(theta)))
  expect_equal(got, want, tolerance = 1e-14)
  expect_equal(unname(rowSums(got[[2]])), rep(1, length(theta)), tolerance = 1e-14)
})

test_that("the reliability summary also gives alpha and omega of the total score (complete cases)", {
  set.seed(3)
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = c(-0.5, 0.3, 1), a5 = c(-0.5, 0.5), a6 = 1.2)
  X <- kits_sim(rnorm(600, 0.3, 1), betas, seed = 1)
  X[sample(length(X), 150)] <- NA
  item <- kits_item(X)
  r <- summary(item, data = X, type = "reliability")$reliability
  cc <- X[stats::complete.cases(X), ]
  expect_equal(r$n_complete, nrow(cc))
  k <- ncol(cc)
  expect_equal(r$alpha, k / (k - 1) * (1 - sum(apply(cc, 2, stats::var)) / stats::var(rowSums(cc))))
  # omega: one-factor ML on the covariance matrix (the same as lavaan::cfa(); 0.707309)
  expect_equal(r$omega, 0.707309, tolerance = 1e-5)
  expect_equal(r$var_sum, stats::var(rowSums(cc)))
  expect_equal(r$error_var_omega, (1 - r$omega) * r$var_sum)
  expect_equal(kits::kits_marginal_rel(X, item)$error_var_omega, r$error_var_omega)
  expect_equal(names(r)[seq_len(13)], c("n", "n_items", "n_patterns", "mean", "sd", "marginal", "bechger",
                                         "var_wle", "error_var", "zero", "perfect", "converged", "alpha"))
  # fewer than 3 items: no omega
  r2 <- summary(kits_item(X[, 1:2]), data = X[, 1:2], type = "reliability")$reliability
  expect_true(is.na(r2$omega))
  expect_false(is.na(r2$alpha))
})
