test_that("kits_marginal_rel() integrates the conditional reliability over N(mu, sigma^2)", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = c(-0.5, 0.5))
  X <- kits_sim(stats::rnorm(600, 0.5, 0.8), betas, seed = 3)
  item <- kits_item(X)
  r <- kits_marginal_rel(X, item)
  expect_s3_class(r, "kits_marginal_rel")
  expect_equal(nrow(r), 1)
  # the same integral by a rectangle sum on a fine grid
  info <- kits_information(item)
  grid <- seq(r$mean - 10 * r$sd, r$mean + 10 * r$sd, length.out = 20001)
  s2 <- r$sd^2
  by_hand <- sum(s2 * info(grid) / (s2 * info(grid) + 1) * stats::dnorm(grid, r$mean, r$sd)) * diff(grid[1:2])
  expect_equal(r$marginal, by_hand, tolerance = 1e-6)
  expect_equal(r$error_var, (1 - r$marginal) * stats::var(kits_subj(X, item)$theta))
  expect_true(r$converged)
})

test_that("kits_marginal_rel() weights the item patterns by their persons", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
  X <- kits_sim(stats::rnorm(400), betas, seed = 4)
  X[1:200, "a4"] <- NA
  item <- kits_item(X)
  r <- kits_marginal_rel(X, item)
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
  r <- kits_marginal_rel(X, kits_item(X))
  d <- attr(r, "diagnostics")
  expect_gt(r$perfect, 0.15)
  expect_equal(d$status[d$check == "share of perfect"], "note")
  expect_error(kits_marginal_rel(X, kits_item(X), wave = 1), class = "kits_error_input")
})
