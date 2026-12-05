# 0.33.0: the origin (anchor) of the item DIF of kits_dif(): "mean" (default) or "gini"

one_sided <- function(seed = 1, n = 1000) {
  ids <- sprintf("i%02d", 1:20)
  base <- stats::setNames(as.list(seq(-1.5, 1.5, length.out = 20)), ids)
  foc <- base
  for (j in 1:4) foc[[j]] <- foc[[j]] + 0.6   # 4 items harder for the focal group
  set.seed(seed)
  X <- rbind(kits_sim(stats::rnorm(n), base, prefix = "r", seed = seed),
             kits_sim(stats::rnorm(n, -0.3), foc, prefix = "f", seed = seed + 1))
  list(X = X, g = rep(c("ref", "foc"), each = n), ids = ids)
}

test_that("anchor = \"gini\": a DIF-free anchor, the clean items near 0", {
  s <- one_sided()
  d <- suppressMessages(kits_dif(s$X, s$g, ref = "ref", anchor = "gini"))
  an <- d$anchor
  expect_identical(an$method, "gini")
  expect_false(an$items %in% s$ids[1:4])
  expect_equal(d$items$dif[d$items$item_id == an$items], 0)
  expect_true(is.na(stats::setNames(d$items$se, d$items$item_id)[[an$items]]))
  expect_lt(abs(mean(d$items$dif[5:20])), 0.05)
  expect_true(all(abs(d$items$dif[1:4] + 0.6) < 0.25))
  expect_match(paste(utils::capture.output(print(d)), collapse = "\n"), "Anchor: i", fixed = TRUE)
  expect_identical(kits_provenance(d)$settings$anchor, "gini")
})

test_that("anchor = \"mean\" (default) keeps the item DIF of earlier kits (mean 0)", {
  s <- one_sided()
  m <- suppressMessages(kits_dif(s$X, s$g, ref = "ref"))
  expect_equal(mean(m$items$dif), 0, tolerance = 1e-12)
  expect_identical(m$anchor$method, "mean")
  # the clean items are pushed the other way by about 4 x 0.6 / 20
  expect_gt(mean(m$items$dif[5:20]), 0.08)
  # the LR test, the overall test and the step differences do not depend on the anchor
  g <- suppressMessages(kits_dif(s$X, s$g, ref = "ref", anchor = "gini"))
  expect_identical(g$lrtest, m$lrtest)
  expect_identical(g$overall, m$overall)
  expect_identical(g$steps, m$steps)
  # gini = mean shifted so the anchor is 0
  a <- g$anchor$items
  expect_equal(g$items$dif, m$items$dif - m$items$dif[m$items$item_id == a], tolerance = 1e-12)
})

test_that("the SE of dif_i - dif_anchor comes from the covariance of each group's steps", {
  s <- one_sided(seed = 5, n = 400)
  g <- suppressMessages(kits_dif(s$X, s$g, ref = "ref", anchor = "gini"))
  a <- g$anchor$items
  # dichotomous items: dif_i - dif_a = (b_i - b_a in ref) - (b_i - b_a in foc), groups independent
  fit_of <- function(rows) kits:::cml_fit(kits:::resp_long(s$X[rows, ]))
  fits <- list(fit_of(s$g == "ref"), fit_of(s$g == "foc"))
  var_pair <- function(fit, i, j) {
    k <- match(c(i, j), fit$coef$item_id)
    V <- fit$est$vcov
    V[k[1], k[1]] + V[k[2], k[2]] - 2 * V[k[1], k[2]]
  }
  others <- setdiff(g$items$item_id, a)
  want <- vapply(others, \(i) sqrt(var_pair(fits[[1]], i, a) + var_pair(fits[[2]], i, a)), numeric(1))
  expect_equal(unname(stats::setNames(g$items$se, g$items$item_id)[others]), unname(want), tolerance = 1e-6)
})

test_that("anchor: fewer than 3 items falls back to the mean, with a message", {
  b <- list(a1 = 0, a2 = 0.5)
  X <- rbind(kits_sim(seq(-2, 2, length.out = 300), b, prefix = "b", seed = 1),
             kits_sim(seq(-2, 2, length.out = 300), b, prefix = "g", seed = 2))
  g <- rep(c("boy", "girl"), each = 300)
  expect_message(d <- kits_dif(X, g, anchor = "gini"), "Fewer than 3 items")
  expect_identical(d$anchor$method, "mean")
  expect_error(kits_dif(X, rep(c("boy", "girl"), each = 300), anchor = "x"), "anchor")
})

test_that("the anchor item is the one psychotools::anchor() picks (Gini, dichotomous items)", {
  skip_if_not_installed("multcomp")   # psychotools::anchor() needs it
  for (seed in c(1, 7, 11)) {
    s <- one_sided(seed = seed, n = 600)
    g <- suppressMessages(kits_dif(s$X, s$g, ref = "ref", anchor = "gini"))
    df <- data.frame(grp = factor(s$g, levels = c("ref", "foc")))
    df$y <- unname(s$X)
    colnames(df$y) <- colnames(s$X)
    an <- psychotools::anchor(y ~ grp, data = df, model = psychotools::raschmodel, class = "constant",
                              select = "Gini", length = 1)
    expect_identical(g$anchor$items, colnames(s$X)[an$anchor_items])
  }
})
