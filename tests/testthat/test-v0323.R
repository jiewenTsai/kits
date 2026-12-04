# 0.32.3: item fit reuse, counts-based conditional fit, DIF warm start

sim_gaps <- function(n = 600, seed = 3) {
  betas <- list(a1 = c(-1, 0.5), a2 = 0.3, a3 = c(-0.5, 0, 1), a4 = -0.2, a5 = 0.8, a6 = c(0.1, 0.4))
  X <- kits_sim(stats::rnorm(n), betas, seed = seed)
  set.seed(seed)
  X[sample(n, n / 3), "a2"] <- NA   # several item sets
  X[sample(n, n / 4), c("a5", "a6")] <- NA
  X
}

test_that("kits_itemfit() reuses item$itemfit on the same data, and recomputes on other data", {
  X <- sim_gaps()
  item <- suppressMessages(kits_item(X, scale = "s"))
  same <- kits_itemfit(X, item)
  resp <- kits:::resp_long(X, gaps = TRUE)
  fresh <- kits:::itemfit_table(resp, item, "x")
  strip <- function(x) {
    attr(x, "info") <- NULL
    x
  }
  expect_identical(strip(same), strip(fresh))
  expect_match(attr(same, "info")$call, "kits_itemfit", fixed = TRUE)
  # other data: not reused
  other <- kits_itemfit(X[1:400, ], item)
  fresh_other <- kits:::itemfit_table(kits:::resp_long(X[1:400, ], gaps = TRUE), item, "x")
  expect_identical(strip(other), strip(fresh_other))
  expect_false(isTRUE(all.equal(other$infit, same$infit)))
})

test_that("cond_fit() (weighted by counts) equals joining every response", {
  X <- sim_gaps()
  item <- suppressMessages(kits_item(X, scale = "s"))
  resp <- kits:::resp_long(X, gaps = TRUE)
  parms <- kits:::param_frame(item)
  sets <- kits:::person_sets(resp)
  got <- kits:::cond_fit(resp, parms, sets)
  # the old way: one row per response, with its E and W
  beta_of <- kits:::betas_by_item(parms)
  tables <- purrr::list_rbind(lapply(unique(sets$set), \(key) kits:::cond_table(key, beta_of)))
  rows <- resp |>
    dplyr::left_join(sets[c("visit_id", "set", "raw")], by = "visit_id") |>
    dplyr::inner_join(tables[tables$free, ], by = c("set", "raw", "item_id"))
  ref <- kits:::mean_squares(rows, item_id)
  got$fit <- got$fit[match(ref$item_id, got$fit$item_id), ]
  expect_identical(got$fit$n, ref$n)
  expect_equal(got$fit$infit, ref$infit, tolerance = 1e-12)
  expect_equal(got$fit$outfit, ref$outfit, tolerance = 1e-12)
  expect_setequal(got$inner, unique(rows$visit_id))
})

test_that("kits_dif(): the warm start gives the same estimates as starting from 0", {
  X <- sim_gaps(800, seed = 7)
  group <- rep(c("a", "b"), length.out = nrow(X))
  warm <- suppressMessages(kits_dif(X, group = group))
  cold <- local({
    local_mocked_bindings(cml_start = function(...) NULL)
    suppressMessages(kits_dif(X, group = group))
  })
  expect_equal(attr(warm, "lrtest")$LR, attr(cold, "lrtest")$LR, tolerance = 1e-6)
  num <- vapply(warm, is.numeric, TRUE)
  expect_equal(as.data.frame(warm)[num], as.data.frame(cold)[num], tolerance = 1e-6)
})

test_that("cml_start() starts from 0 when steps are fixed or do not match", {
  inp <- list(step_item = c("a1", "a1", "a2"), step_k = c(1, 2, 1))
  free <- list(beta0 = c(0, 0, 0), A = matrix(0, 3, 2))
  start <- data.frame(item_id = c("a1", "a1", "a2"), item_score = c(1, 2, 1), beta = c(1, 2, 3))
  expect_equal(kits:::cml_start(inp, free, start), c(-1, 0))
  expect_null(kits:::cml_start(inp, free, NULL))
  expect_null(kits:::cml_start(inp, list(beta0 = c(1, 0, 0), A = matrix(0, 3, 1)), start))
  expect_null(kits:::cml_start(inp, free, start[-3, ]))
})
