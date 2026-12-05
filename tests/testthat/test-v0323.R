# 0.32.3: item fit reuse, counts-based conditional fit, DIF warm start

sim_gaps <- function(n = 600, seed = 3) {
  betas <- list(a1 = c(-1, 0.5), a2 = 0.3, a3 = c(-0.5, 0, 1), a4 = -0.2, a5 = 0.8, a6 = c(0.1, 0.4))
  X <- kits_sim(stats::rnorm(n), betas, seed = seed)
  set.seed(seed)
  X[sample(n, n / 3), "a2"] <- NA   # several item sets
  X[sample(n, n / 4), c("a5", "a6")] <- NA
  X
}

test_that("summary(item, data = )$fit reuses item$itemfit on the same data, and recomputes on other data", {
  X <- sim_gaps()
  item <- suppressMessages(kits_item(X, scale = "s"))
  same <- fit_of(X, item)
  resp <- kits:::resp_long(X, gaps = TRUE)
  fresh <- kits:::itemfit_table(resp, item, "x")
  strip <- function(x) {
    attr(x, "info") <- NULL
    x
  }
  expect_identical(strip(same), strip(fresh))
  expect_match(attr(same, "info")$call, "summary(item, data = data", fixed = TRUE)
  # other data: not reused
  other <- fit_of(X[1:400, ], item)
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
  expect_equal(warm$lrtest$LR, cold$lrtest$LR, tolerance = 1e-6)
  num <- vapply(warm$items, is.numeric, TRUE)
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

test_that("summary(item, data = ) gives the same numbers as the internal functions (1.0)", {
  X <- sim_gaps()
  item <- suppressMessages(kits_item(X, scale = "s"))
  s <- summary(item, data = X, min_n = 50)
  strip <- function(x) {
    attr(x, "info") <- NULL
    x
  }
  expect_identical(strip(s$fit), strip(kits:::kits_itemfit(X, item)))
  expect_identical(strip(s$restscore), strip(kits:::kits_item_restscore(X, item, min_n = 50)))
  expect_identical(strip(s$reliability), strip(kits:::kits_marginal_rel(X, item)))
  expect_s3_class(s$restscore, "kits_item_restscore")
  # info 記下 summary() 的呼叫
  expect_match(attr(s$reliability, "info")$call, "^summary\\(")
  # type 只選一種
  only <- summary(item, data = X, type = "reliability")
  expect_null(only$fit)
  expect_null(only$restscore)
  expect_identical(only$reliability$marginal, s$reliability$marginal)
  # 預設的 type：restscore 算不出來時記在 skipped，不停下來；指定 type 時照舊報錯
  big <- summary(item, data = X, min_n = 1e6)
  expect_null(big$restscore)
  expect_match(big$skipped[["restscore"]], "min_n")
  expect_error(summary(item, data = X, type = "restscore", min_n = 1e6), class = "kits_error_data")
  expect_error(summary(item, type = "fit"), class = "kits_error_input")
  expect_error(summary(item, data = X, type = "itemfit"), class = "kits_error_input")
  # 沒給 data、forms：和以前一樣
  expect_identical(names(summary(item)), c("object", "diagnostics", "digits", "overview"))
  # forms：題本的精準度
  forms <- list(f1 = unique(coef(item)$item_id)[1:3])
  expect_identical(strip(summary(item, forms = forms)$precision), strip(kits:::kits_precision(item, forms)))
  out <- utils::capture.output(print(s))
  expect_true(any(grepl("$restscore:", out, fixed = TRUE)))
})

test_that("summary(subj) gives the empirical reliability from theta and se", {
  X <- sim_gaps()
  item <- suppressMessages(kits_item(X, scale = "s"))
  s <- kits_subj(X, item)
  rel <- summary(s)$reliability
  ok <- is.finite(s$theta) & is.finite(s$se)
  expect_equal(rel$empirical, 1 - mean(s$se[ok]^2) / stats::var(s$theta[ok]))
  expect_identical(rel$n, sum(ok))
  expect_true(any(grepl("Empirical reliability", utils::capture.output(print(summary(s))))))
})
