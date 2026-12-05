# 0.35.0：固定代碼（診斷的 id、drift 的 reason_id、link_check 的 method_id）。程式比對代碼，不比對文字

test_that("every check label in the source has an id", {
  src <- list.files(test_path("..", "..", "R"), pattern = "[.]R$", full.names = TRUE)
  if (length(src) == 0) skip("R sources not available")
  txt <- unlist(lapply(src, readLines, encoding = "UTF-8"))
  lit <- regmatches(txt, gregexpr('diag_(row|flag)\\("[^"]*"', txt))
  lit <- sub('^diag_(row|flag)\\("', "", sub('"$', "", unlist(lit)))
  helpers <- c("items left out", "items not compared", "steps not observed in a group", "LR test", "overall DIF test",
               "share of zero scores", "share of perfect scores", "share of misfit", "share of zero", "share of perfect",
               "reliability, wave 12", "usable range, A", "scale shrinkage, sd_true", "cohorts at wave 12",
               "cohorts at wave 12 vs linking error", "cohorts at wave 12, SD ratio",
               "mean below the previous wave, M03 at 12", "sd_true is 0, M03 at 12", "other items, wave 12",
               "common items (the link)", "same-age groups, waves 12 18", "concurrent CML", "item: optimizer convergence")
  labels <- unique(c(lit, helpers))
  ids <- diag_id(labels)
  expect_false(anyNA(ids), info = paste(labels[is.na(ids)], collapse = "; "))
  expect_equal(diag_id(c("cohorts at wave 12 vs linking error", "cohorts at wave 12, SD ratio", "cohorts at wave 12")),
               c("cohorts_vs_link_error", "cohorts_sd_ratio", "cohorts_at_wave"))
  expect_equal(diag_id(c("common items / items", "common items (the link)")), c("common_item_share", "method_common_items"))
})

set.seed(1)
betas <- list(a1 = -2, a2 = -1, a3 = c(-0.5, 0.5), a4 = 0, a5 = c(0.5, 1.5), a6 = 2, a7 = 3)
X03 <- kits_sim(rnorm(500, 0), betas[1:5], seed = 1)
X36 <- kits_sim(rnorm(500, 2), betas[3:7], prefix = "q", seed = 2)
item03 <- kits_item(X03)
item36 <- kits_item(X36)

test_that("results carry diagnostics with an id on every row; kits_check keeps it; print hides it", {
  s <- kits_subj(X03, item03)
  link <- kits_linking(item36, item03, n_boot = 20, seed = 1)
  k <- kits(X03)
  dif <- suppressMessages(kits_dif(X03, item03, group = rep(c("b", "g"), 250)))
  for (x in list(item03, s, link, k, dif)) {
    d <- kits:::diagnostics_of(x)
    expect_true("id" %in% names(d))
    expect_false(anyNA(d$id), info = paste(d$check[is.na(d$id)], collapse = "; "))
  }
  out <- kits_check(item03, s, link, all = TRUE)
  expect_true("id" %in% names(out))
  expect_false(anyNA(out$id))
  expect_false(any(grepl("slope_vs_1|max_gradient|hessian_pd", capture.output(print(out)))))
})

test_that("objects saved before 0.35 (no id column) get ids when read", {
  old <- item03
  old$diagnostics$id <- NULL
  expect_equal(kits:::diagnostics_of(old)$id, item03$diagnostics$id)
  expect_false(anyNA(kits_check(old, all = TRUE)$id))
})

test_that("drift has reason_id next to reason", {
  dr <- suppressMessages(kits_drift(X03, item03))
  expect_true("reason_id" %in% names(dr$items))
  expect_equal(names(dr$items)[seq_len(5)], c("item_id", "max_abs_resid", "drift", "suggest_fix", "reason"))
  expect_true(all(dr$items$reason_id[dr$items$reason == ""] == ""))
  expect_equal(kits:::drift_reason_id(c("", "score range differs", "no 0 score or one score only", "score gap",
                                        "too little information")),
               c("", "score_range", "no_zero_or_one_score", "score_gap", "too_little_info"))
})

test_that("link_check has method_id in methods and at", {
  expect_equal(kits:::link_method_id(c("common items (the link)", "same-age groups, wave 12", "same-age groups, waves 12 18",
                                       "concurrent CML")),
               c("common_items", "same_age", "same_age", "concurrent"))
})

test_that("kits_scale reads drift and links too; kits_provenance works on every result", {
  i3 <- kits_item(X03, scale = "A")
  i6 <- kits_item(X36, scale = "B")
  link <- kits_linking(i6, i3, n_boot = 0)
  dr <- suppressMessages(kits_drift(X03, i3))
  expect_equal(kits_scale(link), "A")
  expect_equal(link$from_scale, "B")
  expect_equal(kits_scale(dr), dr$scale)
  expect_equal(kits_scale(i3), "A")
  expect_true(is.na(kits_scale(kits_resp(X03))))
  for (x in list(kits_resp(X03), i3, link, dr, kits_subj(X03, i3), kits_stats(X03))) {
    expect_s3_class(kits_provenance(x), "kits_info")
  }
})

test_that("predict(item) equals kits_expected_score, kits_information and kits_pcm_prob", {
  th <- c(-2, -0.5, 0, 1.3)
  expect_equal(predict(item03, th), kits_expected_score(item03)(th))
  expect_equal(predict(item03, th, type = "info"), kits_information(item03)(th))
  expect_equal(predict(item03, th, items = c("a1", "a3")), kits_expected_score(item03, items = c("a1", "a3"))(th))
  pid <- item03$design$pattern_id[1]
  expect_equal(predict(item03, th, pattern_id = pid), kits_expected_score(item03, pattern_id = pid)(th))
  expect_equal(predict(item03, th, type = "prob"), kits_pcm_prob(item03, th)$prob)
  k <- kits(X03)
  expect_equal(predict(k, th), predict(k$item, th))
  expect_error(predict(item03), "abilities", class = "kits_error_input")
  expect_error(predict(item03, th, type = "prob", pattern_id = pid), "pattern_id", class = "kits_error_input")
  expect_error(predict(item03, th, foo = 1), class = "kits_error_input")
})

test_that("predict(norm, newdata) equals kits_norm_z, with numbers, by group and with a kits_subj", {
  set.seed(4)
  age <- runif(600, 3, 24)
  sex <- rep(c("b", "g"), 300)
  D <- 20 + 15 * log(age) + (sex == "g") + rnorm(600, 0, 3)
  norm <- kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1))
  nd <- data.frame(D = D[1:20], age_m = age[1:20])
  expect_equal(predict(norm, nd), kits_norm_z(nd$D, nd$age_m, norm))
  expect_equal(predict(norm, nd, type = "pct"), 100 * pnorm(kits_norm_z(nd$D, nd$age_m, norm)))
  expect_equal(predict(norm, data.frame(score = nd$D, age_m = nd$age_m), score = "score"), predict(norm, nd))
  nb <- kits_norms(D, age, ages = 3:24, degrees = c(2, 1, 1, 1), by = data.frame(sex = sex))
  nd$sex <- sex[1:20]
  expect_equal(predict(nb, nd), kits_norm_z(nd$D, nd$age_m, nb, by = data.frame(sex = nd$sex)))
  expect_error(predict(nb, nd[c("D", "age_m")]), "sex")
  expect_error(predict(norm), "newdata", class = "kits_error_input")
})

test_that("update(link) equals kits_linking with the new settings", {
  link <- kits_linking(item36, item03, n_boot = 0)
  for (args in list(list(cut = 1.5), list(cut = 2.5, unit = "item"), list(spread = "mad"),
                    list(n_boot = 30, seed = 3))) {
    new <- do.call(update, c(list(link), args))
    ref <- do.call(kits_linking, c(list(item36, item03), utils::modifyList(list(n_boot = 0), args)))
    for (f in c("intercept", "slope", "intercept_error", "slope_error", "dropped", "points", "settings", "diagnostics",
                "vcov", "draws", "from_scale", "to_scale", "n_items", "items_total")) {
      expect_equal(new[[f]], ref[[f]], info = paste(f, deparse(args)))
    }
  }
  expect_equal(update(link)$intercept, link$intercept)
  expect_error(update(link, spread = "se"), "kits_linking", class = "kits_error_input")
  se_link <- kits_linking(item36, item03, spread = "se")
  expect_equal(update(se_link, cut = 1.5)$intercept, kits_linking(item36, item03, spread = "se", cut = 1.5)$intercept)
  expect_error(update(link, foo = 1), class = "kits_error_input")
})

test_that("update(link) on a link to D with domains equals kits_linking", {
  lan <- kits_item(kits_resp(dplyr::filter(kitm03$responses, domain == "lan")), scale = "lan M03")
  mot <- kits_item(kits_resp(dplyr::filter(kitm03$responses, domain == "motor")), scale = "motor M03")
  anc <- kits_anchors()
  link <- suppressWarnings(kits_linking(list(lan = lan, motor = mot), anc))
  new <- suppressWarnings(update(link, cut = 1.5))
  ref <- suppressWarnings(kits_linking(list(lan = lan, motor = mot), anc, cut = 1.5))
  for (f in c("intercept", "slope", "dropped", "points", "domains", "settings")) expect_equal(new[[f]], ref[[f]], info = f)
})

test_that("deprecated exports warn once per session when called from outside kits, never from inside", {
  rm(list = ls(kits:::deprecated_seen), envir = kits:::deprecated_seen)
  withr::defer(mark_deprecated_seen())
  data_env <- list2env(list(X03 = X03, X36 = X36, item03 = item03), parent = globalenv())
  outside <- function(expr) eval(substitute(expr), new.env(parent = data_env))
  # kits 的主要函數從外面呼叫：內部用到要拿掉的函數，不說
  expect_no_warning(outside({
    i <- kits::kits_item(X03, scale = "A")
    s <- kits::kits_subj(X03, i)
    l <- kits::kits_linking(kits::kits_item(X36, scale = "B"), i, n_boot = 5)
    set.seed(1)
    age <- runif(800, 3, 24)
    n <- kits::kits_norms(20 + 15 * log(age) + rnorm(800, 0, 3), age, ages = 3:24, degrees = c(3, 2, 1, 1))
  }))
  expect_warning(outside(st <- kits::kits_stats(X03)), "kits_stats\\(\\) will be removed",
                 class = "kits_warning_deprecated")
  expect_no_warning(outside(kits::kits_stats(X03)))      # 第二次不說
  expect_warning(outside(kits::algo_pcm(0, 0.5)), "predict\\(item, theta, type = \"prob\"\\)", class = "kits_warning_deprecated")
  expect_warning(outside(kits::kits_expected_score(item03)), "predict\\(item, theta\\)", class = "kits_warning_deprecated")
  expect_setequal(names(kits:::DEPRECATED_EXPORTS),
                  intersect(names(kits:::DEPRECATED_EXPORTS), getNamespaceExports("kits")))
})
