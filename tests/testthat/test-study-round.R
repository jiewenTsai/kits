# 容器第 2 階段：update(x, data = )（一輪校準）。和 kitsUI 的數字逐一比對在 kits-work/check/check-round.R
# （kitsUI 的標準答案，同一份 kitm03、kitm36 資料，第 1、2 輪的題庫、版本、波次、波次摘要都完全相同）

round_data <- function(waves, domains = "lan") {
  d <- as.data.frame(kitm03$responses)
  d[d$wave_m %in% waves & d$domain %in% domains, ]
}

test_that("a first round calibrates freely and fills the bank, waves and summary", {
  st <- update(kits(), data = round_data(c(3, 6, 12)))
  expect_identical(st$rounds$round, "R1")
  expect_identical(st$rounds$status, "ok")
  expect_identical(unique(st$bank$cohort), "M03")
  expect_identical(unique(st$bank$round), "R1")
  expect_identical(st$waves$wave_m, c(3, 6, 12))
  expect_identical(st$wave_summary$wave_m, c(3, 6, 12))
  expect_identical(st$log$id, "calibration_free")
  expect_identical(nrow(st$versions), 0L)
  # 自由校準的題庫 = kits_item() 的參數
  X <- study_matrix(round_data(c(3, 6, 12)), FALSE)
  cf <- as.data.frame(coef(kits_item(X, scale = "lan M03")))
  expect_identical(st$bank$beta, cf$beta)
  expect_identical(st$bank$beta_se, cf$beta_se)
})

test_that("a later round keeps the old bank, adds new steps and makes new versions for drift", {
  st1 <- update(kits(), data = round_data(c(3, 6, 12), c("lan", "motor")), label = "1")
  st2 <- suppressMessages(update(st1, data = round_data(c(18, 24), c("lan", "motor")), label = "2"))
  old <- st2$bank[st2$bank$round == "1", ]
  expect_identical(old, st1$bank)                      # 舊的 beta 不變
  expect_identical(st2$versions$current_id, "bodyaf15_r2")
  expect_identical(st2$versions$data_cohort, "M03")
  expect_true(all(c("drift", "new_version", "category_kept", "calibration_fixed") %in% st2$log$id))
  expect_identical(st2$log$item_id[st2$log$id == "new_version"], "bodyaf15")
  expect_identical(nrow(st1$rounds), 1L)               # 原物件不變
})

test_that("a round with no new steps adds no bank rows and does not stop", {
  betas <- stats::setNames(as.list(seq(-2, 2, length.out = 12)), paste0("a", 1:12))
  long <- \(X, wave) data.frame(visit_id = rep(paste0("w", wave, "_", seq_len(nrow(X))), ncol(X)), domain = "sim",
                                cohort = "M03", wave_m = wave, item_id = rep(colnames(X), each = nrow(X)),
                                item_score = as.vector(X))
  X1 <- kits_sim(seq(-3, 3, length.out = 1000), betas, seed = 1)
  X2 <- kits_sim(seq(-3, 3, length.out = 1000), betas, prefix = "s", seed = 3)
  st1 <- update(kits(), data = long(X1, 3), label = "1")
  st2 <- suppressMessages(update(st1, data = long(X2, 6), label = "2"))
  expect_identical(st2$bank, st1$bank)
  expect_true("calibration_fixed" %in% st2$log$id)
})

test_that("details = TRUE gives the fit, drift and matrix of each scale; the study tables do not change", {
  d1 <- round_data(c(3, 6, 12), c("lan", "motor"))
  d2 <- round_data(c(18, 24), c("lan", "motor"))
  st1 <- update(kits(), data = d1, label = "1")
  expect_null(attr(st1, "details"))
  st2 <- suppressMessages(update(st1, data = d2, label = "2"))
  dt <- suppressMessages(update(st1, data = d2, label = "2", details = TRUE))
  det <- attr(dt, "details")
  with_details <- dt
  attr(dt, "details") <- NULL
  expect_identical(unclass(dt)[setdiff(names(dt), "info")], unclass(st2)[setdiff(names(st2), "info")])
  expect_setequal(names(det$scales), c("lan M03", "motor M03"))
  m <- det$scales[["motor M03"]]
  expect_s3_class(m$item, "kits_item")
  expect_s3_class(m$drift, "kits_drift")
  expect_true("bodyaf15_r2" %in% colnames(m$X))           # 新版本的題號
  expect_true(is.numeric(m$flag_fixed) && m$flag_fixed >= 1)
  # 題庫加的新步驟就是 item 的參數
  cf <- as.data.frame(coef(m$item))
  add <- dt$bank[dt$bank$round == "2" & dt$bank$domain == "motor", ]
  expect_identical(add$beta, cf$beta[match(paste(add$item_id, add$item_score), paste(cf$item_id, cf$item_score))])
  # 偏移的題就是紀錄的 drift
  moved <- m$drift$items$item_id[m$drift$items$drift %in% TRUE]
  expect_setequal(moved, dt$log$item_id[dt$log$id == "drift" & dt$log$domain == "motor"])
  expect_identical(nrow(det$plan), nrow(as.data.frame(st1, what = "plan", newdata = d2)))
  # 波次摘要用的分數：和自己算的 kits_subj(X, item, persons = ) 完全相同（連 info 的呼叫寫法）
  X <- m$X
  item <- m$item
  persons <- dplyr::distinct(as.data.frame(d2)[intersect(c("visit_id", "subj_id", "wave_m", "age_m", "sex", "cohort"),
                                                         names(d2))])
  expect_s3_class(m$scores, "kits_subj")
  expect_identical(m$scores, kits_subj(X, item, persons = persons))
  # 摘要的中位數就是這些分數的中位數
  ws <- dt$wave_summary[dt$wave_summary$round == "2" & dt$wave_summary$domain == "motor", ]
  sc <- as.data.frame(m$scores)
  expect_equal(ws$p50, as.vector(tapply(sc$theta, sc$wave_m, stats::median)[as.character(ws$wave_m)]))
  # 第一輪（沒有題庫）：自由校準，沒有 drift
  f1 <- attr(update(kits(), data = d1, details = TRUE), "details")$scales[["lan M03"]]
  expect_null(f1$drift)
  expect_true(is.na(f1$flag_fixed))
  # 下一次 update() 不帶上一次的結果
  expect_null(attr(update(with_details, steps = c(lanc02 = 2)), "details"))
  expect_error(update(st1, data = d2, details = NA), "details", class = "kits_error_input")
})

test_that("round labels default to R<n> and must be new letters and digits", {
  st <- update(kits(), data = round_data(3), label = "A1")
  expect_identical(study_round_label(st, NULL), "R2")
  expect_error(update(st, data = round_data(6), label = "A1"), "already", class = "kits_error_input")
  expect_error(update(st, data = round_data(6), label = "R 2"), class = "kits_error_input")
})

test_that("data needs domain, cohort and wave_m", {
  d <- round_data(3)
  expect_error(update(kits(), data = d[setdiff(names(d), "domain")]), class = "kits_error_data")
  d$cohort[1] <- ""
  expect_error(update(kits(), data = d), class = "kits_error_data")
})

test_that("excluded scales are left out and logged", {
  st <- update(kits(), data = round_data(c(3, 6), c("lan", "motor")),
               exclude = data.frame(domain = "motor", cohort = "M03"))
  expect_identical(unique(st$bank$domain), "lan")
  expect_identical(st$log$id[st$log$domain == "motor"], "excluded")
  expect_error(update(kits(), data = round_data(3), exclude = data.frame(domain = "cog", cohort = "M03")),
               "not in this round", class = "kits_error_input")
  expect_error(update(kits(), data = round_data(3), exclude = data.frame(domain = "lan", cohort = "M03")),
               "nothing to calibrate", class = "kits_error_input")
})

test_that("a round with a stopped scale adds nothing and says why", {
  d <- round_data(3)
  d <- d[d$item_id == d$item_id[1], ]                  # 只有一題：沒有題可以估計
  err <- expect_error(update(kits(), data = d), class = "kits_error_round")
  expect_identical(err$stopped, data.frame(domain = "lan", cohort = "M03"))
  expect_true("stop" %in% err$log$id)
})

test_that("a scale that stops because no item can be fixed keeps its drift in the details", {
  st1 <- update(kits(), data = round_data(c(3, 6, 12), c("lan", "motor")), label = "1")
  # 偏移判斷的結果改成每一題都偏移：沒有題可以固定，lan 停下來
  real <- study_drift_safe
  local_mocked_bindings(study_drift_safe = function(X, ref, kept, settings) {
    d <- real(X, ref, kept, settings)
    if (!is.null(d$drift) && attr(ref, "scale") == "lan M03") {
      d$drift$items$drift <- TRUE
      d$drift$fix <- d$drift$fix[0, , drop = FALSE]
    }
    d
  })
  err <- expect_error(suppressMessages(update(st1, data = round_data(c(18, 24), c("lan", "motor")),
                                              label = "2", details = TRUE)), class = "kits_error_round")
  expect_identical(err$stopped, data.frame(domain = "lan", cohort = "M03"))
  expect_match(err$log$detail[err$log$id == "stop"], "no item can be fixed")
  lan <- err$details$scales[["lan M03"]]
  expect_s3_class(lan$drift, "kits_drift")
  expect_true(all(lan$drift$items$drift))
  expect_null(lan$item)
  expect_null(lan$X)
  expect_s3_class(err$details$scales[["motor M03"]]$item, "kits_item")
  # details 沒有要時照舊不帶
  err2 <- expect_error(suppressMessages(update(st1, data = round_data(c(18, 24), c("lan", "motor")), label = "2")),
                       class = "kits_error_round")
  expect_null(err2$details)
})

test_that("score category problems and caps follow the kitsUI rules", {
  expect_identical(study_score_problem(c(1, 2, 3))$problem, "no 0 score")
  expect_identical(study_score_problem(c(0, 2))$problem, "score gap")
  expect_identical(study_score_problem(2)$problem, "one score only")
  expect_identical(study_score_problem(c(0, 1, 2))$problem, NA_character_)
  expect_identical(study_runs(c(1, 2, 3, 5, 7, 8, 9)), "1-3, 5, 7-9")
  expect_identical(study_runs(c(7, 8)), "7, 8")
  bank <- data.frame(item_id = "a", item_score = 1L)
  X <- cbind(a = c(0, 1, 2, 3, 3), b = 0:4)
  out <- study_cap(X, bank)
  expect_identical(unname(out$X[, "a"]), c(0, 1, 2, 3, 3))   # 2、3 連續，可以當新步驟
  X[3, "a"] <- 0
  out <- study_cap(X, bank)
  expect_identical(unname(out$X[, "a"]), c(0, 1, 0, 1, 1))   # 沒有人得 2 分：3 分併為 1 分
  expect_match(out$log$detail, "2 visits above score 1, merged into 1")
  out <- study_cap(cbind(a = c(0, 1, 2, 2)), bank, no_new = "a")
  expect_identical(unname(out$X[, "a"]), c(0, 1, 1, 1))
})

test_that("a stricter flag rule marks the round as flagged, and calibrates as usual", {
  st1 <- update(kits(), data = round_data(c(3, 6, 12), "motor"), label = "1")
  st2 <- update(st1, settings = list(round = list(flag_fixed = 1000)))
  st2 <- suppressMessages(update(st2, data = round_data(c(18, 24), "motor"), label = "2"))
  expect_identical(st2$rounds$status, c("ok", "flagged"))
  expect_true("flag" %in% st2$log$id)
  expect_true(nrow(st2$bank) >= nrow(st1$bank))
})

test_that("options(kits.progress =) is called once per scale, before it starts", {
  seen <- list()
  old <- options(kits.progress = \(i, n, scale) seen[[length(seen) + 1]] <<- list(i, n, scale))
  on.exit(options(old))
  st <- update(kits(), data = round_data(c(3, 6), c("lan", "motor")))
  expect_length(seen, 2L)
  expect_identical(vapply(seen, \(s) s[[1]], 1L), 1:2)
  expect_identical(unique(vapply(seen, \(s) s[[2]], 1L)), 2L)
  expect_setequal(vapply(seen, \(s) s[[3]], ""), c("lan M03", "motor M03"))
})
