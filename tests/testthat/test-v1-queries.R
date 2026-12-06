# 1.0：拿掉的匯出函數改成查詢（as.data.frame(, what = )、summary(, by = )）和資料（gsed_anchors）；
# kits() 改名 kits_omni()。數字和原本的函數相同（原本的函數留在內部）。

betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
X <- kits_sim(rnorm(400, rep(c(-0.5, 0.5), each = 200)), betas, seed = 1)
item <- kits_item(X, scale = "demo")
persons <- data.frame(visit_id = rownames(X), cohort = "M03", wave_m = rep(c(12, 24), each = 200))
s <- kits_subj(X, item, persons = persons)

test_that("as.data.frame(item, what = \"raw_table\") 和 kits_subj_table(item) 相同；分數也一樣", {
  expect_identical(as.data.frame(item, what = "raw_table"), kits_subj_table(item),
                   ignore_attr = "info")
  expect_equal(attr(as.data.frame(item, what = "raw_table"), "info")$call,
               'as.data.frame(item, what = "raw_table")')
  design <- data.frame(pattern_id = c("short", "short", "long", "long", "long"),
                       item_id = c("a1", "a2", "a1", "a2", "a3"))
  expect_equal(as.data.frame(item, what = "raw_table", design = design), kits_subj_table(item, design = design),
               ignore_attr = "info")
  expect_equal(as.data.frame(s, what = "raw_table"), kits_subj_table(s), ignore_attr = "info")
  expect_identical(as.data.frame(s), as.data.frame(s, what = "scores"))
  expect_s3_class(as.data.frame(s), "data.frame")
  expect_false(inherits(as.data.frame(s), "kits_subj"))
})

test_that("as.data.frame(item, what = \"table\") 和 kits_item_table(item) 相同", {
  anchors <- data.frame(item_id = names(betas), tau = c(40, 50, 55, 60))
  item_d <- kits_convert(item, kits_linking(item, anchors))
  set.seed(1)
  age <- runif(800, 3, 24)
  D <- 20 + 15 * log(age) + rnorm(800, 0, 3)
  norm <- kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1))
  expect_identical(as.data.frame(item_d, what = "table"), kits_item_table(item_d))
  expect_identical(as.data.frame(item_d, what = "table", norms = norm, rp = 0.5),
                   kits_item_table(item_d, norm))
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(autoplot(as.data.frame(item_d, what = "table", norms = norm)), "ggplot")
  }
  # 兩個校準各一張表，rbind() 疊起來：和原本給 list 的 kits_item_table() 相同，常模留著，照樣能畫
  X2 <- kits_sim(rnorm(400, 1), list(a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = 1), seed = 3)
  item2_d <- kits_item(X2, scale = "demo2") |>
    kits_convert(kits_linking(kits_item(X2, scale = "demo2"), item)) |>
    kits_convert(kits_linking(item, anchors))
  t1 <- as.data.frame(item_d, what = "table", norms = norm)
  t2 <- as.data.frame(item2_d, what = "table", norms = norm)
  both <- rbind(t1, t2[!t2$item_id %in% t1$item_id, ])
  ref <- suppressMessages(kits_item_table(list(coef(item_d), coef(item2_d)), norm))
  expect_equal(as.data.frame(both), as.data.frame(ref), ignore_attr = TRUE)
  expect_identical(attr(both, "norm"), attr(ref, "norm"))
  if (requireNamespace("ggplot2", quietly = TRUE)) expect_s3_class(autoplot(both), "ggplot")
  # 常模不同時不留
  norm2 <- kits_norms(D + 1, age, ages = 3:24, degrees = c(3, 2, 1, 1))
  t3 <- as.data.frame(item2_d, what = "table", norms = norm2)
  expect_null(attr(rbind(t1, t3[!t3$item_id %in% t1$item_id, ]), "norm"))
})

test_that("summary(scores, by = ) 的 vertical 和 kits_vertical() 相同", {
  v <- summary(s, by = c("cohort", "wave_m"))$vertical
  expect_s3_class(v, "kits_vertical")
  expect_equal(v, kits_vertical(s), ignore_attr = "info")
  expect_equal(attr(v, "info")$call, 'summary(s, by = c("cohort", "wave_m"))')
  expect_equal(summary(s, by = c("cohort", "wave_m"), extremes = FALSE)$vertical, kits_vertical(s, extremes = FALSE),
               ignore_attr = "info")
  # 只有 wave_m：不分世代
  w <- summary(s, by = "wave_m")$vertical
  expect_false("cohort" %in% names(w))
  expect_equal(w$mean, v$mean)
  expect_error(summary(s, by = "cohort"), class = "kits_error_input")
  expect_error(summary(s, by = c("wave_m", "sex")), class = "kits_error_input")
  expect_null(summary(s)$vertical)
  out <- utils::capture.output(print(summary(s, by = c("cohort", "wave_m"))))
  expect_true(any(grepl("<kits_vertical>", out)))
  # 疊起來的世代
  X2 <- kits_sim(rnorm(200, 1), betas, seed = 2)
  rownames(X2) <- paste0("b", rownames(X2))
  s2 <- kits_subj(X2, item, persons = data.frame(visit_id = rownames(X2), cohort = "M36", wave_m = 24))
  both <- rbind(s, s2)
  v2 <- summary(both, by = c("cohort", "wave_m"))$vertical
  expect_equal(nrow(v2), 3)
  expect_false(is.null(attr(v2, "cohorts")))
})

test_that("kits_omni() 的類別是 kits_omni；它的方法照舊", {
  k <- kits_omni(X, scale = "demo")
  expect_s3_class(k, "kits_omni")
  expect_false(inherits(k, "kits"))
  expect_identical(as.data.frame(k), as.data.frame(k$subj, what = "scores") |> (\(d) {
    class(d) <- "data.frame"
    d
  })())
  expect_equal(predict(k, 0), predict(k$item, 0))
  if (requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("patchwork", quietly = TRUE)) {
    expect_s3_class(autoplot(k), "patchwork")
  }
  expect_s3_class(summary(k), "kits_summary")
})
