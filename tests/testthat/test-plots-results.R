# autoplot() 的方法：校準的類別曲線、性別 DIF、題目適配、通過月齡、偏移、篩波次。都是 ggplot，有該有的線和點。

betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = c(-2, -1, 1), a6 = 1.5)
X <- kits_sim(rnorm(600, 0, 1.5), betas, seed = 1)
item <- kits_item(X, scale = "lan M03")

test_that("autoplot(kits_item)：每個分數一條類別機率曲線，一題一格；type = \"expected\" 一題一條線", {
  skip_if_no_ggplot()
  p <- autoplot(item)
  expect_s3_class(p, "ggplot")
  d <- layer_of(p, 1)
  expect_equal(n_panels(p), 6)
  expect_equal(nrow(unique(d[c("PANEL", "group")])), 16)   # 3 + 3 + 2 + 2 + 4 + 2 個分數
  expect_identical(panel_names(p), paste0("a", 1:6))
  one <- autoplot(item, items = "a5")
  d5 <- layer_input(one, 1)
  expect_identical(legend_labels(one), paste("Score", 0:3))
  s1 <- d5[d5$item_score == 1, ]
  probs <- kits:::algo_pcm(s1$theta, coef(item)$beta[coef(item)$item_id == "a5"])$P
  expect_equal(s1$p, probs[, 2])
  d5$item_id <- as.character(d5$item_id)
  expect_equal(d5[c("item_id", "theta", "item_score", "p")], as.data.frame(item, what = "category", items = "a5"),
               ignore_attr = TRUE)   # 圖的資料
  expected <- autoplot(item, type = "expected")
  expect_identical(legend_labels(expected), paste0("a", 1:6))
  expect_equal(nrow(unique(layer_of(expected, 1)["group"])), 6)
  expect_error(autoplot(item, items = "zz"), "zz", class = "kits_error_input")
  expect_error(autoplot(item, type = "info"), "type", class = "kits_error_input")
  flat <- stats::setNames(rep(list(0), 12), sprintf("b%02d", 1:12))
  many <- kits_item(kits_sim(rnorm(600), flat, seed = 3), scale = "x")
  expect_message(p12 <- autoplot(many), "first 9", class = "kits_message_data")
  expect_equal(n_panels(p12), 9)
  expect_equal(nrow(unique(layer_of(p12, 1)[c("PANEL", "group")])), 18)
})

test_that("autoplot(kits_item, type = \"observed\")：每組的通過率、上下短線、虛線的模型曲線", {
  skip_if_no_ggplot()
  grp <- rep(c("g1", "g2"), length.out = nrow(X))
  p <- autoplot(item, type = "observed", data = X, group = grp, items = c("a1", "a5"))
  expect_equal(n_panels(p), 2)
  expect_identical(geoms_of(p), c("GeomLine", "GeomPoint", "GeomLine", "GeomPoint", "GeomText"))
  expect_identical(legend_labels(p, "linetype"), "Model")
  expect_identical(legend_labels(p), c("g1", "g2"))
  b5 <- coef(item)$beta[coef(item)$item_id == "a5"]
  model <- layer_input(p, 1)
  model5 <- model[model$item_id == "a5", ]
  P <- kits:::algo_pcm(model5$theta, b5)$P
  expect_equal(model5$pct, 100 * rowSums(P[, -1]))   # step = 1：P(X >= 1)
  ticks <- layer_input(p, 2)
  expect_setequal(unique(layer_of(p, 2)$y), c(-4, 104))   # 上下的短線
  expect_true(all(ticks$pass[layer_of(p, 2)$y == 104]))
  pts <- layer_input(p, 4)
  pts$group <- as.character(pts$group)
  expect_equal(pts[c("item_id", "group", "theta", "pct")],
               as.data.frame(item, what = "observed", data = X, group = grp, items = c("a1", "a5"))[c("item_id", "group", "theta", "pct")],
               ignore_attr = TRUE)
  # 一段的通過率照手算：g1 的 a1，theta 分 0.5 一段，至少 10 人
  th <- kits_subj(X, item)$theta
  pass <- X[, "a1"] >= 1 & grp == "g1"
  bin <- (floor(th / 0.5) + 0.5) * 0.5
  hand <- tapply(pass[grp == "g1"], bin[grp == "g1"], mean)
  n <- tapply(pass[grp == "g1"], bin[grp == "g1"], length)
  g1a1 <- pts[pts$item_id == "a1" & pts$group == "g1", ]
  expect_equal(g1a1$pct, 100 * as.vector(hand[n >= 10]))
  expect_equal(nrow(layer_input(p, 5)), 2)   # 右下角：兩題的 infit、outfit
  # step 照題：a5 用 score >= 2，模型線跟著換
  p2 <- autoplot(item, type = "observed", data = X, items = "a5", step = c(a5 = 2))
  m2 <- layer_input(p2, 1)
  expect_equal(m2$pct, 100 * rowSums(kits:::algo_pcm(m2$theta, b5)$P[, 3:4]))
  expect_identical(panel_names(p2), "a5 (score >= 2)")
  expect_identical(legend_labels(p2), "All")   # 沒有 group：一條線
  expect_error(autoplot(item, type = "observed"), "responses", class = "kits_error_input")
  expect_error(autoplot(item, type = "observed", data = X, step = 0), "step", class = "kits_error_input")
  expect_error(autoplot(item, type = "observed", data = X, step = c(zz = 2)), "zz",
               class = "kits_error_input")
  expect_error(autoplot(item, type = "observed", data = X, items = "a3", step = 2), "a3",
               class = "kits_error_input")   # a3 只有一個步驟
  na_grp <- replace(grp, 1:5, NA)
  expect_message(autoplot(item, type = "observed", data = X, group = na_grp, items = "a1"),
                 "5 person-wave", class = "kits_message_data")
  one <- autoplot(item, type = "observed", data = X[, "a5", drop = FALSE], items = "a5")
  expect_equal(nrow(layer_input(one, 5)), 0)   # 適配算不出來：沒有註記
  other <- kits_subj(X, item)
  attr(other, "scale") <- "D"
  expect_error(autoplot(item, type = "observed", data = X, scores = other), "scale",
               class = "kits_error_scale")
})

test_that("autoplot(kits_dif)：每題的 dif 和 95% 信賴區間；超過 cut 的上色", {
  skip_if_no_ggplot()
  theta <- seq(-3, 3, length.out = 400)
  boys <- kits_sim(theta, betas, prefix = "b", seed = 1)
  girls <- kits_sim(theta, modifyList(betas, list(a3 = 1.5)), prefix = "g", seed = 2)
  dif <- kits_dif(rbind(boys, girls), rep(c("boy", "girl"), each = 400))
  se <- stats::setNames(dif$items$se, dif$items$item_id)
  expect_identical(names(se), dif$items$item_id)
  expect_true(all(se > 0 & se < 1))
  p <- autoplot(dif)
  d <- layer_input(p, 3)
  flagged <- d[grepl("Favors boy", d$legend), ]
  expect_identical(as.character(flagged$item_id), "a3")
  expect_equal(flagged$upper - flagged$dif, 1.96 * unname(se["a3"]))
  expect_equal(unname(legend_values(p)[grepl("Favors boy", names(legend_values(p)))]), "#0072B2")
  expect_equal(layer_input(p, 1)$xintercept %||% layer_of(p, 1)$xintercept, c(-0.64, -0.43, 0, 0.43, 0.64))   # ref 與 cut 的線
  expect_equal(layer_input(autoplot(dif, ref = NULL), 1)$xintercept %||% layer_of(autoplot(dif, ref = NULL), 1)$xintercept, c(-0.64, 0, 0.64))
  expect_identical(legend_labels(autoplot(dif, items = c("a1", "a2"))), "Within the cut")
  expect_error(autoplot(dif, cut = -1), "cut", class = "kits_error_input")
  expect_error(autoplot(dif, ref = -1), "ref", class = "kits_error_input")
})

test_that("autoplot(kits_itemfit)：infit 和 outfit 每題一點，可以接受的範圍畫成灰色的帶", {
  skip_if_no_ggplot()
  fit <- fit_of(X, item)
  p <- autoplot(fit)
  d <- layer_input(p, 2)
  expect_identical(levels(d$stat), c("infit", "outfit"))
  infit <- d[d$stat == "infit", ]
  expect_equal(infit$value[match(fit$item_id, infit$item_id)], fit$infit)
  band <- layer_of(p, 1)
  expect_equal(c(band$ymin, band$ymax), c(0.6, 1.4))
  outfit_only <- layer_input(autoplot(fit, type = "outfit"), 2)
  expect_true(all(outfit_only$stat == "outfit"))
  expect_error(autoplot(fit, range = c(1.4, 0.6)), "range", class = "kits_error_input")
})

test_that("autoplot(kits_drift)：新舊門檻和那條線；偏移的題上色；type = \"difference\" 是到線的距離", {
  skip_if_no_ggplot()
  new <- kits_sim(rnorm(600, 0.5, 1.5), modifyList(betas, list(a3 = 2)), prefix = "n", seed = 2)
  drift <- kits_drift(new, item)
  p <- autoplot(drift)
  nm <- legend_labels(p)
  expect_true(any(grepl("^Final line", nm)))
  pts <- layer_input(p, 2)
  expect_match(pts$step[pts$legend == "Drift (step dropped)"][1], "^a3:1")
  expect_equal(unname(legend_values(p)["Drift (step dropped)"]), "#D55E00")
  diff <- layer_of(autoplot(drift, type = "difference"), 2)
  resid <- drift$points$resid
  expect_setequal(round(diff$y, 10), round(resid[is.finite(resid)], 10))
  expect_error(autoplot(drift, items = "zz"), "zz", class = "kits_error_input")
})

test_that("autoplot(kits_drift)：判斷用的線（點線）和帶子（虛線）；舊的物件沒有時只畫最後的線", {
  skip_if_no_ggplot()
  new <- kits_sim(rnorm(600, 0.5, 1.5), modifyList(betas, list(a3 = 2)), prefix = "n", seed = 2)
  drift <- kits_drift(new, item)
  p <- autoplot(drift)
  nm <- legend_labels(p)
  expect_true(any(grepl("^Judging line \\(all judged steps\\)", nm)))
  expect_true(any(grepl("^Drift band: \\+/- 2 SD", nm)))
  lines <- layer_input(p, 1)
  first <- lines[lines$kind == "first", ]
  expect_equal(first$y, drift$intercept0 + drift$slope0 * first$x)
  up <- lines[lines$kind == "band" & lines$part == "upper", ]
  lo <- lines[lines$kind == "band" & lines$part == "lower", ]
  expect_equal(up$y - lo$y, rep(2 * drift$band, 2))
  # 帶子外的判斷步驟就是偏移的點
  pts <- as.data.frame(drift$points)
  out <- pts$judged & abs(pts$thr_ref - drift$intercept0 - drift$slope0 * pts$thr_new) > drift$band
  expect_equal(out, pts$judged & pts$dropped)
  old <- drift
  old$intercept0 <- old$slope0 <- old$band <- NULL
  old_lines <- layer_input(autoplot(old), 1)
  expect_equal(unique(old_lines$kind), "final")
})

test_that("autoplot(kits_norm_screen)：每個波次最低分的比例；拿掉的波次是橘色；cut 是虛線", {
  skip_if_no_ggplot()
  set.seed(5)
  age <- runif(900, 3, 30)
  wave <- round(age / 6) * 6
  D <- 20 + 15 * log(age) + rnorm(900, 0, 3)
  D[wave == 6][1:60] <- min(D[wave == 6])
  screen <- kits_norm_screen(D, wave)
  p <- autoplot(screen)
  expect_identical(legend_labels(p, "fill"), c("In the norms", "Left out"))
  d <- layer_input(p, 1) %||% p$data
  expect_identical(as.character(d$wave[d$legend == "Left out"]), "6")
  expect_equal(layer_of(p, 2)$yintercept, screen$cut)
})

test_that("autoplot(kits_item_table)：DIF 的顏色照方向（focal 橘、ref 藍）；男女以外的組也可以畫", {
  skip_if_no_ggplot()
  set.seed(1)
  age <- stats::runif(800, 3, 24)
  D <- 20 + 15 * log(age) + stats::rnorm(800, 0, 3)
  norm <- kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1),
                     by = data.frame(domain = rep("lan", 800)))
  thr <- data.frame(item_id = c("a1", "a2", "a3", "a4"), item_score = 1, thr = c(40, 55, 65, 60),
                    domain = "lan")
  pass <- pass_resp(c(a1 = 4.5, a2 = 11, a3 = 20, a4 = 15), age)
  # 一個 kits_dif()（ref = "M"）：dif > 0 對 F 有利
  dif <- data.frame(item_id = c("a1", "a2", "a3", "a4"), dif = c(0, 0.5, -0.6, 0.1))
  attr(dif, "groups") <- list(ref = "M", focal = "F", n = c(M = 400, F = 400))
  tab <- kits_item_table(thr, norm, data = pass, dif = dif)
  expect_identical(tab$DIF[match(c("a2", "a3"), tab$item_id)], c("favors F", "favors M"))
  expect_true(all(tab$empirical))   # 每題都畫在觀察到的 50% 通過月齡
  expect_identical(tab$x, tab$age50)
  colour_of <- function(p, name) unname(legend_values(p)[name])
  p <- autoplot(tab)
  expect_identical(colour_of(p, "Favors F"), "#D55E00")
  expect_identical(colour_of(p, "Favors M"), "#0072B2")
  expect_s3_class(autoplot(tab, type = "ladder", ages = c(6, 12, 18)), "ggplot")
  # 男女：和以前相同的顏色（ref = "girl" 時也一樣）
  attr(dif, "groups") <- list(ref = "girl", focal = "boy", n = c(girl = 400, boy = 400))
  tab_g <- kits_item_table(thr, norm, data = pass, dif = dif)
  p <- autoplot(tab_g)
  expect_identical(colour_of(p, "Favors girls"), "#D55E00")
  expect_identical(colour_of(p, "Favors boys"), "#0072B2")
})

test_that("圖裡不留作答資料：autoplot() 的圖只有畫圖用的小表", {
  skip_if_no_ggplot()
  big <- kits_sim(rnorm(3000, 0, 1.5), betas, seed = 4)
  size <- function(n) {
    Xn <- big[seq_len(n), ]
    length(serialize(autoplot(item, type = "observed", data = Xn, items = "a1"), NULL))
  }
  # 作答多 5 倍，圖只多一點（多的是上下短線和段落；不是整份作答）
  expect_lt(size(3000) - size(600), length(serialize(big, NULL)) / 2)
})
