# 照組的常模（kits_norms(..., by = )）：每組和只用這組的 kits_norms() 完全相同；同齡 z 用自己那組的曲線；
# 圖一組一格。

set.seed(11)
age <- runif(1200, 3, 30)
sex <- rep(c("boy", "girl"), 600)
domain <- rep(c("lan", "motor"), each = 600)
D <- 20 + 15 * log(age) + ifelse(sex == "girl", 1, 0) + ifelse(domain == "motor", 3, 0) +
  2.5 * rt(1200, 6)
by_sex <- kits_norms(D, age, ages = 3:30, degrees = c(3, 2, 1, 1), by = data.frame(sex = sex))

# 一組的列，拿掉組的欄
group_rows <- function(norm, keep) {
  as.data.frame(norm)[keep, setdiff(names(norm$table), norm$by)]
}

test_that("每組的常模和只用這組的 kits_norms() 完全相同（容許誤差 0）；組的欄在前", {
  for (g in c("boy", "girl")) {
    alone <- kits_norms(D[sex == g], age[sex == g], ages = 3:30, degrees = c(3, 2, 1, 1))
    mine <- group_rows(by_sex, by_sex$table$sex == g)
    expect_equal(mine, as.data.frame(alone), tolerance = 0, ignore_attr = TRUE)
  }
  expect_identical(names(by_sex$table)[1:2], c("sex", "age_m"))
  expect_s3_class(by_sex, "kits_norms")
  expect_identical(by_sex$by, "sex")
  expect_identical(kits_provenance(by_sex)$settings$by, "sex")
  expect_named(by_sex$coef, c("sex = boy", "sex = girl"))
  expect_true(all(grepl("^sex = (boy|girl): ", by_sex$diagnostics$check)))
  expect_true(all(by_sex$diagnostics$group %in% c("sex = boy", "sex = girl")))
})

test_that("kits_subj 的 by 是欄名：領域和性別兩欄；和數字的 by 相同", {
  s <- structure(data.frame(visit_id = paste0("p", 1:1200), theta = D, age_m = age, sex = sex,
                            domain = domain),
                 class = c("kits_subj", "kits_table", "data.frame"), scale = "D")
  two <- kits_norms(s, ages = 3:30, degrees = c(3, 2, 1, 1), by = c("domain", "sex"))
  expect_identical(names(two$table)[1:3], c("domain", "sex", "age_m"))
  num <- kits_norms(D, age, ages = 3:30, degrees = c(3, 2, 1, 1),
                    by = data.frame(domain = domain, sex = sex))
  expect_equal(as.data.frame(two), as.data.frame(num), tolerance = 0, ignore_attr = TRUE)
  keep <- domain == "motor" & sex == "girl"
  alone <- kits_norms(D[keep], age[keep], ages = 3:30, degrees = c(3, 2, 1, 1))
  mine <- group_rows(two, two$table$domain == "motor" & two$table$sex == "girl")
  expect_equal(mine, as.data.frame(alone), tolerance = 0, ignore_attr = TRUE)
  expect_error(kits_norms(s, ages = 3:30, by = "cohort"), "cohort", class = "kits_error_input")
  expect_error(kits_norms(D, age, ages = 3:30, by = "sex"), "data.frame",
               class = "kits_error_input")
})

test_that("一組太小時，錯誤說出是哪一組；by 有 NA 時停下來", {
  small <- c(rep("big", 1190), rep("tiny", 10))
  err <- expect_error(kits_norms(D, age, ages = 3:30, degrees = c(3, 2, 1, 1),
                                 by = data.frame(g = small)),
                      class = "kits_error_data")
  expect_match(conditionMessage(err), "^g = tiny: ")
  expect_error(kits_norms(D, age, ages = 3:30, by = data.frame(sex = replace(sex, 3, NA))), "NA",
               class = "kits_error_data")
  expect_error(kits_norms(D, age, ages = 3:30, by = data.frame(sex = sex[-1])), "one row per score",
               class = "kits_error_input")
})

test_that("kits_norm_z()：每個孩子用自己那組的曲線；沒有組的欄時說清楚；沒有常模的組是 NA", {
  z <- kits_norm_z(D, age, by_sex, by = data.frame(sex = sex))
  for (g in c("boy", "girl")) {
    curve <- group_rows(by_sex, by_sex$table$sex == g)
    expect_identical(z[sex == g], kits_norm_z(D[sex == g], age[sex == g], curve))
  }
  expect_error(kits_norm_z(D, age, by_sex), "by = data.frame", class = "kits_error_input")
  s <- structure(data.frame(visit_id = paste0("p", 1:1200), theta = D, age_m = age, sex = sex),
                 class = c("kits_subj", "kits_table", "data.frame"))
  expect_identical(kits_norm_z(s, by_sex)$z, z)
  expect_error(kits_norm_z(s[c("visit_id", "theta", "age_m")], by_sex), "sex",
               class = "kits_error_input")
  other <- replace(sex, 1:2, "other")
  expect_message(z2 <- kits_norm_z(D, age, by_sex, by = data.frame(sex = other)), "sex = other",
                 class = "kits_message_data")
  expect_true(all(is.na(z2[1:2])))
})

test_that("autoplot()：一個分數 x 一組一格；分數也是組時一列一個分數；孩子只畫在一個常模後面", {
  skip_if_no_ggplot()
  p <- autoplot(by_sex)
  lines <- layer_of(p, 1)
  expect_equal(nrow(unique(lines[c("PANEL", "group")])), 10)   # 兩格 x 5 條百分位線
  expect_identical(unique(lines$colour), c("#0072B2", "#D55E00"))
  expect_identical(panel_names(p), c("Boys", "Girls"))
  two <- kits_norms(D, age, ages = 3:30, degrees = c(3, 2, 1, 1),
                    by = data.frame(domain = domain, sex = sex))
  p2 <- autoplot(two)
  expect_equal(n_panels(p2), 4)
  expect_equal(nrow(unique(layer_of(p2, 1)[c("PANEL", "group")])), 20)
  expect_equal(max(ggplot2::ggplot_build(p2)$layout$layout$COL), 2)   # 一欄一組（性別）
  motor <- two
  motor$table <- dplyr::filter(two$table, domain == "motor")   # 只畫一部分：表的子集
  p3 <- autoplot(motor, pct = c(10, 50, 90))
  expect_equal(nrow(unique(layer_of(p3, 1)[c("PANEL", "group")])), 6)
  children <- data.frame(theta = D, age_m = age, sex = sex)
  with_children <- autoplot(by_sex, scores = children)
  expect_identical(geoms_of(with_children), c("GeomTile", "GeomLine"))   # 孩子的格子在線的後面
  expect_setequal(as.character(layer_input(with_children, 1)$panel), c("Boys", "Girls"))
  expect_error(autoplot(by_sex, scores = children[c("theta", "age_m")]), "sex",
               class = "kits_error_input")
  single <- kits_norms(D, age, ages = 3:30, degrees = c(3, 2, 1, 1))
  expect_s3_class(autoplot(single, scores = children), "ggplot")
  expect_error(autoplot(single, d = D, age_m = age), "does not have", class = "kits_error_input")
})
