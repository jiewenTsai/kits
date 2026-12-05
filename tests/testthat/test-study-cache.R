# 容器查詢的快取（R/cache.R）：結果和不用快取時 identical()，訊息照樣出現，筆數有上限

cache_study <- function() {
  d <- as.data.frame(kitm03$responses)
  d <- d[d$wave_m %in% c(3, 6) & d$domain == "lan", ]
  list(st = suppressMessages(update(kits(), data = d)), d = d)
}

test_that("cached queries are identical to uncached ones", {
  s <- cache_study()
  study_cache_clear()
  first <- predict(s$st, s$d)
  again <- predict(s$st, s$d)                       # 從快取拿
  old <- options(kits.cache = FALSE)
  none <- predict(s$st, s$d)                        # 不用快取
  items_none <- as.data.frame(s$st, what = "items", newdata = s$d)
  options(old)
  expect_identical(again, first)
  expect_identical(none, first)
  expect_identical(as.data.frame(s$st, what = "items", newdata = s$d), items_none)
})

test_that("a changed study or changed data is not served from the cache", {
  s <- cache_study()
  study_cache_clear()
  a <- predict(s$st, s$d)
  d2 <- s$d
  d2$item_score[1] <- if (d2$item_score[1] == 0) 1 else 0
  b <- predict(s$st, d2)
  expect_false(identical(a$theta, b$theta))
  st2 <- s$st
  st2$bank$beta[1] <- st2$bank$beta[1] + 0.5
  c2 <- predict(st2, s$d)
  expect_false(identical(a$theta, c2$theta))
})

test_that("the message about scales with no bank shows every time", {
  s <- cache_study()
  d <- as.data.frame(kitm03$responses)
  d <- d[d$wave_m == 3 & d$domain %in% c("lan", "motor"), ]
  study_cache_clear()
  expect_message(predict(s$st, d), "No bank", class = "kits_message_data")
  expect_message(predict(s$st, d), "No bank", class = "kits_message_data")
})

test_that("each cache keeps at most its limit", {
  study_cache_clear()
  for (i in seq_len(STUDY_CACHE_MAX[["md5"]] + 5)) study_cached("md5", study_key(i), \() i)
  expect_length(study_cache$md5, STUDY_CACHE_MAX[["md5"]])
  expect_identical(study_cached("md5", study_key(1L), \() "new"), "new")   # 最早的已經丟掉
  study_cache_clear()
  expect_length(ls(study_cache), 0)
})
