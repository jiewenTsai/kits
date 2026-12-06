# hash_of()：小的物件在記憶體裡算、大的寫檔算，md5 相同（都是序列化去掉 14 個位元組的檔頭）

test_that("hash_of() gives the md5 of the serialized bytes without the header, small or large", {
  by_file <- \(x) {
    f <- tempfile()
    on.exit(unlink(f))
    writeBin(serialize(utf8_deep(x), NULL, version = 2L)[-(1:14)], f)
    unname(tools::md5sum(f))
  }
  small <- data.frame(visit_id = paste0("v", 1:50), item_score = rep(0:1, 25))
  expect_identical(hash_of(small), by_file(small))
  large <- data.frame(a = runif(2.2e6))
  expect_gt(as.numeric(utils::object.size(large)), HASH_IN_MEMORY)
  expect_identical(hash_of(large), by_file(large))
  # 字串的編碼標記不影響 md5
  s <- c("café", "x")
  expect_identical(hash_of(s), hash_of(iconv(s, "UTF-8", "latin1")))
})
