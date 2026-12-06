# 容器查詢的快取（只在 kits 內部，不改任何結果）
#
# predict(st, d) 和 as.data.frame(st, what = "items" | "raw_table" | "vertical", newdata = d) 都要
# 同一份資料的「量尺分塊」、校準量尺上的分數（kits_subj()）、重建的連結（含 bootstrap 抽樣）和題庫的門檻。
# 這些只由內容決定（同樣的研究表、同樣的資料，結果 identical()），所以用內容的指紋（rlang::hash()）
# 當鑰匙，算一次存起來：kitsUI 一個分頁換到另一個分頁時不重算（kitsUI 0.9.9 的 round$memo 也是這樣）。
#
# update(x, data = ) 和 update(x, anchors = ) 也把算好的東西放進來（同樣的鑰匙）：這一輪的分數（波次摘要算的，
# study_wave_scores()）、資料的 md5、剛建好的連結。所以這一輪之後的第一個查詢也不重算。
# 例外：update(x, data = , details = TRUE) 的分數用 item 算（details 的 scores 要和 kits_subj(X, item, persons = )
# 完全相同），不放進快取；之後第一次 predict() 才算（kitsUI 不用 predict() 算這一輪的分數）。
#
# 記憶體有上限：每一種最多存 STUDY_CACHE_MAX 筆，滿了丟掉最早的一筆。
# 研究物件本身不放快取（物件不變、saveRDS() 的檔案不變大）。
# 關掉：options(kits.cache = FALSE)；清掉：kits:::study_cache_clear()。

STUDY_CACHE_MAX <- c(parts = 4L, own = 64L, links = 32L, thr = 64L, md5 = 16L)
study_cache <- new.env(parent = emptyenv())

study_cache_clear <- function() {
  rm(list = ls(study_cache, all.names = TRUE), envir = study_cache)
  invisible(NULL)
}

# kind 這一種、鑰匙 key 的值；沒有時算 fun() 存起來
study_cached <- function(kind, key, fun) {
  if (isFALSE(getOption("kits.cache", TRUE))) {
    return(fun())
  }
  store <- study_cache[[kind]] %||% list()
  hit <- store[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  value <- fun()
  store[[key]] <- value
  if (length(store) > STUDY_CACHE_MAX[[kind]]) store <- store[-1]
  study_cache[[kind]] <- store
  value
}

study_key <- function(...) rlang::hash(list(...))
