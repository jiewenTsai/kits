# D 連結的錨題（KIT 題目對到 GSED 題目，和那個 GSED 題目在 dscore key 裡的 tau）。
# 表存在 R/sysdata.rda（kits_anchor_table，37 列：gsed2406 29 題、gsed2510 8 題）；
# 使用者拿的是套件資料 gsed_anchors（同一張表加上 domain 欄，data-raw/gsed_anchors.R）。

# 一個 key 的錨題表（內部用；1.0 起使用者用套件資料 gsed_anchors，自己 filter(key == )）。
# gsed2510 的警告在 kits_linking() 收到這個 key 的錨題時說（warn_gsed2510()）。
kits_anchors <- function(key = c("gsed2406", "gsed2510")) {
  chosen <- match_option(key, c("gsed2406", "gsed2510"), "key")
  out <- filter(kits_anchor_table, key == chosen) |>
    mutate(domain = anchor_domain(item_id))
  rownames(out) <- NULL
  out
}

# gsed2510 的錨題：少、D 的尺度也不同
warn_gsed2510 <- function() {
  kits_warn("Key gsed2510 (dscore: \"In preparation\") covers only the GSED SF and LF items and has another D metric ",
            "than gsed2406: only 8 of the 29 KIT anchors have a tau in it (2 language, 6 motor, no cognitive), ",
            "and its D values are not interchangeable with those of gsed2406. See ?gsed_anchors.",
            class = "kits_warning_anchors")
}

# 錨題的領域，從 KIT 的題號看：lan 語言、body 動作（粗動作和精細動作）、cog 認知
anchor_domain <- function(item_id) {
  case_when(startsWith(item_id, "lan") ~ "lan",
            startsWith(item_id, "body") ~ "motor",
            startsWith(item_id, "cog") ~ "cog",
            .default = NA_character_)
}

# 錨題表的 key（gsed_anchors 的表有 key 欄，只有一個值時記在連結裡）；沒有時 NULL
anchor_key <- function(anchors) {
  if (!"key" %in% names(anchors)) {
    return(NULL)
  }
  keys <- unique(as.character(anchors$key))
  if (length(keys) == 1 && !is.na(keys)) keys else NULL
}
