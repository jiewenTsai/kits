# 0.35.0：舊的測試照常用要拿掉的函數（它們的數字還要對）。先記成「說過了」，測試不被提醒洗版；
# test-v035.R 的提醒測試自己清掉再記回來。
mark_deprecated_seen <- function() {
  for (f in names(kits:::DEPRECATED_EXPORTS)) assign(f, TRUE, envir = kits:::deprecated_seen)
}
mark_deprecated_seen()
