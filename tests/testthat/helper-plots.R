# 圖（ggplot2 的 autoplot()）的測試工具：不比像素，比畫的資料、格子、標籤
skip_if_no_ggplot <- function() {
  testthat::skip_if_not_installed("ggplot2")
}
autoplot <- function(...) ggplot2::autoplot(...)
# 第 i 個圖層畫的資料（ggplot_build 之後）
layer_of <- function(p, i) ggplot2::layer_data(p, i)
# 第 i 個圖層的輸入資料（建圖時給的表）
layer_input <- function(p, i) {
  d <- p$layers[[i]]$data
  if (is.data.frame(d)) d else p$data   # 沒有自己的資料時是整張圖的資料
}
# 每個圖層的 geom 名稱
geoms_of <- function(p) unname(vapply(p$layers, function(l) class(l$geom)[1], character(1)))
# 標題、軸的字
labs_of <- function(p) ggplot2::get_labs(p)
# 格子數
n_panels <- function(p) nrow(ggplot2::ggplot_build(p)$layout$layout)
# 格子的名字（facet_wrap 的 panel 欄）
panel_names <- function(p) {
  lay <- ggplot2::ggplot_build(p)$layout$layout
  as.character(lay[[setdiff(names(lay), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y"))[1]]])
}
# 某個 scale（例如 "colour"）的圖例項目和值
scale_of_plot <- function(p, aes) ggplot2::ggplot_build(p)$plot$scales$get_scales(aes)
legend_labels <- function(p, aes = "colour") {
  s <- scale_of_plot(p, aes)
  as.character(s$get_labels())
}
legend_values <- function(p, aes = "colour") {
  s <- scale_of_plot(p, aes)
  stats::setNames(s$map(s$get_breaks()), s$get_breaks())
}
