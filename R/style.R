# 圖的共用設定（1.0 起：ggplot2 的 autoplot()；spec D9 第 2 點）。
# 樣式用 ggplot2 預設的 theme_grey()，kits 不另寫主題；只有顏色沿用 Okabe-Ito（色盲友善）。
# 多格圖用 facet_wrap()；Wright map（左 1、右 3）用 patchwork。方法回傳 ggplot（或 patchwork），不印出來。
# ggplot2、patchwork 在 Suggests：每個方法先 rlang::check_installed()。
#
# 記憶體：ggplot 的圖層會記住建圖層的那個環境（ggplot2 4.0 的 layer 物件），所以每個方法都分兩步：
# 方法先算好畫圖的資料（小的 data.frame），再交給 draw_*() 畫；draw_*() 的環境裡只有這些小表，
# 圖裡不會留下作答資料或整個結果物件。

PAL <- list(blue = "#0072B2", orange = "#D55E00", black = "#000000", gray = "#7F7F7F", light = "#C7C7C7")
# 線的粗細（ggplot2 的 linewidth，mm）：細、主線、粗（P50）
LW <- list(thin = 0.4, main = 0.7, bold = 1.2)
# 更多的類別：Okabe-Ito 的其他顏色
COL_MANY <- c(PAL$blue, PAL$orange, "#009E73", "#CC79A7", "#E69F00", "#56B4E9")

# 方法的第一行：要 ggplot2（Wright map 也要 patchwork）
need_ggplot <- function(patchwork = FALSE) {
  rlang::check_installed("ggplot2", reason = "to draw kits plots with autoplot().")
  if (patchwork) rlang::check_installed("patchwork", reason = "to draw the Wright map.")
}

# n 個顏色，照 pal 的順序循環
cycle_cols <- function(n, pal = COL_MANY) pal[(seq_len(n) - 1) %% length(pal) + 1]

# 標題：LAB 裡的換行（<br>，kitsPreview 的寫法）換成 \n
gg_text <- function(text) gsub("<br>", "\n", text, fixed = TRUE)

# 一個圖例裡同時有線和點時（例如連結的線和點）：每一項是線還是點、什麼顏色。
# 回傳顏色的 scale，圖例的每一項只畫自己的樣子（點沒有線，線沒有點）。
# points、lines：名字是圖例的字，值是顏色；shapes、linetypes 照 points、lines 的順序
mixed_colour_scale <- function(points = character(), lines = character(), shapes = rep(16, length(points)),
                               linetypes = rep("solid", length(lines)), title = NULL) {
  values <- c(points, lines)
  override <- list(shape = c(shapes, rep(NA, length(lines))),
                   linetype = c(rep("blank", length(points)), linetypes))
  ggplot2::scale_colour_manual(values = values, breaks = names(values), limits = names(values), name = title,
                               guide = ggplot2::guide_legend(override.aes = override))
}
