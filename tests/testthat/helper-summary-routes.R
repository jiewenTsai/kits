# 1.0（spec §7.2）：kits_itemfit()、kits_item_restscore()、kits_marginal_rel()、kits_precision() 改成內部函數，
# 使用者走 summary(item, data = , type = ) 和 summary(item, forms = )。測試用這幾個小函數走新的路；
# 要比數字時（例如給的是參數表，不是 kits_item）照舊直接呼叫內部函數。
fit_of <- function(data, item, type = "conditional") summary(item, data = data, type = "fit", fit_type = type)$fit
restscore_of <- function(data, item, ...) summary(item, data = data, type = "restscore", ...)$restscore
rel_of <- function(data, item) summary(item, data = data, type = "reliability")$reliability
precision_of <- function(item, forms, ...) summary(item, forms = forms, ...)$precision
