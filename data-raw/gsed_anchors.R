# Builds data/gsed_anchors.rda: the anchor items of the link to D (GSED), every dscore key.
#
# The table is the one kits keeps in R/sysdata.rda (kits_anchor_table: KIT item, GSED item, key,
# tau, note), with the domain of each KIT item added from its id (lan, body -> motor, cog).
# It holds summary values of the dscore keys and the matching decisions; no child's data.
#
# Run from the kits/ folder: Rscript data-raw/gsed_anchors.R

e <- new.env()
load("R/sysdata.rda", envir = e)
gsed_anchors <- e$kits_anchor_table
gsed_anchors$domain <- ifelse(startsWith(gsed_anchors$item_id, "lan"), "lan",
                       ifelse(startsWith(gsed_anchors$item_id, "body"), "motor",
                       ifelse(startsWith(gsed_anchors$item_id, "cog"), "cog", NA_character_)))
rownames(gsed_anchors) <- NULL
save(gsed_anchors, file = "data/gsed_anchors.rda", compress = "xz", version = 2)
