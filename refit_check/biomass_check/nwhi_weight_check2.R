## Follow-up: test which row ORDER of the author's nwhi_wt_agg reproduces the WEIGHT_AVG column of NWHI_FINAL_COMPLETE.csv
## when pasted by position against the FINAL rows (FINAL rows are sorted by SITE then SPECIES code).
nwhi_wt <- read.csv("nwhi_wt_reconstructed_from_master.csv")
suppressWarnings(nwhi_wt_agg<-aggregate(nwhi_wt,by=list(nwhi_wt$SITE,nwhi_wt$SPECIES,nwhi_wt$TAXONNAME,nwhi_wt$DEPTH_BIN),FUN = mean))
fin <- read.csv("/workspace/thesis/drive/data/NWHI_FINAL_COMPLETE.csv", check.names = FALSE); fw <- fin[["WEIGHT_AVG (g)"]]
ok <- function(a, b) mean(abs(a - b) <= pmax(0.01, 0.005 * abs(b)), na.rm = TRUE)
w <- nwhi_wt_agg
ords <- list(as_aggregated = seq_len(nrow(w)), site_species = order(w$Group.1, w$Group.2), site_taxonname = order(w$Group.1, w$Group.3),
             species_site = order(w$Group.2, w$Group.1), taxonname_site = order(w$Group.3, w$Group.1))
for (n in names(ords)) cat(sprintf("%-15s positional match share: %.4f\n", n, ok(fw, w$Weight..g.[ords[[n]]])))
## is FINAL itself sorted by SITE then SPECIES?
cat("FINAL sorted by SITE,SPECIES:", identical(order(fin$SITE, fin$SPECIES), seq_len(nrow(fin))), "\n")
