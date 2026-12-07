## Runs the author's two NWHI_MERGE.R aggregation lines (2485 and 2489) on NWHI rows rebuilt from the NOAA-CREP
## master, then tests how the WEIGHT_AVG column in NWHI_FINAL_COMPLETE.csv lines up with them.
nwhi_wt <- read.csv("nwhi_wt_reconstructed_from_master.csv"); nwhi_count <- nwhi_wt
suppressWarnings({
nwhi_wt_agg<-aggregate(nwhi_wt,by=list(nwhi_wt$SITE,nwhi_wt$SPECIES,nwhi_wt$TAXONNAME,nwhi_wt$DEPTH_BIN),FUN = mean)   # author's line 2485, verbatim
})
nwhi_count_agg<-aggregate(nwhi_count$COUNT,by=list(nwhi_count$SITE,nwhi_count$SPECIES),FUN=sum)                         # author's line 2489, verbatim
cat("rows wt_agg", nrow(nwhi_wt_agg), " rows count_agg", nrow(nwhi_count_agg), "\n")
orig_ca <- read.csv("/workspace/thesis/gof/input/NWHI/nwhi_count_agg.csv")
cat("author's saved nwhi_count_agg rows", nrow(orig_ca), "; same keys/order as rerun:", identical(paste(orig_ca$Group.1, orig_ca$Group.2), paste(nwhi_count_agg$Group.1, nwhi_count_agg$Group.2)),
    "; counts identical:", isTRUE(all.equal(orig_ca$x, nwhi_count_agg$x)), "\n")
fin <- read.csv("/workspace/thesis/drive/data/NWHI_FINAL_COMPLETE.csv", check.names = FALSE)
fin$key <- paste(fin$SITE, fin$SPECIES)
wk <- paste(nwhi_wt_agg$Group.1, nwhi_wt_agg$Group.2); ck <- paste(nwhi_count_agg$Group.1, nwhi_count_agg$Group.2)
w_correct <- nwhi_wt_agg$Weight..g.[match(fin$key, wk)]            # weight merged by SITE+SPECIES key
pos <- match(fin$key, ck); w_positional <- nwhi_wt_agg$Weight..g.[pos]   # weight pasted by row position next to count_agg
fw <- fin[["WEIGHT_AVG (g)"]]
ok <- function(a, b) mean(abs(a - b) <= pmax(0.01, 0.005 * abs(b)), na.rm = TRUE)
cat("FINAL rows", nrow(fin), "\n")
cat("share of FINAL WEIGHT_AVG equal to key-matched mean weight:", round(ok(fw, w_correct), 4), "\n")
cat("share equal to row-position-matched weight (wt_agg row i next to count_agg row i):", round(ok(fw, w_positional), 4), "\n")
cat("wt_agg order == count_agg order:", identical(wk, ck), "\n")
out <- data.frame(SITE = fin$SITE, SPECIES = fin$SPECIES, final_weight_avg = fw, keymatched_mean_weight = w_correct, positional_weight = w_positional)
write.csv(out, "nwhi_weight_alignment_check.csv", row.names = FALSE)
