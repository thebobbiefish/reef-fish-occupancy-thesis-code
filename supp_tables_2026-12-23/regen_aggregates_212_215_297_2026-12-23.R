# rev5.17c numbers: 215-combination screened set (212 + refitted American Samoa SCRU, SCSC, SCSI)
# and standardized 500-replicate MacKenzie-Bailey GOF summaries. 2026-12-17 (CST).
# Inputs are the verified outputs of the 2026-12-16 refit bootstrap (seed 20261125, B = 1000) and the
# 2026-12-17 compiled 500-rep GOF table. Nothing is re-simulated here; aggregates are sums of saved
# species x region replicate totals, so the 212 set reproduces bootstrap_aggregate_SSB.csv exactly.
suppressMessages(library(utils))
BOOT <- "/workspace/thesis/as_parrotfish_refit_2026-12-16/boot/results_ostar_refit3_replicates"
GOF  <- "/workspace/thesis/gof_500_2026-12-16/compiled/GOF_500rep_standardized_5fam_species_region_2026-12-17.csv"
OUT  <- "/workspace/thesis/supp_and_fig4_2026-12-23/data"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

sp  <- read.csv(file.path(BOOT, "bootstrap_species_region_SSB.csv"), stringsAsFactors = FALSE)
rep <- read.csv(gzfile(file.path(BOOT, "replicates_species_region_totals.csv.gz")), stringsAsFactors = FALSE)
agg_saved <- read.csv(file.path(BOOT, "bootstrap_aggregate_SSB.csv"), stringsAsFactors = FALSE)

key <- function(r, s) paste(r, s, sep = "_")
info <- sp[sp$measure == "uncorrected", c("region", "species", "taxon", "family", "in_main_tables", "in_previous_reliable_set_297", "flagged", "mean_psi", "mean_p", "n_detection_sites")]
info$k <- key(info$region, info$species)
add3 <- key("SAMOA", c("SCRU", "SCSC", "SCSI"))
stopifnot(all(add3 %in% info$k), !any(info$in_main_tables[info$k %in% add3]))
set212 <- info$k[info$in_main_tables %in% TRUE]
set215 <- c(set212, add3)
set297 <- info$k[info$in_previous_reliable_set_297 %in% TRUE]
stopifnot(length(set212) == 212, length(set215) == 215, all(add3 %in% set297))
cat("sets:", length(set212), length(set215), length(set297), "\n")

meas <- c("uncorrected", "occupancy_allsite_psi", "occupancy_only_psi", "corrected_psi_p")
PT <- sapply(meas, function(m) { d <- sp[sp$measure == m, ]; setNames(d$point_t, key(d$region, d$species)) })
B <- max(rep$rep); stopifnot(B == 1000)
rep$k <- key(rep$region, rep$species)
BT <- lapply(meas, function(m) { d <- rep[rep$measure == m, ]; xtabs(total_t ~ k + rep, data = d) })
names(BT) <- meas

fam5 <- c("Acanthuridae", "Scaridae", "Carangidae", "Lutjanidae", "Holocentridae")
regs <- c("MHI", "NWHI", "MARI", "PRIA", "SAMOA")
groups <- function(S) {
  fi <- info[match(S, info$k), ]
  g <- list()
  for (f in fam5) for (r in regs) g[[paste("family_region", f, r, sep = "|")]] <- S[fi$family == f & fi$region == r]
  for (f in fam5) g[[paste("family_pooled_all_regions", f, "ALL", sep = "|")]] <- S[fi$family == f]
  for (f in fam5) g[[paste("family_pooled_excl_NWHI", f, "ALL_excl_NWHI", sep = "|")]] <- S[fi$family == f & fi$region != "NWHI"]
  for (r in regs) g[[paste("region_five_families", "ALL_FIVE", r, sep = "|")]] <- S[fi$region == r]
  g[["all_five_families_all_regions|ALL_FIVE|ALL"]] <- S
  g[["all_five_families_excl_NWHI|ALL_FIVE|ALL_excl_NWHI"]] <- S[fi$region != "NWHI"]
  g
}
agg_set <- function(S, tag) {
  out <- list()
  for (nm in names(groups(S))) {
    idx <- groups(S)[[nm]]; if (!length(idx)) next
    p <- strsplit(nm, "|", fixed = TRUE)[[1]]
    for (m in meas) {
      bt <- colSums(BT[[m]][idx, , drop = FALSE]); pt <- sum(PT[idx, m])
      bu <- colSums(BT$uncorrected[idx, , drop = FALSE]); pu <- sum(PT[idx, "uncorrected"])
      out[[length(out) + 1]] <- data.frame(set = tag, level = p[1], family = p[2], region = p[3], measure = m,
        n = length(idx), point_t = pt, ci_lo_t = unname(quantile(bt, 0.025)), ci_hi_t = unname(quantile(bt, 0.975)),
        boot_mean_t = mean(bt), ratio_point = pt / pu,
        ratio_ci_lo = unname(quantile(bt / bu, 0.025)), ratio_ci_hi = unname(quantile(bt / bu, 0.975)))
    }
  }
  do.call(rbind, out)
}
A212 <- agg_set(set212, "screened_212"); A215 <- agg_set(set215, "screened_215"); A297 <- agg_set(set297, "all_297")

# validation: 212 and 297 against the saved aggregates from the bootstrap run
chk <- function(A, tag) {
  s <- agg_saved[agg_saved$set == tag, ]
  m <- merge(A, s, by.x = c("level", "family", "region", "measure"), by.y = c("level", "family", "region", "measure"))
  stopifnot(nrow(m) == nrow(s))
  d <- max(abs(c(m$point_t.x - m$point_t.y, m$ci_lo_t.x - m$ci_lo_t.y, m$ci_hi_t.x - m$ci_hi_t.y)))
  cat("validation vs saved", tag, ": rows", nrow(m), " max abs diff (t)", signif(d, 3), "\n")
  stopifnot(d < 1e-6)
}
chk(A212, "excluding_flagged_212"); chk(A297, "including_flagged_297")
allA <- rbind(A212, A215, A297)
write.csv(allA, file.path(OUT, "aggregates_212_215_297.csv"), row.names = FALSE)

# combination-level statistics (Table 5A, Spearman, counts)
combo <- function(S, tag) {
  fi <- info[match(S, info$k), ]
  u <- PT[S, "uncorrected"]; o <- PT[S, "occupancy_allsite_psi"]; c1p <- PT[S, "corrected_psi_p"]
  r <- o / u; rp <- c1p / u; p <- fi$mean_p
  cls <- cut(p, c(-Inf, 0.25, 0.5, 0.75, Inf), right = FALSE, labels = c("p<0.25", "0.25-0.50", "0.50-0.75", "p>=0.75"))
  cat("\n==", tag, " n =", length(S), "\n")
  cat(" Eq12 > uncorrected:", sum(r > 1), " lower:", sum(r < 1), " equal:", sum(r == 1), "\n")
  print(table(fi$family[r < 1])[fam5])
  t5 <- data.frame(class = levels(cls), n = as.vector(table(cls)),
                   median_ratio = as.vector(tapply(r, cls, median)), pct_gt = as.vector(100 * tapply(r > 1, cls, mean)),
                   median_ratio_1p = as.vector(tapply(rp, cls, median)))
  print(t5, digits = 4)
  s1 <- suppressWarnings(cor.test(log(r), p, method = "spearman")); s2 <- suppressWarnings(cor.test(log(r), fi$mean_psi, method = "spearman"))
  s3 <- suppressWarnings(cor.test(log(rp), p, method = "spearman"))
  cat(sprintf(" Spearman log(Eq12/U) vs p: rho = %.4f P = %.3g; vs psi: rho = %.4f P = %.4f; log(1/p ratio) vs p: rho = %.4f P = %.3g\n",
              s1$estimate, s1$p.value, s2$estimate, s2$p.value, s3$estimate, s3$p.value))
  cat(" min p:", min(p), "\n")
  t5$set <- tag; t5
}
T5 <- rbind(combo(set212, "screened_212"), combo(set215, "screened_215"))
write.csv(T5, file.path(OUT, "table5A_detection_class_212_215.csv"), row.names = FALSE)

# relative interval width (Eq. 12) for family x region cells
for (S in c("screened_212", "screened_215")) {
  d <- allA[allA$set == S & allA$level == "family_region" & allA$measure == "occupancy_allsite_psi", ]
  d$rel <- (d$ci_hi_t - d$ci_lo_t) / d$point_t
  cat(S, " widest:", d$family[which.max(d$rel)], d$region[which.max(d$rel)], " narrowest:", d$family[which.min(d$rel)], d$region[which.min(d$rel)], "\n")
}

# ----- GOF, standardized 500 replicates -----
g <- read.csv(GOF, stringsAsFactors = FALSE)
cat("\nGOF rows:", nrow(g), " status:"); print(table(g$status))
tested <- g[!is.na(g$p_value), ]
tested$pass2 <- tested$p_value >= 0.05
stopifnot(all(tested$pass2 == as.logical(tested$pass)))
cat("nsim_ok range:", range(tested$nsim_ok), " nsim_requested:", unique(tested$nsim_requested), " n with nsim_ok < 500:", sum(tested$nsim_ok < 500), "\n")
gs <- function(d) c(tested = nrow(d), pass = sum(d$pass2), fail = sum(!d$pass2), pct = 100 * mean(d$pass2),
                    med = median(d$c_hat), q1 = unname(quantile(d$c_hat, 0.25)), q3 = unname(quantile(d$c_hat, 0.75)),
                    min = min(d$c_hat), max = max(d$c_hat))
res <- list(overall = gs(tested))
for (f in fam5) res[[f]] <- gs(tested[tested$FAMILY == f, ])
for (f in fam5) for (r in regs) { d <- tested[tested$FAMILY == f & tested$REGION == r, ]; if (nrow(d)) res[[paste(f, r)]] <- gs(d) }
G <- do.call(rbind, res); print(round(G, 3))
write.csv(data.frame(group = rownames(G), G), file.path(OUT, "gof500_summaries.csv"), row.names = FALSE)
# holocentrid failures
hf <- tested[tested$FAMILY == "Holocentridae" & !tested$pass2, ]
hf$mean_p <- info$mean_p[match(key(hf$REGION, hf$SPECIES), info$k)]
print(hf[, c("REGION", "SPECIES", "n_sites_det", "p_value", "c_hat", "mean_p")])
cat("holocentrid fails:", nrow(hf), " <20 sites:", sum(hf$n_sites_det < 20), " of those with mean p <= 0.06:", sum(hf$n_sites_det < 20 & hf$mean_p <= 0.06), "\n")
# American Samoa parrotfishes at 500 reps
print(g[g$REGION == "SAMOA" & g$SPECIES %in% c("SCRU", "SCSC", "SCSI"), c("SPECIES", "nsim_ok", "p_value", "c_hat", "pass")])
