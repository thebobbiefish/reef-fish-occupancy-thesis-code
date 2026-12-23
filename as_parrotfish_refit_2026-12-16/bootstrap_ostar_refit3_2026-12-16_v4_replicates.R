# COPY of /workspace/thesis/bootstrap_ostar_2026-11-27/bootstrap_ostar.R (2026-12-16).
# Changes: input rows = copy with refit psi/p SEs for SAMOA SCRU, SCSC, SCSI; all-site psi file = copy plus refit all-site psi
# for those three; outputs written to this refit folder. Method, B, seed and streams unchanged.
# Full site bootstrap of SSB including the all-site occupancy two-part estimator (O*).
# Same design as bootstrap_full.R: B = 1000, seed 20261125, k0fill, one z per species x region
# per replicate, logit-SE cap 2. Adds O* = A_h * mean(psi over ALL surveyed sites in the stratum)
# * mean(biomass at recorded sites). TU, TO and TC are recomputed to confirm the resampling
# matches the existing pipeline (point estimates must agree).
#
# Usage (from this folder):  Rscript bootstrap_ostar.R
# Optional env: BOOT_B, BOOT_CORES, BOOT_OUT
#
# Base R only (parallel is part of recommended/base).

args <- commandArgs(trailingOnly = TRUE)
CAP <- 2
B <- as.integer(Sys.getenv("BOOT_B", "1000"))
SEED <- 20261125L
NCORES <- as.integer(Sys.getenv("BOOT_CORES", "2"))
CHUNK <- 50L
here <- "/workspace/thesis/bootstrap_ostar_2026-11-27"
if (is.na(here) || here == "NA") here <- "."
IN <- file.path(here, "..", "bootstrap_biomass_2026-11-25")
OUT <- file.path("/workspace/thesis/as_parrotfish_refit_2026-12-16/boot", Sys.getenv("BOOT_OUT", "results_ostar_refit3_replicates"))
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
library(parallel)
t0 <- Sys.time()

norm_id <- function(x) gsub("_", "-", as.character(x), fixed = TRUE)

strata <- read.csv(file.path(IN, "inputs", "strata.csv"), stringsAsFactors = FALSE, na.strings = "")
sites  <- read.csv(file.path(IN, "inputs", "sites.csv"),  stringsAsFactors = FALSE, na.strings = "")
rows   <- read.csv("/workspace/thesis/as_parrotfish_refit_2026-12-16/boot/site_species_rows_with_se_refit3.csv", stringsAsFactors = FALSE, na.strings = "")
allpsi <- read.csv("/workspace/thesis/as_parrotfish_refit_2026-12-16/boot/allsite_psi_with_stratum_refit3_v2.csv", stringsAsFactors = FALSE, na.strings = "")
flags  <- read.csv("/workspace/thesis/bootstrap_ostar_2026-11-27/species_flags_212.csv", stringsAsFactors = FALSE, na.strings = "")
tf <- function(x) if (is.logical(x)) x else x %in% c("True", "TRUE", "true")
rows$species_level <- tf(rows$species_level)
for (cc in c("species_level", "in_main_tables", "in_previous_reliable_set_297", "flagged")) {
  if (cc %in% names(flags)) flags[[cc]] <- tf(flags[[cc]])
}

# ---- sites / strata (same drop of missing sector as the existing pipeline)
sites$site <- norm_id(sites$site)
rows$site <- norm_id(rows$site)
allpsi$site <- norm_id(allpsi$site)
n_na_rows <- sum(is.na(rows$h)); n_na_sites <- sum(is.na(sites$h))
rows <- rows[!is.na(rows$h), ]
sites <- sites[!is.na(sites$h), ]
stopifnot(!anyDuplicated(sites$site))
sites <- sites[order(sites$h, sites$site), ]
sites$idx <- seq_len(nrow(sites))
strata <- strata[match(unique(sites$h), strata$h), ]
rows$h_n <- match(rows$h, strata$h)
rows$sidx <- sites$idx[match(rows$site, sites$site)]
stopifnot(!anyNA(rows$sidx), !anyNA(rows$h_n), !anyNA(rows$bd_g_m2), !anyNA(rows$p), !anyNA(rows$psi))

# all-site psi, only sites that are in the resampled sites table
allpsi$sidx <- sites$idx[match(allpsi$site, sites$site)]
allpsi$h_n <- match(allpsi$h, strata$h)
n_all_drop <- sum(is.na(allpsi$sidx) | is.na(allpsi$h_n))
allpsi <- allpsi[!is.na(allpsi$sidx) & !is.na(allpsi$h_n), ]

rows$sp_key <- paste(rows$region, rows$species, sep = "|")
allpsi$sp_key <- paste(allpsi$region, allpsi$species, sep = "|")
rows$grp <- paste(rows$sp_key, rows$h, sep = "||")
allpsi$grp <- paste(allpsi$sp_key, allpsi$h, sep = "||")
ug <- unique(rows$grp)
rows$g <- match(rows$grp, ug)
gi <- rows[!duplicated(rows$g), c("g", "sp_key", "h", "h_n", "grp")]
gi <- gi[order(gi$g), ]
gA <- strata$area_ha[gi$h_n]
gN <- strata$n_sites[gi$h_n]
spk <- unique(rows$sp_key)
gi$s <- match(gi$sp_key, spk)
sinfo <- rows[!duplicated(rows$sp_key), c("sp_key", "region", "species", "family", "taxon", "species_level")]
sinfo <- sinfo[match(spk, sinfo$sp_key), ]
sinfo <- merge(sinfo, flags[, c("region", "species", "n_detection_sites", "in_main_tables", "in_previous_reliable_set_297", "flagged", "mean_psi", "mean_p")],
               by = c("region", "species"), all.x = TRUE, sort = FALSE)
sinfo <- sinfo[match(spk, sinfo$sp_key), ]

# map allpsi groups onto the detection species x stratum groups
allpsi$g <- match(allpsi$grp, ug)  # NA if a stratum has psi but no detections (not used for biomass)
allpsi_g <- allpsi[!is.na(allpsi$g), ]
# how many detection groups have all-site psi?
n_g_with_all <- length(unique(allpsi_g$g))
cat("detection groups", length(ug), " with all-site psi", n_g_with_all, " allpsi rows used", nrow(allpsi_g), "\n")

p0_species <- unique(rows$sp_key[rows$p <= 0])
rowbp <- ifelse(rows$p > 0, rows$bd_g_m2 / rows$p, 0)

# ---- logit-scale SEs (same rule as bootstrap_full.R) for detection-row TO/TC and for all-site O*
ok_se <- function(x) is.finite(x) & x > 0 & x < 0.5
lse_det <- function(est, se_rr, se_or) {
  src <- ifelse(ok_se(se_rr), "rerun", ifelse(ok_se(se_or), "stored", "cap"))
  se <- ifelse(src == "rerun", se_rr, ifelse(src == "stored", se_or, NA))
  x <- pmin(pmax(est, 1e-6), 1 - 1e-6)
  l <- se / (x * (1 - x))
  capped <- src != "cap" & l > CAP
  l[src == "cap" | l > CAP] <- CAP
  list(l = l, src = ifelse(capped, paste0(src, "_capped"), src))
}
fillmed <- function(L, key) {
  use <- L$src %in% c("rerun", "stored", "rerun_capped", "stored_capped")
  med <- tapply(L$l[use], key[use], median)
  m <- med[key]
  f <- L$src == "cap" & !is.na(m)
  L$l[f] <- m[f]
  L$src[f] <- "species_median"
  L
}
LP <- lse_det(rows$psi, rows$psi_se_rr, rows$psi_se_orig)
LQ <- lse_det(rows$p, rows$p_se_rr, rows$p_se_orig)
key_det <- paste(rows$region, rows$species)
LP <- fillmed(LP, key_det); LQ <- fillmed(LQ, key_det)
rows$lse_psi <- LP$l; rows$lse_p <- LQ$l
lpsi_det <- qlogis(pmin(pmax(rows$psi, 1e-6), 1 - 1e-6))
lp_det <- qlogis(pmin(pmax(rows$p, 1e-6), 1 - 1e-6))
rows$s_idx <- match(rows$sp_key, spk)

# all-site psi: centre = rerun psi; SE = rerun if usable else cap/species median
# (non-detection sites have no stored original SE)
lse_all <- function(est, se_rr) {
  src <- ifelse(ok_se(se_rr), "rerun", "cap")
  se <- ifelse(src == "rerun", se_rr, NA)
  x <- pmin(pmax(est, 1e-6), 1 - 1e-6)
  l <- se / (x * (1 - x))
  capped <- src != "cap" & is.finite(l) & l > CAP
  l[src == "cap" | !is.finite(l) | l > CAP] <- CAP
  list(l = l, src = ifelse(capped, "rerun_capped", src))
}
LA <- lse_all(allpsi_g$psi, allpsi_g$psi_se)
LA <- fillmed(LA, paste(allpsi_g$region, allpsi_g$species))
allpsi_g$lse_psi <- LA$l
lpsi_all <- qlogis(pmin(pmax(allpsi_g$psi, 1e-6), 1 - 1e-6))
allpsi_g$s_idx <- match(allpsi_g$sp_key, spk)
# groups of allpsi_g in detection-group order 1..length(ug)
# rowsum with a group id that may skip unused groups: use g (1..length(ug))

stra_start <- cumsum(c(1, strata$n_sites))[seq_len(nrow(strata))]
TONNE <- 0.01

# rowsum helper that returns a length(ug) x nrep matrix in group order
rs_g <- function(val, g, nrep, ng) {
  # val: n x nrep; g: n
  out <- matrix(0, ng, nrep)
  tmp <- rowsum(val, g, reorder = TRUE)
  # rownames of tmp are group ids as character
  ix <- as.integer(rownames(tmp))
  out[ix, ] <- tmp
  out
}

totals <- function(Wdet, Wall, PSI_det = NULL, PM = NULL, PSI_all = NULL) {
  nrep <- ncol(Wdet)
  ng <- length(ug)
  if (is.null(PSI_det)) PSI_det <- matrix(rows$psi, nrow(Wdet), nrep)
  if (is.null(PSI_all)) PSI_all <- matrix(allpsi_g$psi, nrow(Wall), nrep)
  BP <- if (is.null(PM)) matrix(rowbp, nrow(Wdet), nrep) else { b <- rows$bd_g_m2 / PM; b[!is.finite(b)] <- 0; b }
  Sbd <- rowsum(Wdet * rows$bd_g_m2, rows$g, reorder = TRUE)
  Sw  <- rowsum(Wdet, rows$g, reorder = TRUE)
  Sbp <- rowsum(Wdet * BP, rows$g, reorder = TRUE)
  Sps <- rowsum(Wdet * PSI_det, rows$g, reorder = TRUE)
  # pad in case some groups are missing from this rows order (should not happen)
  if (nrow(Sbd) != ng) stop("detection rowsum size mismatch")
  k <- Sw
  k0 <- k == 0
  k[k0] <- 1
  TU <- gA * Sbd / gN
  TC <- gA * (Sps / k) * (Sbp / k)
  TO <- gA * (Sps / k) * (Sbd / k)
  # all-site psi means for the same groups
  SwA <- rs_g(Wall, allpsi_g$g, nrep, ng)
  SpsA <- rs_g(Wall * PSI_all, allpsi_g$g, nrep, ng)
  nA <- SwA
  nA[nA == 0] <- 1
  mean_psi_all <- SpsA / nA
  Ostar <- gA * mean_psi_all * (Sbd / k)
  if (any(k0)) {
    n1 <- as.vector(rowsum(rep(1, nrow(rows)), rows$g, reorder = TRUE))
    F1ps <- rowsum(PSI_det, rows$g, reorder = TRUE) / n1
    F1bp <- rowsum(BP, rows$g, reorder = TRUE) / n1
    F1bd <- as.vector(rowsum(rows$bd_g_m2, rows$g, reorder = TRUE)) / n1
    TC[k0] <- (gA * F1ps * F1bp)[k0]
    TO[k0] <- (gA * F1ps * F1bd)[k0]
    # O* k0fill: mean psi over ALL original sites in the stratum (this replicate's draws) * mean b of original detections
    n1A <- rs_g(matrix(1, nrow(allpsi_g), nrep), allpsi_g$g, nrep, ng)
    n1A[n1A == 0] <- 1
    F1psA <- rs_g(PSI_all, allpsi_g$g, nrep, ng) / n1A
    Ostar[k0] <- (gA * F1psA * matrix(F1bd, ng, nrep))[k0]
  }
  f <- function(M) rowsum(M, gi$s, reorder = TRUE) * TONNE
  r <- list(TU = f(TU), TC = f(TC), TO = f(TO), Ostar = f(Ostar))
  r$TC[match(p0_species, spk), ] <- NA
  r
}

# point estimates
P <- totals(matrix(1, nrow(rows), 1), matrix(1, nrow(allpsi_g), 1))

# compare with official point estimates if present
off_path <- file.path(IN, "results_full_k0fill_psip", "point_estimates_R.csv")
if (file.exists(off_path)) {
  off <- read.csv(off_path, stringsAsFactors = FALSE)
  key <- paste(sinfo$region, sinfo$species)
  off$key <- paste(off$region, off$species)
  off <- off[match(key, off$key), ]
  dTU <- max(abs(P$TU[, 1] - off$TU_t), na.rm = TRUE)
  dTC <- max(abs(P$TC[, 1] - off$TC_t), na.rm = TRUE)
  dTO <- max(abs(P$TO[, 1] - off$TO_t), na.rm = TRUE)
  cat("max abs point-estimate difference vs official: TU", dTU, " TC", dTC, " TO", dTO, "\n")
}

# bootstrap
set.seed(SEED, kind = "L'Ecuyer-CMRG")
nch <- ceiling(B / CHUNK)
streams <- vector("list", nch)
s <- .Random.seed
for (i in seq_len(nch)) { streams[[i]] <- s; s <- nextRNGStream(s) }

one_chunk <- function(ci) {
  assign(".Random.seed", streams[[ci]], envir = .GlobalEnv)
  nb <- min(CHUNK, B - (ci - 1) * CHUNK)
  M <- matrix(0L, nrow(sites), nb)
  for (h in seq_len(nrow(strata))) {
    n <- strata$n_sites[h]
    ix <- stra_start[h]:(stra_start[h] + n - 1)
    M[ix, ] <- if (n == 1) 1L else rmultinom(nb, n, rep(1 / n, n))
  }
  ns <- length(spk)
  Zs <- matrix(rnorm(ns * nb), ns, nb)
  Zq <- matrix(rnorm(ns * nb), ns, nb)
  PSI_det <- plogis(lpsi_det + Zs[rows$s_idx, , drop = FALSE] * rows$lse_psi)
  PM <- plogis(lp_det + Zq[rows$s_idx, , drop = FALSE] * rows$lse_p)
  PM[rows$p <= 0, ] <- 0
  PSI_all <- plogis(lpsi_all + Zs[allpsi_g$s_idx, , drop = FALSE] * allpsi_g$lse_psi)
  totals(M[rows$sidx, , drop = FALSE], M[allpsi_g$sidx, , drop = FALSE], PSI_det, PM, PSI_all)
}

cat("O* bootstrap: k0fill, all-site psi; B =", B, " seed =", SEED, " cores =", NCORES, "\n")
res <- mclapply(seq_len(nch), one_chunk, mc.cores = NCORES, mc.set.seed = FALSE)
if (any(vapply(res, function(x) inherits(x, "try-error") || is.null(x), TRUE))) stop("a bootstrap chunk failed")
meas <- c("TU", "TC", "TO", "Ostar")
BT <- lapply(meas, function(m) do.call(cbind, lapply(res, `[[`, m)))
names(BT) <- meas
stopifnot(ncol(BT$TU) == B)

summ <- function(pt, bt) {
  q <- function(x, pr) if (anyNA(x)) NA_real_ else unname(quantile(x, pr))
  data.frame(
    point_t = pt, boot_mean_t = rowMeans(bt),
    boot_bias_pct = 100 * (rowMeans(bt) / pt - 1),
    boot_se_t = apply(bt, 1, sd),
    ci_lo_t = apply(bt, 1, q, 0.025), ci_hi_t = apply(bt, 1, q, 0.975),
    point_in_pct_CI = !is.na(pt) & !is.na(apply(bt, 1, q, 0.025)) & pt >= apply(bt, 1, q, 0.025) & pt <= apply(bt, 1, q, 0.975),
    pct_reps_zero = 100 * rowMeans(bt == 0)
  )
}
lab <- c(TU = "uncorrected", TC = "corrected_psi_p", TO = "occupancy_only_psi", Ostar = "occupancy_allsite_psi")
sp_out <- do.call(rbind, lapply(meas, function(m) {
  d <- cbind(sinfo[, c("region", "species", "taxon", "family", "species_level", "n_detection_sites",
                       "in_main_tables", "in_previous_reliable_set_297", "flagged", "mean_psi", "mean_p")],
             measure = m, summ(P[[m]][, 1], BT[[m]]))
  rownames(d) <- NULL
  d
}))
sp_out$measure <- unname(lab[sp_out$measure])
write.csv(sp_out, file.path(OUT, "bootstrap_species_region_SSB.csv"), row.names = FALSE)
# 2026-12-16 addition: save replicate-level species x region totals (for aggregate CIs of alternative sets)
rep_sp <- do.call(rbind, lapply(meas, function(m) data.frame(region = rep(sinfo$region, B), species = rep(sinfo$species, B),
  measure = unname(lab[m]), rep = rep(seq_len(B), each = nrow(sinfo)), total_t = as.vector(BT[[m]]))))
write.csv(rep_sp, gzfile(file.path(OUT, "replicates_species_region_totals.csv.gz")), row.names = FALSE)

# aggregates for the 212 screened set and (separately) the 297 set
fam5 <- c("Acanthuridae", "Scaridae", "Carangidae", "Lutjanidae", "Holocentridae")
regs <- c("MHI", "NWHI", "MARI", "PRIA", "SAMOA")
build_agg <- function(idx, tag) {
  defs <- list(); add <- function(level, family, region, ii) defs[[length(defs) + 1]] <<- list(level = level, family = family, region = region, idx = ii)
  for (f in fam5) for (r in regs) add("family_region", f, r, idx[sinfo$family[idx] == f & sinfo$region[idx] == r])
  for (f in fam5) add("family_pooled_all_regions", f, "ALL", idx[sinfo$family[idx] == f])
  for (f in fam5) add("family_pooled_excl_NWHI", f, "ALL_excl_NWHI", idx[sinfo$family[idx] == f & sinfo$region[idx] != "NWHI"])
  for (r in regs) add("region_five_families", "ALL_FIVE", r, idx[sinfo$region[idx] == r])
  add("all_five_families_all_regions", "ALL_FIVE", "ALL", idx)
  add("all_five_families_excl_NWHI", "ALL_FIVE", "ALL_excl_NWHI", idx[sinfo$region[idx] != "NWHI"])
  out <- list()
  for (d in defs) {
    if (length(d$idx) == 0) next
    for (m in meas) {
      pt <- sum(P[[m]][d$idx, 1], na.rm = FALSE)
      bt <- matrix(colSums(BT[[m]][d$idx, , drop = FALSE]), nrow = 1)
      s <- summ(pt, bt)
      s$level <- d$level; s$family <- d$family; s$region <- d$region
      s$measure <- unname(lab[m]); s$n_species_region <- length(d$idx); s$set <- tag
      out[[length(out) + 1]] <- s
    }
  }
  do.call(rbind, out)
}
ss212 <- which(sinfo$in_main_tables %in% TRUE)
ss297 <- which(sinfo$in_previous_reliable_set_297 %in% TRUE)
agg <- rbind(build_agg(ss212, "excluding_flagged_212"), build_agg(ss297, "including_flagged_297"))
write.csv(agg, file.path(OUT, "bootstrap_aggregate_SSB.csv"), row.names = FALSE)

# ratios vs uncorrected, from the same replicates, 212 set
ratio_out <- list()
for (dlevel in unique(agg$level)) {
  sub <- agg[agg$level == dlevel & agg$set == "excluding_flagged_212", ]
}
# species and aggregate ratios for 212
ratio_rows <- list()
# family pooled + totals from agg
for (i in seq_len(nrow(agg))) {
  # skip; do properly below
}
# Build ratios for 212 aggregates
agg212 <- agg[agg$set == "excluding_flagged_212", ]
# reconstruct from defs is easier: recompute ratio CIs
ratio_agg <- function(idx, level, family, region, tag) {
  if (length(idx) == 0) return(NULL)
  pu <- colSums(BT$TU[idx, , drop = FALSE])
  rows <- list()
  for (m in c("TO", "Ostar", "TC")) {
    pm <- colSums(BT[[m]][idx, , drop = FALSE])
    r <- pm / pu
    pt <- sum(P[[m]][idx, 1]) / sum(P$TU[idx, 1])
    q <- function(pr) unname(quantile(r, pr))
    rows[[length(rows) + 1]] <- data.frame(
      level = level, family = family, region = region, set = tag,
      measure = unname(lab[m]),
      n_species_region = length(idx),
      point_ratio = pt,
      boot_mean_ratio = mean(r),
      ci_lo = q(0.025), ci_hi = q(0.975)
    )
  }
  do.call(rbind, rows)
}
# reuse defs via agg unique keys
rat <- list()
keys <- unique(agg212[, c("level", "family", "region")])
for (i in seq_len(nrow(keys))) {
  lv <- keys$level[i]; fm <- keys$family[i]; rg <- keys$region[i]
  # recover idx
  if (lv == "family_region") idx <- ss212[sinfo$family[ss212] == fm & sinfo$region[ss212] == rg]
  else if (lv == "family_pooled_all_regions") idx <- ss212[sinfo$family[ss212] == fm]
  else if (lv == "family_pooled_excl_NWHI") idx <- ss212[sinfo$family[ss212] == fm & sinfo$region[ss212] != "NWHI"]
  else if (lv == "region_five_families") idx <- ss212[sinfo$region[ss212] == rg]
  else if (lv == "all_five_families_all_regions") idx <- ss212
  else if (lv == "all_five_families_excl_NWHI") idx <- ss212[sinfo$region[ss212] != "NWHI"]
  else next
  rat[[length(rat) + 1]] <- ratio_agg(idx, lv, fm, rg, "excluding_flagged_212")
}
write.csv(do.call(rbind, rat), file.path(OUT, "bootstrap_ratio_over_uncorrected_212.csv"), row.names = FALSE)

chk <- data.frame(region = sinfo$region, species = sinfo$species,
                  TU_t = P$TU[, 1], TC_t = P$TC[, 1], TO_t = P$TO[, 1], Ostar_t = P$Ostar[, 1],
                  in_main_tables = sinfo$in_main_tables)
write.csv(chk, file.path(OUT, "point_estimates_R.csv"), row.names = FALSE)

# 212 O* quality checks
o212 <- sp_out[sp_out$measure == "occupancy_allsite_psi" & sp_out$in_main_tables %in% TRUE, ]
cat("O* 212: n =", nrow(o212),
    " point inside CI", sum(o212$point_in_pct_CI, na.rm = TRUE), "/", nrow(o212),
    " median bias %", round(median(o212$boot_bias_pct, na.rm = TRUE), 2),
    " bias range", paste(round(range(o212$boot_bias_pct, na.rm = TRUE), 1), collapse = " to "),
    " max upper/point", round(max(o212$ci_hi_t / o212$point_t, na.rm = TRUE), 2), "\n")
a5 <- agg[agg$set == "excluding_flagged_212" & agg$level == "all_five_families_all_regions" & agg$measure == "occupancy_allsite_psi", ]
cat("O* five-family total: point", a5$point_t, " CI", a5$ci_lo_t, "-", a5$ci_hi_t,
    " in CI", a5$point_in_pct_CI, " bias %", a5$boot_bias_pct, "\n")

el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
writeLines(c(
  "O* bootstrap: site resampling with k0fill + all-site psi (rerun centre and SEs)",
  paste("B:", B), paste("seed:", SEED, "(L'Ecuyer-CMRG, chunk size", CHUNK, ")"),
  paste("cores:", NCORES), paste("logit-SE cap:", CAP),
  paste("detection rows:", nrow(rows), " all-site psi rows used:", nrow(allpsi_g)),
  paste("sites:", nrow(sites), " strata:", nrow(strata), " species x region:", nrow(sinfo)),
  paste("rows/sites dropped for missing sector:", n_na_rows, "/", n_na_sites),
  paste("allpsi rows dropped (no site match):", n_all_drop),
  paste("detection groups with all-site psi:", n_g_with_all, "of", length(ug)),
  paste("O* 212 point in CI:", sum(o212$point_in_pct_CI, na.rm = TRUE), "/", nrow(o212)),
  paste("runtime minutes:", round(el, 2)), paste("R:", R.version.string),
  paste("run at:", format(Sys.time(), tz = "America/Chicago", usetz = TRUE))
), file.path(OUT, "run_info.txt"))
cat("done in", round(el, 2), "min\n")
