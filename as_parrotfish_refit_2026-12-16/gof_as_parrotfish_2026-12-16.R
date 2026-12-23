## COPY of /workspace/thesis/gof/R/gof_run.R (2026-12-16) for the three American Samoa parrotfishes SCRU, SCSC, SCSI.
## Only changes: output folder -> this refit folder; task list restricted to the three species. Everything else unchanged.
## MacKenzie-Bailey parametric-bootstrap GOF for the top AIC model of each focal species x region.
## Usage: Rscript gof_run.R <mode: refit|gof> <nsim> <cores> [max_tasks] [tag]
suppressPackageStartupMessages({ library(unmarked); library(parallel); library(data.table) })
`%||%` <- function(a, b) if (is.null(a)) b else a
a <- commandArgs(TRUE); mode <- a[1]; nsim <- as.integer(a[2]); cores <- as.integer(a[3])
maxt <- if (length(a) >= 4) as.integer(a[4]) else Inf; tag <- if (length(a) >= 5) a[5] else mode
B <- "/workspace/thesis"; I <- file.path(B, "gof/input"); OUT <- file.path(B, "as_parrotfish_refit_2026-12-16/gof", tag)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
MIN_DET <- 5   # GOF only attempted when the species was detected at >= 5 sites
s1 <- fread(file.path(B, "results_build/S1_species_psi_p_by_region.csv"))[focal == TRUE]
REGF <- Sys.getenv("REGIONS", "MHI,MARI,PRIA,SAMOA"); s1 <- s1[REGION %in% strsplit(REGF, ",")[[1]]]
aic <- rbindlist(list(
  PRIA = fread(file.path(B, "drive/outputs/PRIA_MODEL_MERGE.csv")), MARI = fread(file.path(B, "drive/outputs/MARIANA_MODEL_MERGE.csv")),
  SAMOA = fread(file.path(B, "drive/outputs/SAMOA_MODEL_MERGE.csv")), MHI = fread(file.path(B, "drive/outputs/MHI_MODELS_MERGED.csv")), NWHI = fread(file.path(B, "drive/outputs/NWHI_MODEL_MERGE.csv"))), idcol = "REGION")
aic[, SPECIES := toupper(SPECIES)]
top <- aic[order(REGION, SPECIES, AIC)][, .SD[1], by = .(REGION, SPECIES)]
rd <- function(f, txt = FALSE) { d <- if (txt) fread(f, header = FALSE) else fread(f); d <- d[, 1:4]; setnames(d, c("SP", "SITE", "D1", "D2")); d[, SP := toupper(SP)]; d }
load_region <- function(r) {
  if (r == "PRIA")  { y <- rd(file.path(I, "PRIA/PRIA_count.csv")); u <- fread(file.path(I, "PRIA/pria_unit.csv")); s <- fread(file.path(I, "PRIA/pria_surv.csv")) }
  if (r == "MARI")  { y <- rd(file.path(I, "MARI/marianas_0_1.txt"), TRUE); u <- fread(file.path(I, "MARI/mari_unit.csv")); s <- fread(file.path(I, "MARI/mari_surv.csv")) }
  if (r == "SAMOA") { y <- rd(file.path(I, "SAMOA/SAMOA_Species_0_1.csv")); u <- fread(file.path(I, "SAMOA/samoa_unit.csv")); s <- fread(file.path(I, "SAMOA/samoa_surv.csv")) }
  if (r == "NWHI")  { y <- rd(file.path(I, "NWHI/NWHI_count.csv")); u <- fread(file.path(I, "NWHI/nwhi_unit.csv")); s <- fread(file.path(I, "NWHI/nwhi_surv.csv")) }
  if (r == "MHI")   { y <- rd(file.path(I, "MHI/MHI_NR_MOD_COUNT.csv")); g <- fread(file.path(I, "MHI/MHI_Global.csv")); u <- g; s <- g[, 1] }
  cov <- cbind(as.data.frame(u)[, -1, drop = FALSE], as.data.frame(s)[, -1, drop = FALSE])   # row order, as RPresence createPao used
  cov <- cov[, !duplicated(names(cov))]; cov$Hab <- factor(cov$Hab)
  list(y = y, cov = cov, n = nrow(u))
}
parse_model <- function(m) {   # "psi(Lat P Long)p(Effort)" -> ~Effort ~Lat+Long
  ps <- sub("^psi\\((.*?)\\)p\\(.*$", "\\1", m); pp <- sub("^psi\\(.*?\\)p\\((.*)\\)$", "\\1", m)
  f <- function(x) if (nchar(trimws(x)) == 0) "1" else gsub(" P ", "+", x)
  as.formula(paste("~", f(pp), "~", f(ps)))
}
mb_chisq <- function(fm) {     # MacKenzie & Bailey (2004) chi-square over the 4 two-survey detection histories
  y <- getY(fm@data); p <- getP(fm); psi <- fitted(fm)[, 1] / p[, 1]   # fitted = psi*p; avoids needing vcov
  h <- paste0(y[, 1], y[, 2]); hs <- c("00", "01", "10", "11")
  ex <- sapply(hs, function(k) { a1 <- as.integer(substr(k, 1, 1)); b1 <- as.integer(substr(k, 2, 2))
    pr <- psi * (p[, 1]^a1 * (1 - p[, 1])^(1 - a1)) * (p[, 2]^b1 * (1 - p[, 2])^(1 - b1)); if (k == "00") pr <- pr + (1 - psi); sum(pr) })
  ob <- sapply(hs, function(k) sum(h == k)); c(chisq = sum((ob - ex)^2 / ex))
}
tasks <- merge(s1[, .(REGION, FAMILY, SPECIES = toupper(SPECIES), TAXON, n_sites, psi_rp = psi, p_rp = p, top_model, top_warnVC)], top, by = c("REGION", "SPECIES"))
tasks <- tasks[order(-n_sites)]
tasks <- tasks[REGION == "SAMOA" & SPECIES %in% c("SCRU", "SCSC", "SCSI")]   # 2026-12-16 restriction
if (is.finite(maxt)) { set.seed(1); tasks <- tasks[, .SD[seq_len(min(.N, ceiling(maxt / 4)))], by = REGION] }
cat(format(Sys.time()), "tasks:", nrow(tasks), "mode", mode, "nsim", nsim, "\n")
REG <- list(); for (r in unique(tasks$REGION)) REG[[r]] <- load_region(r)
run1 <- function(i) {
  t <- tasks[i]; fo <- file.path(OUT, paste0(t$REGION, "_", t$SPECIES, ".csv")); if (file.exists(fo)) return(NULL)
  R <- REG[[t$REGION]]; yy <- R$y[SP == t$SPECIES]
  if (nrow(yy) != R$n) { fwrite(data.table(REGION = t$REGION, SPECIES = t$SPECIES, status = paste("history rows", nrow(yy))), fo); return(NULL) }
  Y <- (as.matrix(yy[, .(D1, D2)]) > 0) * 1L
  umf <- unmarkedFrameOccu(y = Y, siteCovs = R$cov)
  frm <- parse_model(t$Model); t0 <- Sys.time()
  ## multi-start: BFGS from 0, then Nelder-Mead/BFGS polish and 3 jittered starts; keep the lowest -logL
  fits <- list(tryCatch(occu(frm, umf, se = FALSE), error = function(e) NULL))
  set.seed(42); for (k in 1:3) { st <- rnorm(length(coef(fits[[1]] %||% occu(frm, umf, se = FALSE, control = list(maxit = 1)))), 0, 1)
    fits[[length(fits) + 1]] <- tryCatch(occu(frm, umf, se = FALSE, starts = st, control = list(maxit = 2000)), error = function(e) NULL) }
  fits <- Filter(Negate(is.null), fits)
  if (!length(fits)) fm <- NULL else {
    best <- fits[[which.min(sapply(fits, function(f) f@negLogLike))]]
    fm <- tryCatch(occu(frm, umf, se = TRUE, starts = coef(best), control = list(maxit = 2000)), error = function(e) NULL)
    if (is.null(fm) || fm@negLogLike > best@negLogLike + 1e-6) fm <- best }
  ndet <- sum(rowSums(Y) > 0)
  row <- data.table(REGION = t$REGION, FAMILY = t$FAMILY, SPECIES = t$SPECIES, TAXON = t$TAXON, n_sites_det = ndet,
    n_hist_11 = sum(rowSums(Y) == 2), n_hist_10_01 = sum(rowSums(Y) == 1), n_total = R$n, model_num = t$MODEL_NUMBER, model = t$Model,
    npar_rp = t$npar, neg2ll_rp = t$neg2ll, warnVC_rp = t$warn.VC, psi_rp_ma = t$psi_rp, p_rp_ma = t$p_rp)
  if (is.null(fm)) { row[, status := "fit failed"]; fwrite(row, fo); return(NULL) }
  se_ok <- tryCatch({ v <- SE(fm); !any(is.na(v)) && all(v < 50) }, error = function(e) FALSE)
  pp <- getP(fm)
  row[, `:=`(npar_um = length(coef(fm)), neg2ll_um = 2 * fm@negLogLike, psi_um = mean(fitted(fm)[, 1] / pp[, 1]),
             p_um = mean(getP(fm)), se_ok_um = se_ok, status = "fitted")]
  if (mode == "gof" && ndet >= MIN_DET) {
    pb <- tryCatch(parboot(fm, statistic = mb_chisq, nsim = nsim, parallel = FALSE), error = function(e) e)
    if (inherits(pb, "error")) row[, status := paste("parboot error:", conditionMessage(pb))] else {
      ts <- pb@t.star[, 1]; ts <- ts[is.finite(ts)]
      row[, `:=`(chisq_obs = pb@t0[1], chisq_sim_mean = mean(ts), chisq_sim_median = median(ts), nsim_ok = length(ts),
                 p_value = mean(ts >= pb@t0[1]), c_hat = pb@t0[1] / mean(ts), status = "gof done")]
    }
  } else if (mode == "gof") row[, status := "too sparse for GOF (<5 detection sites)"]
  row[, secs := as.numeric(difftime(Sys.time(), t0, units = "secs"))]
  fwrite(row, fo); NULL
}
invisible(mclapply(seq_len(nrow(tasks)), function(i) tryCatch(run1(i), error = function(e) cat("ERR", i, conditionMessage(e), "\n")),
  mc.cores = cores, mc.preschedule = FALSE))
res <- rbindlist(lapply(list.files(OUT, full.names = TRUE), fread), fill = TRUE)
fwrite(res, file.path(OUT, paste0("gof_", tag, "_combined.csv")))
cat(format(Sys.time()), "done", nrow(res), "\n")
