## Refit of the 20-model RPresence set in unmarked::occu for the five focal families (species-level taxa, all regions).
## Per species x region: fit 20 models, AIC table, Akaike-weight model averaging of site-level psi and p
## (unconditional SE, Burnham & Anderson), MB GOF (250 parboot reps) of the unmarked top model when it differs from the RPresence top model.
## Usage: Rscript fit5.R <cores> [max_tasks]. Restart-safe: tasks with an existing out/aic/<REG>_<SP>.csv are skipped.
suppressPackageStartupMessages({ library(unmarked); library(parallel); library(data.table) })
a <- commandArgs(TRUE); cores <- as.integer(a[1]); maxt <- if (length(a) >= 2) as.integer(a[2]) else Inf
B <- "/workspace/thesis"; I <- file.path(B, "gof/input"); O <- file.path(B, "refit5/out")
s5 <- fread(file.path(B, "results_5fam/tables/S5F_species_psi_p_by_region.csv"))
aic <- rbindlist(list(PRIA = fread(file.path(B, "drive/outputs/PRIA_MODEL_MERGE.csv")), MARI = fread(file.path(B, "drive/outputs/MARIANA_MODEL_MERGE.csv")),
  SAMOA = fread(file.path(B, "drive/outputs/SAMOA_MODEL_MERGE.csv")), MHI = fread(file.path(B, "drive/outputs/MHI_MODELS_MERGED.csv")), NWHI = fread(file.path(B, "drive/outputs/NWHI_MODEL_MERGE.csv"))), idcol = "REGION", fill = TRUE)
aic[, SPECIES := toupper(trimws(SPECIES))]
rptop <- aic[order(REGION, SPECIES, AIC)][, .SD[1], by = .(REGION, SPECIES)][, .(REGION, SPECIES, rp_top_model = Model)]
rd <- function(f, txt = FALSE) { d <- if (txt) fread(f, header = FALSE) else fread(f); d <- d[, 1:4]; setnames(d, c("SP", "SITE", "D1", "D2")); d[, SP := toupper(SP)]; d }
load_region <- function(r) {
  if (r == "PRIA")  { y <- rd(file.path(I, "PRIA/PRIA_count.csv")); u <- fread(file.path(I, "PRIA/pria_unit.csv")); s <- fread(file.path(I, "PRIA/pria_surv.csv")) }
  if (r == "MARI")  { y <- rd(file.path(I, "MARI/marianas_0_1.txt"), TRUE); u <- fread(file.path(I, "MARI/mari_unit.csv")); s <- fread(file.path(I, "MARI/mari_surv.csv")) }
  if (r == "SAMOA") { y <- rd(file.path(I, "SAMOA/SAMOA_Species_0_1.csv")); u <- fread(file.path(I, "SAMOA/samoa_unit.csv")); s <- fread(file.path(I, "SAMOA/samoa_surv.csv")) }
  if (r == "NWHI")  { y <- rd(file.path(I, "NWHI/NWHI_count.csv")); u <- fread(file.path(I, "NWHI/nwhi_unit.csv")); s <- fread(file.path(I, "NWHI/nwhi_surv.csv")) }
  if (r == "MHI")   { y <- rd(file.path(I, "MHI/MHI_NR_MOD_COUNT.csv")); g <- fread(file.path(I, "MHI/MHI_Global.csv")); u <- g; s <- g[, 1] }
  site <- as.character(as.data.frame(u)[, 1])
  cov <- cbind(as.data.frame(u)[, -1, drop = FALSE], as.data.frame(s)[, -1, drop = FALSE])
  cov <- cov[, !duplicated(names(cov))]; cov$Hab <- factor(cov$Hab)
  for (v in names(cov)) if (is.numeric(cov[[v]])) { sdv <- sd(cov[[v]], na.rm = TRUE); if (is.finite(sdv) && sdv > 0) cov[[v]] <- (cov[[v]] - mean(cov[[v]], na.rm = TRUE)) / sdv }  # linear rescale: same likelihood maximum, easier optimisation
  list(y = y, cov = cov, n = nrow(u), site = site)
}
D1 <- c("D1_HC","D1_MA","D1_CCA","D1_SAND","D1_OTHER","D2_HC","D2_MA","D2_CCA","D2_SAND","D2_OTHER"); EX <- c("D1_exp","D2_exp"); SB <- c("HC","MA","CCA","SAND","OTHER")
CANON <- list(`1`=list(c(),c()),`2`=list("Lat",c()),`3`=list("Long",c()),`4`=list(c("Lat","Long"),c()),`5`=list("Hab",c()),`6`=list(c("Hab","Depth"),c()),
 `7`=list(c("Lat","Long","Hab","Depth"),c()),`8`=list(c(),SB),`9`=list(c(),EX),`10`=list(c(),D1),`11`=list(c(),c(D1,EX)),`12`=list(c(),"Effort"),`13`=list(c(),c(D1,EX,"Effort")),
 `14`=list(c("Lat","Long","Hab"),c(D1,"Effort")),`15`=list(c("Lat","Long","Depth"),c(EX,"Effort")),`16`=list(c("Lat","Long","Hab","Depth"),c(D1,EX)),`17`=list(c("Lat","Long","Hab","Depth"),"Effort"),
 `18`=list(c("Lat","Long","Hab"),c(D1,EX,"Effort")),`19`=list(c("Hab","Depth"),D1),`20`=list(c("Lat","Long","Hab","Depth"),c(D1,EX,"Effort",SB)))
fstr <- function(x) if (length(x) == 0) "1" else paste(x, collapse = "+")
FORM <- lapply(CANON, function(m) as.formula(paste("~", fstr(m[[2]]), "~", fstr(m[[1]]))))
mname <- function(k) paste0("psi(", paste(CANON[[k]][[1]], collapse = " P "), ")p(", paste(CANON[[k]][[2]], collapse = " P "), ")")
mb_chisq <- function(fm) { y <- getY(fm@data); p <- getP(fm); psi <- fitted(fm)[, 1] / p[, 1]; h <- paste0(y[, 1], y[, 2]); hs <- c("00","01","10","11")
  ex <- sapply(hs, function(k) { a1 <- as.integer(substr(k,1,1)); b1 <- as.integer(substr(k,2,2)); pr <- psi*(p[,1]^a1*(1-p[,1])^(1-a1))*(p[,2]^b1*(1-p[,2])^(1-b1)); if (k=="00") pr <- pr+(1-psi); sum(pr) })
  ob <- sapply(hs, function(k) sum(h == k)); c(chisq = sum((ob - ex)^2 / ex)) }
fit1 <- function(frm, umf) {
  f <- tryCatch(occu(frm, umf, se = TRUE, control = list(maxit = 1000)), error = function(e) NULL)
  if (is.null(f)) f <- tryCatch(occu(frm, umf, se = FALSE, control = list(maxit = 1000)), error = function(e) NULL)
  if (!is.null(f) && f@opt$convergence != 0) { g <- tryCatch(occu(frm, umf, se = TRUE, starts = coef(f), method = "Nelder-Mead", control = list(maxit = 5000)), error = function(e) NULL)
    if (!is.null(g) && g@negLogLike < f@negLogLike) f <- g }
  f }
tasks <- merge(s5[, .(REGION, FAMILY, SPECIES = toupper(SPECIES), TAXON, n_sites)], rptop, by = c("REGION","SPECIES"), all.x = TRUE)[order(-n_sites)]
if (is.finite(maxt)) tasks <- tasks[seq_len(min(.N, maxt))]
cat(format(Sys.time()), "tasks:", nrow(tasks), "\n")
REG <- list(); for (r in unique(tasks$REGION)) REG[[r]] <- load_region(r)
run1 <- function(i) {
  t <- tasks[i]; tag <- paste0(t$REGION, "_", t$SPECIES); fa <- file.path(O, "aic", paste0(tag, ".csv")); if (file.exists(fa)) return(NULL)
  t0 <- Sys.time(); R <- REG[[t$REGION]]; yy <- R$y[SP == t$SPECIES]
  if (nrow(yy) != R$n) { fwrite(data.table(REGION=t$REGION, SPECIES=t$SPECIES, status=paste("history rows", nrow(yy))), fa); return(NULL) }
  Y <- (as.matrix(yy[, .(D1, D2)]) > 0) * 1L; umf <- unmarkedFrameOccu(y = Y, siteCovs = R$cov); det <- which(rowSums(Y) > 0)
  fits <- lapply(seq_along(FORM), function(k) fit1(FORM[[k]], umf))
  tab <- rbindlist(lapply(seq_along(fits), function(k) { f <- fits[[k]]
    if (is.null(f)) return(data.table(MODEL = k, Model = mname(k), nll = NA_real_, npar = NA_integer_, conv = NA_integer_, se_ok = FALSE))
    se_ok <- tryCatch({ v <- SE(f); all(is.finite(v)) && all(v < 50) }, error = function(e) FALSE)
    data.table(MODEL = k, Model = mname(k), nll = f@negLogLike, npar = length(coef(f)), conv = f@opt$convergence, se_ok = se_ok) }))
  tab[, AIC := 2 * nll + 2 * npar][, dAIC := AIC - min(AIC, na.rm = TRUE)][, w := exp(-dAIC / 2)][, w := w / sum(w, na.rm = TRUE)]
  ## site-level predictions for detected sites (plus all-site mean psi)
  P <- lapply(seq_along(fits), function(k) { f <- fits[[k]]; if (is.null(f) || is.na(tab$w[k]) || tab$w[k] < 1e-6) return(NULL)
    ps <- tryCatch(predict(f, type = "state", newdata = R$cov[det, , drop = FALSE]), error = function(e) NULL)
    pd <- tryCatch(predict(f, type = "det", newdata = R$cov[det, , drop = FALSE]), error = function(e) NULL)
    if (is.null(ps) || is.null(pd)) return(NULL)
    psall <- tryCatch(mean(predict(f, type = "state", newdata = R$cov)$Predicted), error = function(e) NA_real_)
    list(k = k, psi = ps$Predicted, psi_se = ps$SE, p = pd$Predicted, p_se = pd$SE, psall = psall) })
  P <- Filter(Negate(is.null), P); ks <- sapply(P, `[[`, "k"); ww <- tab$w[ks]; ww <- ww / sum(ww)
  ma <- function(nm, se) { E <- sapply(P, `[[`, nm); if (is.null(dim(E))) E <- matrix(E, nrow = 1); est <- as.vector(E %*% ww)
    S <- sapply(P, `[[`, se); if (is.null(dim(S))) S <- matrix(S, nrow = 1); S[!is.finite(S)] <- NA
    use <- as.vector(sqrt(S^2 + (E - est)^2) %*% ww); list(est = est, se = use) }
  if (length(P)) { mp <- ma("psi", "psi_se"); md <- ma("p", "p_se")
    fwrite(data.table(REGION = t$REGION, SPECIES = t$SPECIES, SITE = R$site[det], psi = mp$est, psi_se = mp$se, p = md$est, p_se = md$se), file.path(O, "sites", paste0(tag, ".csv")))
    psall <- sum(sapply(P, `[[`, "psall") * ww) } else psall <- NA_real_
  top <- tab[which.min(AIC)]
  ## GOF on unmarked top model when it differs from the RPresence top model (otherwise the existing GOF already tested this model)
  same <- !is.na(t$rp_top_model) && gsub(" ", "", top$Model) == gsub(" ", "", t$rp_top_model)
  g <- data.table(REGION = t$REGION, SPECIES = t$SPECIES, um_top = top$Model, rp_top = t$rp_top_model, same_top = same, n_det = length(det))
  if (!same && length(det) >= 5) { fm <- fits[[top$MODEL]]
    pb <- tryCatch(parboot(fm, statistic = mb_chisq, nsim = 250, parallel = FALSE), error = function(e) e)
    if (inherits(pb, "error")) g[, status := paste("parboot error:", conditionMessage(pb))] else { ts <- pb@t.star[, 1]; ts <- ts[is.finite(ts)]
      g[, `:=`(chisq_obs = pb@t0[1], nsim_ok = length(ts), p_value = mean(ts >= pb@t0[1]), c_hat = pb@t0[1] / mean(ts), status = "gof done")] }
  } else g[, status := if (same) "same top model as RPresence (existing GOF applies)" else "too sparse for GOF (<5 detection sites)"]
  fwrite(g, file.path(O, "gof", paste0(tag, ".csv")))
  tab[, `:=`(REGION = t$REGION, SPECIES = t$SPECIES, FAMILY = t$FAMILY, n_det = length(det), psi_allsites_ma = psall, secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))]
  fwrite(tab, fa); NULL
}
invisible(mclapply(seq_len(nrow(tasks)), function(i) tryCatch(run1(i), error = function(e) cat("ERR", i, conditionMessage(e), "\n")), mc.cores = cores, mc.preschedule = FALSE))
cat(format(Sys.time()), "done\n")
