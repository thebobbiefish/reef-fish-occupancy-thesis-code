## Refit of three American Samoa parrotfishes with no fitting block in the archived Samoa script:
##   SCRU (Scarus rubroviolaceus), SCSC (Scarus schlegeli), SCSI (Scarus spinus).
## Validation species fitted the same way (their fitting blocks exist in the archived script): SCSP, SCFO, SCFR.
## 2026-12-16 (America/Chicago). Built for B. J. Suarez, CJFAS manuscript (Paper 1), Tim comment C514.
##
## Method: identical to the author's Samoa_Code_Run.txt species blocks (scripts_original copy, SHA-256 9f19eb5b...):
##   read SAMOA_Species_0_1.csv -> split by Species, add rowID -> select(-1,-5) -> data.frame(row.names = 1)
##   -> createPao(unitcov = samoa_unit, survcov = samoa_surv) -> the same 20 occMod models (type = "so")
##   -> createAicTable -> modAvg(param = "psi"/"p", index = all models, conf = 0.95, predict = F).
## The 20 model formulas and the block structure were copied from the SCSP block (lines 20560-20612 of the script).
## RPresence 2.15.20 from /workspace/thesis/rerun_original_2026-11-24/Rlib (same as the Nov 2026 reproducibility rerun).
## modAvg shim: the script passes global_SAMOA as an unnamed 6th argument; dropped, as in rerun_original_2026-11-24.
## Outputs are written only into this folder, never over existing files.

ROOT <- "/workspace/thesis/as_parrotfish_refit_2026-12-16"
IN   <- "/workspace/thesis/gof/input/SAMOA"
.libPaths(c("/workspace/thesis/rerun_original_2026-11-24/Rlib", .libPaths()))
suppressPackageStartupMessages({ library(RPresence); library(dplyr); library(data.table) })
lg <- function(...) { cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n"); flush(stdout()) }
lg("RPresence", as.character(packageVersion("RPresence")), R.version.string)

modAvg <- function(aic.tab, param = "psi", index = 1:nrow(aic.tab$table), conf = 0.95, predict = FALSE, ...)
  RPresence::modAvg(aic.tab = aic.tab, param = param, index = index, conf = conf, predict = predict)

MODELS <- c(
  "psi~1,p~1",
  "psi~Lat,p~1",
  "psi~Long,p~1",
  "psi~Lat+Long,p~1",
  "psi~Hab,p~1",
  "psi~Hab+Depth,p~1",
  "psi~Lat+Long+Hab+Depth,p~1",
  "psi~1,p~HC+MA+CCA+SAND+OTHER",
  "psi~1,p~D1_exp+D2_exp",
  "psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER",
  "psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp",
  "psi~1,p~Effort",
  "psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort",
  "psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort",
  "psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort",
  "psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp",
  "psi~Lat+Long+Hab+Depth,p~Effort",
  "psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort",
  "psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER",
  "psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER")

## Check that MODELS matches every model line of the archived script's SCSP block (text comparison).
src <- readLines("/workspace/thesis/rerun_original_2026-11-24/scripts_original/Samoa_Code_Run.txt")
chk <- grep("^mod[0-9]+_SCSP<-occMod", src, value = TRUE)
stopifnot(length(chk) == 20)
for (k in 1:20) {
  ps <- chk[k]; ps <- sub("^mod[0-9]+_SCSP<-occMod\\(model=list\\(", "", ps); ps <- sub("\\),data=SCSP.*$", "", ps)
  if (!identical(gsub(" ", "", ps), MODELS[k])) stop("model ", k, " differs from archived script: ", ps)
}
lg("20 model formulas verified against archived SCSP block")

## ---- inputs, exactly as the archived script
samoa_zero <- read.csv(file.path(IN, "SAMOA_Species_0_1.csv"))
chunksize <- 903
Samoa_Species <- split(setDT(samoa_zero)[, rowID := (.I - 1) %/% chunksize][], by = "Species")
names(Samoa_Species) <- paste0(names(Samoa_Species))
list2env(Samoa_Species, envir = globalenv())
samoa_surv <- read.csv(file.path(IN, "samoa_surv.csv"))
samoa_unit <- read.csv(file.path(IN, "samoa_unit.csv"))

SP <- commandArgs(TRUE); if (!length(SP)) SP <- c("SCRU", "SCSC", "SCSI", "SCSP", "SCFO", "SCFR")
for (code in SP) {
  od <- file.path(ROOT, "out", code); dir.create(od, recursive = TRUE, showWarnings = FALSE)
  if (file.exists(file.path(od, paste0("SAMOA_", code, "_p.csv")))) { lg(code, "already done, skipped"); next }
  t0 <- Sys.time()
  x <- get(code, envir = globalenv())
  x <- select(x, -1, -5)
  write.csv(x, file.path(od, paste0(code, "_count.csv")), row.names = FALSE)
  x <- data.frame(x, row.names = 1)
  pao <- createPao(data = x, unitcov = samoa_unit, survcov = samoa_surv)
  mods <- vector("list", 20); warns <- character(0)
  for (k in 1:20) {
    ps <- strsplit(MODELS[k], ",", fixed = TRUE)[[1]]
    fm <- list(as.formula(sub("^psi", "psi", ps[1])), as.formula(ps[2]))
    mods[[k]] <- withCallingHandlers(occMod(model = fm, data = pao, type = "so"),
      warning = function(w) { warns <<- c(warns, paste0("mod", k, ": ", conditionMessage(w))); invokeRestart("muffleWarning") })
  }
  names(mods) <- paste0("mod", 1:20)
  res <- createAicTable(mods)
  capture.output(res, file = file.path(od, paste0("SAMOA_", code, ".txt")))
  write.table(res[["table"]], file = file.path(od, paste0("SAMOA_", code, "_AICTable.csv")), sep = ",")
  psi.ma <- modAvg(aic.tab = res, param = "psi", index = 1:nrow(res$table), conf = 0.95, predict = F)
  p.ma   <- modAvg(aic.tab = res, param = "p",   index = 1:nrow(res$table), conf = 0.95, predict = F)
  write.table(psi.ma, file = file.path(od, paste0("SAMOA_", code, "_psi.csv")), sep = ",")
  write.table(p.ma,   file = file.path(od, paste0("SAMOA_", code, "_p.csv")),   sep = ",")
  saveRDS(list(models = mods, aic = res, psi = psi.ma, p = p.ma, warns = warns), file.path(od, paste0("SAMOA_", code, "_fit.rds")))
  if (length(warns)) writeLines(warns, file.path(od, paste0("SAMOA_", code, "_warnings.txt")))
  lg(code, "done in", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "s; top:", rownames(res$table)[1], res$table$Model[1],
     "AIC", res$table$AIC[1], "; warnings:", length(warns))
  rm(mods, res, pao); invisible(gc())
}
lg("ALL DONE")
