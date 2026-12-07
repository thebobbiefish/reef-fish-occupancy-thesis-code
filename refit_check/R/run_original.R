## Driver that runs one of the author's ORIGINAL scripts unmodified, expression by expression.
## Usage: Rscript run_original.R <REGION> <script path> [max_species]
## Nothing in the author's script text is changed. Compatibility shims (all logged in CHANGES_LOG.md):
##  1. file.choose() returns the mapped input files in the order the script asks for them.
##  2. setwd("C:/Users/suare/Desktop/Occupation Modeling/...") is redirected to out/<REGION>/...
##  3. View(), install.packages(), help/? are no-ops (interactive-only calls).
##  4. read.csv() resolves file names case-insensitively (Windows behaviour the NWHI template relies on).
##  5. modAvg(): RPresence 2.12 signature was (aic.tab,param,index,conf,predict,newdata); the scripts pass
##     global_<REG> as an unnamed 6th argument (= unused newdata). RPresence 2.15.20 inserted 'parmgrp' as the
##     3rd argument, so the unnamed argument is dropped before calling RPresence::modAvg.
##  6. After each species' last write.table(), its 20 model objects are removed from memory (the
##     written CSV/TXT outputs are untouched). The original kept everything in RAM (2.26 GB .RData).
##  7. Errors in a single expression are logged and the run continues (the original was run line by line).
##  8. (NWHI/MHI) a read.csv(file.choose()) inside a species block returns that species folder's <CODE>_count.csv.
args <- commandArgs(TRUE); REG <- args[1]; SCRIPT <- args[2]; MAXSP <- if (length(args) >= 3) as.integer(args[3]) else Inf
ROOT <- "/workspace/thesis/rerun_original_2026-11-24"; IN <- "/workspace/thesis/gof/input"
.libPaths(c(file.path(ROOT, "Rlib"), .libPaths()))
suppressPackageStartupMessages({ library(RPresence); library(dplyr); library(data.table) })
OUT <- file.path(ROOT, Sys.getenv("OUTDIR", "out"), REG); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
LOG <- file(file.path(ROOT, "logs", paste0("run_", Sys.getenv("OUTDIR", "out"), "_", REG, ".log")), open = "a")
lg <- function(...) { cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n", file = LOG, sep = " "); flush(LOG) }
FC <- list(
  PRIA  = c(file.path(IN, "PRIA/PRIA_count.csv"), NA, NA, file.path(IN, "PRIA/pria_unit.csv"), file.path(IN, "PRIA/pria_surv.csv")),
  MARI  = c(file.path(ROOT, "inputs/marianas_0_1_with_header.csv"), NA, NA, file.path(IN, "MARI/mari_unit.csv"), file.path(IN, "MARI/mari_surv.csv")),
  SAMOA = c(file.path(IN, "SAMOA/SAMOA_Species_0_1.csv"), file.path(IN, "SAMOA/samoa_surv.csv"), file.path(IN, "SAMOA/samoa_unit.csv")),
  NWHI  = c(file.path(IN, "NWHI/nwhi_unit.csv"), file.path(IN, "NWHI/nwhi_surv.csv")),
  MHI   = c(file.path(IN, "MHI/MHI_Global.csv")))[[REG]]
.fc_i <- 0
file.choose <- function(...) { .fc_i <<- .fc_i + 1; f <- if (.fc_i <= length(FC)) FC[.fc_i] else NA
  if (is.na(f) && REG %in% c("NWHI", "MHI")) { cf <- list.files(getwd(), pattern = "_count\\.csv$", ignore.case = TRUE, full.names = TRUE)
    if (length(cf) == 1) f <- cf }   # 8. NWHI species blocks that used read.csv(file.choose()): the species folder's own count file
  lg("file.choose() call", .fc_i, "->", f); if (is.na(f)) stop("input for file.choose() call ", .fc_i, " not available on the box"); f }
setwd <- function(dir) { d <- sub("^C:/Users/suare/Desktop/Occupation Modeling", OUT, dir)
  if (identical(d, dir)) d <- file.path(OUT, "unmapped", basename(dir)); dir.create(d, recursive = TRUE, showWarnings = FALSE); base::setwd(d) }
View <- function(...) invisible(NULL); install.packages <- function(...) invisible(NULL)
`?` <- function(...) invisible(NULL); help <- function(...) invisible(NULL)
read.csv <- function(file, ...) { if (is.character(file) && !file.exists(file)) { c2 <- list.files(dirname(file), full.names = TRUE)
  m <- c2[tolower(basename(c2)) == tolower(basename(file))]; if (length(m)) file <- m[1] }; utils::read.csv(file, ...) }
modAvg <- function(aic.tab, param = "psi", index = 1:nrow(aic.tab$table), conf = 0.95, predict = FALSE, ...)
  RPresence::modAvg(aic.tab = aic.tab, param = param, index = index, conf = conf, predict = predict)
base::setwd(OUT)
ex <- parse(SCRIPT, keep.source = FALSE)
txt <- vapply(ex, function(e) paste(deparse(e, width.cutoff = 500L), collapse = " "), "")
## stop after the last per-species p write (end of model fitting); the later merge/biomass sections need
## inputs that are not on the box (site/weight files) and are reported separately.
last_fit <- max(grep("write.table\\(.*\\.p\\.ma", txt))
pao_idx <- grep("createPao\\(", txt)
if (is.finite(MAXSP) && MAXSP < length(pao_idx)) last_fit <- min(grep("write.table\\(.*\\.p\\.ma", txt)[grep("write.table\\(.*\\.p\\.ma", txt) > pao_idx[MAXSP]])
lg("START", REG, SCRIPT, "expressions:", length(ex), "running to", last_fit, "species blocks:", sum(pao_idx <= last_fit), "RPresence", as.character(packageVersion("RPresence")))
## 9. Optional second pass (env SECOND_PASS=1): remove() becomes a no-op and species blocks whose AIC table already
##    exists are skipped. Used for Samoa, whose script removes ~250 species objects early on but whose original AIC output
##    contains many of them (e.g. ACMA, ACLU, ANME, BODI), i.e. the author fitted them in a session without those remove() calls.
skip <- rep(FALSE, length(ex))
## 10. FAMILY_ONLY=1 (set 2026-11-24 20:45 CST on the author's instruction): only species blocks of the five manuscript families
##     (Acanthuridae, Scaridae, Holocentridae, Carangidae, Lutjanidae; species-level taxa in inputs/five_family_species_list.csv).
FAMSP <- toupper(utils::read.csv(file.path(ROOT, "inputs/five_family_species_list.csv"))$SPECIES[utils::read.csv(file.path(ROOT, "inputs/five_family_species_list.csv"))$REGION == REG])
if (Sys.getenv("SECOND_PASS") == "1" || Sys.getenv("FAMILY_ONLY") == "1") {
  assign("remove", function(...) invisible(NULL), envir = globalenv())
  bs <- grep('^setwd\\(".*_Species/', txt); be <- c(bs[-1] - 1, length(ex))
  for (k in seq_along(bs)) { b <- bs[k]:be[k]; af <- regmatches(txt[b], regexpr('[A-Za-z_]+_AICTable\\.csv', txt[b]))
    d <- sub("^C:/Users/suare/Desktop/Occupation Modeling", OUT, sub('^setwd\\("([^"]+)"\\).*', "\\1", txt[bs[k]]))
    if (length(af) && file.exists(sub("_AICTable\\.csv$", "_p.csv", file.path(d, af[1])))) skip[b] <- TRUE   # done = its last output (_p.csv) exists
    if (Sys.getenv("FAMILY_ONLY") == "1" && !(toupper(basename(d)) %in% FAMSP)) skip[b] <- TRUE }   # 10. five-family restriction
  lg("SECOND_PASS/FAMILY_ONLY: skipping", sum(skip), "expressions in", sum(skip[bs]), "blocks with existing AIC tables")
}
nerr <- 0; sp_t0 <- Sys.time(); nsp <- 0
memwait <- function() { repeat { m <- as.numeric(sub("\\D*(\\d+).*", "\\1", grep("MemAvailable", readLines("/proc/meminfo"), value = TRUE)))
  if (m > 1.5e6) break; lg("low memory (", round(m / 1e6, 2), "GB available), waiting 60 s"); Sys.sleep(60) } }
for (i in seq_len(last_fit)) {
  if (skip[i]) next
  if (i %in% pao_idx) memwait()
  r <- tryCatch(withCallingHandlers(eval(ex[[i]], envir = globalenv()), warning = function(w) invokeRestart("muffleWarning")),
    error = function(e) { nerr <<- nerr + 1; lg("ERROR expr", i, ":", substr(txt[i], 1, 160), "|", conditionMessage(e)); NULL })
  if (grepl("write.table\\(.*\\.p\\.ma", txt[i])) {
    nsp <- nsp + 1; code <- sub("^write.table\\(([^.]+)\\.p\\.ma.*", "\\1", txt[i])
    lg("species", nsp, code, "done in", round(as.numeric(difftime(Sys.time(), sp_t0, units = "secs")), 1), "s; errors so far", nerr)
    rm(list = intersect(ls(globalenv()), c(paste0("mod", 1:20, "_", code), paste0(code, "_models"), paste0(code, "_results"), code, paste0(code, "_count"), paste0(tolower(code), "_count"))), envir = globalenv())
    invisible(gc()); sp_t0 <- Sys.time() }
}
lg("END", REG, "species blocks completed:", nsp, "expression errors:", nerr)
