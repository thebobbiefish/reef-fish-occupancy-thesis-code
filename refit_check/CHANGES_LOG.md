# Rerun of the original thesis occupancy analysis: change log (started 2026-11-24, CST)

Nothing outside this folder was changed. The author's scripts were copied unmodified into `scripts_original/`
(SHA-256 in `scripts_original/SHA256SUMS.txt`) and run from there.

## Software
- R 4.5.3 (micromamba env rsim). RPresence **2.15.20** installed from the USGS repository into `Rlib/` (this folder only).
  The thesis says "R-Presence v13.17"; the 2020-21 run used the Windows RPresence.zip of that time (2.12/2.13 era).
- dplyr and data.table were attached before running, as in the author's interactive session (PRIA_CODE.R and MARIANA.R call
  `select()` without `library(dplyr)`).

## How the scripts were run
`R/run_original.R` parses each script and evaluates it expression by expression (the scripts were written to be run
line by line in RStudio). It stops after the last per-species `write.table(<sp>.p.ma, ...)`, i.e. at the end of model
fitting. The later merge/biomass sections were not run (inputs not on the box; biomass math was done in Excel).

Shims (no script text changed):
1. `file.choose()` returns mapped input files in the order the script asks (see table below); calls with no file available
   raise an error that is logged and skipped (only the diver-experience / lat-long standardisation helpers, whose outputs
   are not used later in the scripts).
2. `setwd("C:/Users/suare/Desktop/Occupation Modeling/...")` -> `out/<REGION>/...`.
3. `View()`, `install.packages()`, `?`/`help()` are no-ops.
4. `read.csv()` matches file names case-insensitively (Windows behaviour; e.g. NWHI reads `abab_count.csv` for `ABAB_count.csv`).
5. `modAvg()`: the scripts pass `global_<region>` as an unnamed 6th argument. In RPresence 2.12 the 6th argument is
   `newdata` (unused when `predict=F`). RPresence 2.15.20 inserted `parmgrp` as the 3rd argument, so the unnamed argument
   would land on `parmgrp` and crash. The shim drops it. Version difference: 2.15.20 `modAvg(replaceNaN=TRUE)` sets a
   model's NaN SE to 0 before averaging; the 2020 version returned NA for the averaged SE/CI (see the original
   `PRIA_ABAB_psi.csv`), which the author's merge then turned into 0 (`x[is.na(x)] <- 0`).
6. After each species, its 20 fitted model objects are removed from memory (outputs already written).
7. Expression errors are logged in `logs/run_out_<REGION>.log` and the run continues.

## Inputs (file.choose order)
| Region | Script | Inputs |
|---|---|---|
| PRIA | PRIA_CODE.R | gof/input/PRIA/PRIA_count.csv; (diver file n/a); (lat-long file n/a); pria_unit.csv; pria_surv.csv |
| Marianas | MARIANA.R | inputs/marianas_0_1_with_header.csv (= gof/input/MARI/marianas_0_1.txt with a SPECIES,SITE,D_1,D_2 header added, because the script reads it with read.csv and splits by "SPECIES"); (diver n/a); (lat-long n/a); mari_unit.csv; mari_surv.csv |
| Samoa | Samoa_Code_Run.txt | gof/input/SAMOA/SAMOA_Species_0_1.csv; samoa_surv.csv; samoa_unit.csv |
| NWHI | NWHI_RUN_25AUG2020.R | hab = gof/input/NWHI/nwhi_unit.csv; obs = nwhi_surv.csv; per-species `<CODE>_count.csv` built from the author's Drive file **NWHI_SPECIES_MASTER_Zero_Ones.csv** (Aug 9 2020, id 14V_yD48i__D8i5RgOtMSVcZ9ZAiXLAqN; 539 sites x 2 divers x 243 species). The ABAB file built this way is byte-identical (ignoring line endings) to the author's Drive `ABAB_Count.csv` (Apr 30 2020). |
| MHI | **R/MHI_from_NWHI_template.R** (generated) | The MHI RPresence script was never found. The script was generated from the author's `NWHI_Base_R-Code.txt` template (token substitution only, 263 species of MHI_MODELS_MERGED.csv). hab = gof/input/MHI/MHI_Global.csv (all covariates), obs = NULL. Per-species histories = gof/input/MHI/MHI_NR_MOD_COUNT.csv converted to detected (count > 0) = 1. |

### NWHI input note (important)
A first pilot used `gof/input/NWHI/NWHI_count.csv` (rebuilt on the box from the NOAA master in Nov 2026). Its ABAB history has
147 detection sites vs 156 in the author's own file, and the null-model -2logL was 925.40 vs the thesis' 963.71. With the
author's Drive file the ABAB null model gives AIC 967.7146 and the top model (psi(Lat+Long+Hab+Depth)p(Effort)) 869.6577:
both identical to NWHI_MODEL_MERGE.csv. Those gof-input histories were moved, not deleted, to
`inputs/UNUSED/NWHI_per_species_from_gof_input_NWHI_count/`; the pilot run on them is in `out_pilot/NWHI`.

## Runs
- Pilot (2 species per region): `out_pilot/`, logs `logs/run_out_pilot_*.log`.
- Full: `run_all.sh` (Marianas, Samoa, MHI, PRIA; 4 workers, nice 10) started 18:53 CST; NWHI started 18:57 as a 5th
  worker by `run_nwhi_and_finalize.sh`, which then waits for all regions and runs `compare/compare.py`.
  Completion lines go to `logs/full_done.txt`.
- The long JAGS holocentrid run (PIDs 517428/517448) was not touched.

## Biomass check
`biomass_check/` reruns the author's NWHI_MERGE.R aggregation lines 2485 and 2489 verbatim on NWHI rows rebuilt from the
NOAA master (`nwhi_weight_check.R`, `nwhi_weight_check2.R`).

## Additions during the run (19:12-19:15 CST)
- Shim 8: three NWHI species blocks (e.g. ANCU, script line 1154) read their count file with `read.csv(file.choose())`; for
  NWHI/MHI that call now returns the species folder's own `<CODE>_count.csv`. The first NWHI attempt (36 species, without
  shim 8) was stopped and NWHI restarted from scratch at 19:12 (log marker in `logs/run_out_NWHI.log`).
- Shim 9 / Samoa second pass: Samoa_Code_Run.txt calls `remove()` on ~250 species objects near the top, yet the original
  SAMOA_MODEL_MERGE.csv has results for many of them (ACMA, ACLU, ANME, BODI checked: 20 models each). So the author must have
  fitted them in a session without those remove() calls. `run_samoa_pass2.sh` waits for the first Samoa pass, then reruns the
  script with remove() as a no-op, skipping blocks whose AIC table already exists. Tested on ACLU and ACMA in out_pilot:
  null-model AIC 239.2447 and 695.4778, identical to the original.

## Restriction to the five manuscript families (decision 2026-11-24 20:41 CST; implemented 20:46 CST)
- All rerun processes and waiters (run_all.sh/xargs, run_nwhi_and_finalize.sh, run_samoa_pass2.sh, five region R processes) were
  stopped at ~20:43 CST. The holocentrid JAGS processes (517428/517447/517448) were not touched. Every output produced so far is kept
  (`out/<REGION>/...`); nothing deleted. Species outside the five families that were already completed stay in `out/` but are excluded
  from the comparison. Unfinished ones are not rerun.
- Families: Acanthuridae, Scaridae, Holocentridae, Carangidae, Lutjanidae (species-level taxa, from
  results_5fam/tables/S5F_species_psi_p_by_region.csv, which is the list the revised manuscript tables were built from).
  List saved as `inputs/five_family_species_list.csv` (395 region x species rows).
- `R/run_original.R` shim 10: env FAMILY_ONLY=1 skips every species block whose species is not on that list. Skip rule for finished
  blocks now keys on the block's last output (`*_p.csv`) rather than the AIC table. FAMILY_ONLY also turns on the Samoa remove() no-op
  (shim 9) in every region; shim 8 is unchanged.
- `run_family_only.sh` launches the five regions (nice 10) and then runs `compare/compare.py`, which now keeps only the five-family rows.
  It writes the completion line to `logs/full_done.txt` ("ALL DONE (regions + compare, five families)").
