# Reef fish occupancy thesis code

This repository is my UH Hilo TCBES master's thesis code, and the 2026 refit that re-ran it and checked it. I estimated reef-fish occupancy from NOAA CREP diver surveys, 2010-2017, in five Pacific regions: the main Hawaiian Islands (MHI), the Northwestern Hawaiian Islands (NWHI), the Marianas (MARI), the Pacific Remote Island Areas (PRIA), and American Samoa (SAMOA).

For each species in a region, the original work fits a set of 20 occupancy models (psi for presence, p for detection) in RPresence and then model-averages them. I wrote those scripts in 2020 and 2021 and ran them by stepping through them in RStudio, picking input files with `file.choose()`.

December 2026 folders hold the manuscript `rev5.19` scripts and compact summary tables: the American Samoa parrotfish refit that brought the screened set from 212 to 215 combinations, the Supplementary Tables S1-S2 rebuild, and the Fig. 2-4 scripts that label the parrotfishes as Labridae, subfamily Scarinae.

The files under `data/` are NOAA CREP survey records.

## What each folder holds

### original_scripts/

These are my original 2020-2021 RPresence scripts and R history files. They are a byte-for-byte copy, line endings included. `.gitattributes` marks this folder `-text` so git leaves the bytes alone. Paths inside the scripts still say `C:/Users/...` and still call `file.choose()`. I left them that way.

Which script fits which region:

- PRIA: `PRIA_CODE.R` is the PRIA occupancy run.
- Marianas: `MARIANA.R` is the Marianas occupancy run.
- American Samoa: `Samoa_Code_Run.txt` is the Samoa occupancy run (R code saved as text). It loads RPresence.
- NWHI: `NWHI_RUN_25AUG2020.R` is the NWHI occupancy run. `NWHI_Base_R-Code.txt` is the per-species template I repeated for each species. `NWHI_MERGE.R` merges the per-species psi and p tables, and it is the script whose weight aggregation the biomass check looks at.
- MHI: the MHI RPresence script was never found. `Full_MHI_Species_Detect_code.txt` is a separate MHI species-detection run. Its header names data.table, detect, dplyr, and AICcmodavg. The 2026 RPresence run for MHI is the generated file `refit_check/R/MHI_from_NWHI_template.R`.

The other files here are supporting material from the same years:

- `Rhistory_FINAL_DATA_2020-10-31.txt`, `Rhistory_HI_DATA_2021-08-12.txt`, `Rhistory_MHI_thesis_2021-09-20.txt`, and `Rhistory_Model_merge_2020-10-28.txt` are R console histories.
- `N_Mix_Code.R` is an N-mixture trial on MHI counts (unmarked).
- `pca.R` is a general PCA wrapper. `REPORT_original_rerun_check_2026-11-25.md` says the thesis Table 3 PCA script, and any Spearman script, were not in the folder that was checked.
- `right_plot_code.R` makes family-level plots of MHI counts.
- `shrink_data_ridOfduplicates.R` joins Samoa tables and drops duplicate rows.
- `size_bin_bi.R` joins an MHI biodiversity-index table to the psi/p merge.
- `SSB_x_Trophic_x_MaxLength_MHI.txt` is exported one-way ANCOVA output (spawning stock biomass by family), not a script. The report says the SSB spreadsheet math was done in Excel and was not part of the rerun.

### refit_check/

This is the November 2026 rerun of the original analysis. The write-up is `REPORT_original_rerun_check_2026-11-25.md`. Every change made so the old scripts would run is in `CHANGES_LOG.md`.

- `scripts_original/` is the copy that was actually executed: `PRIA_CODE.R`, `MARIANA.R`, `Samoa_Code_Run.txt`, `NWHI_RUN_25AUG2020.R`, `NWHI_Base_R-Code.txt`, and `NWHI_MERGE.R`, plus `SHA256SUMS.txt`. Those scripts are the same bytes as the files of the same name in `original_scripts/`. This folder is also marked `-text`.
- `R/run_original.R` is the shim runner. It parses a script and evaluates it one expression at a time. It does not edit the script text. It answers `file.choose()`, redirects `setwd("C:/Users/suare/Desktop/Occupation Modeling/...")`, and adjusts the `modAvg()` call for the RPresence version difference described in `CHANGES_LOG.md`.
- `R/MHI_from_NWHI_template.R` was generated on 2026-11-24 from `NWHI_Base_R-Code.txt` by swapping names only, because the MHI RPresence script was never found. `CHANGES_LOG.md` says the species list is the 263 species in `MHI_MODELS_MERGED.csv`.
- `run_all.sh`, `run_nwhi_and_finalize.sh`, `run_samoa_pass2.sh`, and `run_family_only.sh` start those runs. Each one changes directory to `/workspace/thesis/rerun_original_2026-11-24`.
- `compare/` compares the rerun with my original merged outputs (`compare.py`, `compare2.py`, and the csv files named at the end of the report).
- `biomass_check/` reruns the two NWHI weight aggregation lines in `NWHI_MERGE.R` (`nwhi_weight_check.R` and `nwhi_weight_check2.R`) and keeps the csv output.

### refit5/

This is a separate refit of the same 20-model set in `unmarked::occu`, for five families (Acanthuridae, Scaridae, Holocentridae, Carangidae, Lutjanidae), species by species, in all five regions. `R/fit5.R` writes an AIC table, model-averaged psi and p, and a goodness-of-fit check when the unmarked top model differs from the RPresence top model. `run_refit5.sh` launches it from `/workspace/thesis/refit5`. The numbers I quote below are from the original-script rerun in `refit_check/`. This README does not add a separate numerical summary of the unmarked refit.

### data/

These are the NOAA CREP-derived inputs, kept as they were.

- `gof_input/` has one folder per region (`MHI`, `NWHI`, `MARI`, `PRIA`, `SAMOA`) with the detection histories and the habitat and survey covariate tables.
- `rerun_inputs/` is what the 2026 runner called `inputs/`: `marianas_0_1_with_header.csv`, `five_family_species_list.csv`, `drive_orig/` (Drive copies used for NWHI, including `NWHI_SPECIES_MASTER_Zero_Ones.csv`), and `UNUSED/` (the NWHI per-species histories from the pilot that did not match the thesis; `CHANGES_LOG.md` says they were moved, not deleted).
- `model_merge_outputs/` holds the original merged AIC tables: `MHI_MODELS_MERGED.csv`, `NWHI_MODEL_MERGE.csv`, `MARIANA_MODEL_MERGE.csv`, `PRIA_MODEL_MERGE.csv`, and `SAMOA_MODEL_MERGE.csv`.
- `results_5fam/` holds `S5F_species_psi_p_by_region.csv`. On the 2026 machine this file lived in `results_5fam/tables/`.

### as_parrotfish_refit_2026-12-16/

This is the 16 December 2026 refit of three American Samoa parrotfishes that the archived Samoa script never fitted: *Scarus rubroviolaceus* (`SCRU`), *Scarus schlegeli* (`SCSC`), and *Scarus spinus* (`SCSI`). The November 2026 report recorded that `SAMOA_MODEL_MERGE.csv` has results for those three species, and that `Samoa_Code_Run.txt` has no fitting block for them.

- `refit_as_parrotfish_2026-12-16_v3.R` fits the same 20 RPresence models as the archived Samoa species blocks. It also fits `SCSP`, `SCFO`, and `SCFR` as validation species whose fitting blocks do exist in `Samoa_Code_Run.txt`.
- `gof_as_parrotfish_2026-12-16.R` is the MacKenzie-Bailey goodness-of-fit run for `SCRU`, `SCSC`, and `SCSI`.
- `bootstrap_ostar_refit3_2026-12-16_v4_replicates.R` reruns the O* site bootstrap with the refit standard errors and writes replicate-level species x region totals.
- `README_2026-12-16_v2.txt` lists the files from that run, including `out/`, `gof/mb250/`, and `boot/` outputs that are not in this repository.

The compact summary tables in this folder are `summary_refit_vs_original_2026-12-16.csv`, `aic_tables_refit_vs_original_2026-12-16.csv`, `reliability_screen_refit3_2026-12-16.csv`, and `ssb_impact_american_samoa_scaridae_2026-12-16.csv`. The reliability-screen table records that `SCRU`, `SCSC`, and `SCSI` each passed all five criteria. Adding those three combinations brought the screened set from 212 to 215. The SSB-impact file name keeps the earlier Scaridae label.

### supp_tables_2026-12-23/

These are the 23 December 2026 scripts and compact tables for the 215-combination bootstrap aggregates and Supplementary Tables S1 and S2.

- `regen_aggregates_212_215_297_2026-12-23.R` rebuilds the 212, 215, and 297 aggregates from saved bootstrap replicates. The script header says it does not re-simulate. That header still names rev5.17c; the 23 December files use the same 215-combination set.
- `aggregates_212_215_297.csv` holds the family, region, and pooled aggregates for those three sets.
- `table5A_detection_class_212_215.csv` is Table 5A for the 212 and 215 sets.
- `gof500_summaries.csv` is the standardized 500-replicate MacKenzie-Bailey goodness-of-fit summary.
- `build_S1_S2_2026-12-23.py` rebuilds Supplementary Tables S1 and S2. The S1 caption written by that script is the species-level flagged combinations (`n = 105`; 82 of the 105 were among the 297 combinations recorded at 5 or more sites without boundary estimates). S2 is standing stock biomass for the 215 combinations that passed the reliability screen and for all 297 combinations. `S2_numeric_215_297_2026-12-23.csv` is the numeric S2 table, and it labels the parrotfish group Scarinae.

The Word source and Word outputs named in `build_S1_S2_2026-12-23.py` are not in this repository.

### figures_scarinae_2026-12-23/

These are the Fig. 2-4 scripts updated for manuscript `rev5.19`. The parrotfishes are treated as Labridae, subfamily Scarinae, and the manuscript refers to five focal groups. Display labels in the scripts use Scarinae. The Fig. 3 and Fig. 4 plot-data CSVs still use the earlier data key Scaridae; the Fig. 4 script remaps that key to Scarinae when it draws the figure.

- `make_Fig2_1x5_Scarinae_2026-12-23.py` draws Fig. 2. The script comment says the only change from the earlier five-family Fig. 2 block is the second panel title, drawn as Scarinae.
- `plot_Fig3_psi_vs_p_2x3_Scarinae_2026-12-23.R` draws Fig. 3 from `fig3_data_species_region_psi_p.csv`. That file has 395 species x region combinations (Acanthuridae 156, Scaridae 77, Holocentridae 67, Carangidae 58, Lutjanidae 37). Panel (b) and the legend use Scarinae.
- `plot_Fig4_SSB_2x3_215comb_Scarinae_2026-12-23.R` draws Fig. 4 for the 215 screened combinations from `fig4_data_family_region_SSB.csv` and `fig4_v2_data_family_pooled_SSB.csv`. Those files sum to 215 combinations. The Scaridae rows sum to 44, which is the earlier 41 plus `SCRU`, `SCSC`, and `SCSI`. Panel (b) uses Scarinae. Panel (f) still uses the abbreviation Scar.

## What the 2026 rerun did and what it found

The rerun used my scripts, with paths redirected and with the shims in `CHANGES_LOG.md`. It refit the five manuscript families only (Acanthuridae, Scaridae, Holocentridae, Carangidae, Lutjanidae). The report says it left the other families, the Excel biomass and SSB math, the Table 3 PCA, the Spearman correlations, and goodness of fit unrerun, and that the original scripts had no goodness-of-fit step. The MHI RPresence script was generated from the NWHI template.

Every number in this section is copied from `refit_check/REPORT_original_rerun_check_2026-11-25.md` or `refit_check/CHANGES_LOG.md`. I name the file beside the number. I did not re-run the models for this archive.

From `REPORT_original_rerun_check_2026-11-25.md`:

> Your RPresence analysis reproduces. For the five manuscript families I refit your 20-model set with your own scripts, and the results match your original outputs for 388 of 390 species (identical top model), with identical ranking tables for 320 species. Two species differ in a way that matters (one is an original-fit failure that the rerun fixes). The mismatches I found are mostly in the data plumbing around the models (biomass merge, a mislabelled model number, rounded values, zero standard errors), not in your occupancy models.

The same report's region counts:

| Region | Species in five families | Rerun | Same ranking, identical to 0.01 AIC | Same top model, minor AIC differences (<2.5) | Different top model |
| --- | --- | --- | --- | --- | --- |
| MARI | 94 | 94 | 73 | 18 | 1 |
| MHI | 54 | 53 | 45 | 7 | 1 |
| NWHI | 55 | 55 | 44 | 10 | 0 |
| PRIA | 99 | 98 | 80 | 16 | 0 |
| SAMOA | 93 | 90 | 78 | 11 | 0 |
| All | 395 | 390 | 320 | 62 | 2 |

That report says six more species have the same top model but one or more non-top models that differ by 2.5 AIC or more, and that those six are already inside the same-top-model total of 388.

Also from `REPORT_original_rerun_check_2026-11-25.md`:

> Individual model fits: 7,800 model fits compared; 7,644 (98.0%) agree within 0.01 AIC, 7,747 (99.3%) within 0.5 AIC.

> The set of models within 2 AIC of the best is the same for 387 of 390 species.

> Site-level occupancy (psi) for 50,353 site x species rows: 99.6% agree within 0.001 against the original *_FINAL_COMPLETE files, 99.8% within 0.01.

> By family, identical / minor / same top model: Acanthuridae 141 / 13 / 155 of 155; Carangidae 42 / 13 / 56 of 57; Holocentridae 45 / 18 / 66 of 67; Lutjanidae 34 / 3 / 37 of 37; Scaridae 58 / 15 / 74 of 74.

The result that report says should change in the manuscript is S. tiere (SATI, MHI). Original top model psi(1)p(1), null -2logL 921.03, mean psi 6.8e-148. Rerun top model psi(Lat+Long)p(1), mean psi 0.641, mean p 0.115, at the same 50 detection sites. MARI TRBA has a different top model; the report says the two models are 0.45 AIC apart. Five species could not be rerun: PRIA NAAN (7 detection sites in S1) and MHI ELBI (6 sites) crashed in RPresence 2.15.20, and SAMOA SCRU, SCSC, and SCSI have results in `SAMOA_MODEL_MERGE.csv` but `Samoa_Code_Run.txt` has no fitting block for them. Those three American Samoa parrotfishes were refitted on 16 December 2026; see `as_parrotfish_refit_2026-12-16/`.

Data issues recorded in `REPORT_original_rerun_check_2026-11-25.md`:

- NWHI biomass weights are misaligned. Only 15.75% of the WEIGHT_AVG values in `NWHI_FINAL_COMPLETE.csv` equal the correctly matched site x species weight. The report says this affects biomass only, not psi or p.
- 16.4% of the five-family site rows in the final files have psi SE exactly 0 (NWHI 51.5%, MARI 25.1%, PRIA 11.8%, MHI 4.9%, SAMOA 4.0%). In the rerun with RPresence 2.15.20, none of the 577 species outputs have a zero or missing psi SE. The report says the original merge set NA to 0.
- MHI p values in `MHI_FINAL_COMPLETE.csv` are rounded to 2 decimals, so they differ from the rerun by up to 0.005 (99.997% of the MHI p values are exactly two-decimal).
- In `MHI_MODELS_MERGED.csv`, 19 of its 20 rows for ACNF carry a MODEL_NUMBER that does not match the model name.
- The model inputs have 4,284 sites (699 + 1,009 + 903 + 539 + 1,134); the thesis says 4,282.
- Checks that matched: "NWHI N = 539; Naso lituratus psi NWHI 0.63, PRIA 0.53, average across regions 0.72; occurrence 16% of NWHI surveys (87/539) and 57% of all surveys (2,444/4,284)."
- Checks the report says were not reproduced: "the family-by-habitat occupancy values in the Results text (e.g. Acanthuridae 0.81 ± 0.06 on aggregate patch reef, 0.60 ± 0.05 on pavement; Scaridae 0.65 ± 0.07 on spur and groove, 0.85 ± 0.10 on aggregate patch reef; Carangidae 0.50 ± 0.05). Both the rerun and your original FINAL files give identical, lower values by my method (mean of per-species means, five-family species only: 0.643, 0.435, 0.505, 0.637, Carangidae 0.19)."

From `CHANGES_LOG.md`, the NWHI input that reproduces the thesis is the Drive file `NWHI_SPECIES_MASTER_Zero_Ones.csv`. In this repository that file is `data/rerun_inputs/drive_orig/NWHI_SPECIES_MASTER_Zero_Ones.csv`. A pilot that used `gof/input/NWHI/NWHI_count.csv` did not reproduce the thesis. The change log says that pilot's ABAB history has 147 detection sites vs 156 in the Drive file, and the null-model -2logL was 925.40 vs the thesis value 963.71. With the Drive file, the ABAB null model gives AIC 967.7146 and the top model (psi(Lat+Long+Hab+Depth)p(Effort)) gives 869.6577, both identical to `NWHI_MODEL_MERGE.csv`. The same change log says a Samoa second-pass test on ACLU and ACMA gave null-model AIC 239.2447 and 695.4778, identical to the original.

## December 2026 manuscript rev5.19

The November 2026 numbers above stay as the report and change log recorded them. Manuscript `rev5.19` (23 December 2026) adds the later parrotfish refit, the 215-combination tables, and the Scarinae figure labels. I did not re-run the occupancy models, the bootstrap, the supplementary-table build, or the figure scripts for this archive. The counts below are copied from the compact CSVs in the three December folders.

`reliability_screen_refit3_2026-12-16.csv` records `passes_all = True` for `SCRU`, `SCSC`, and `SCSI`. `aggregates_212_215_297.csv` has three sets: `screened_212` (`n = 212`), `screened_215` (`n = 215`), and `all_297` (`n = 297`). `S2_numeric_215_297_2026-12-23.csv` has the 215 screened set and the 297 set, with the parrotfish rows labelled Scarinae. The S1 rebuild keeps the species-level flagged combinations (`n = 105`), of which 82 are in the 297 set.

The Fig. 2-4 scripts keep Scaridae as a data key where the earlier tables used that name, and they draw Scarinae on the figure. Historical sections of this README still use Scaridae where they quote the November 2026 report.

## Where the hard-coded paths point

I did not rewrite paths inside any script. On the machine that ran the 2026 check, inputs lived under `/workspace/thesis`. In this repository they are here:

| Path written in the scripts | Folder in this repository |
| --- | --- |
| `/workspace/thesis/gof/input` | `data/gof_input` |
| `/workspace/thesis/drive/outputs` and `drive/outputs` | `data/model_merge_outputs` |
| `/workspace/thesis/results_5fam/tables` | `data/results_5fam` |
| `/workspace/thesis/rerun_original_2026-11-24` | `refit_check` |
| `/workspace/thesis/rerun_original_2026-11-24/inputs` | `data/rerun_inputs` |
| `/workspace/thesis/refit5` | `refit5` |
| `/workspace/thesis/as_parrotfish_refit_2026-12-16` | `as_parrotfish_refit_2026-12-16` |
| `/workspace/thesis/supp_and_fig4_2026-12-23` | compact CSVs from that run are in `supp_tables_2026-12-23` |
| `/workspace/thesis/gof/input/SAMOA` | `data/gof_input/SAMOA` |

`C:/Users/suare/Desktop/Occupation Modeling/...` is still written that way in the original scripts. `refit_check/R/run_original.R` redirects a `setwd` of that prefix into an `out/<region>/` directory. This archive keeps the scripts and the comparison tables, and it does not include that `out/` tree.

The December 2026 scripts still name `/workspace/thesis/...` paths. Samoa detection histories and covariates used by the parrotfish refit are `data/gof_input/SAMOA/SAMOA_Species_0_1.csv`, `samoa_unit.csv`, and `samoa_surv.csv`. The executed Samoa script named by the refit is `refit_check/scripts_original/Samoa_Code_Run.txt`. Bootstrap inputs under `/workspace/thesis/bootstrap_ostar_2026-11-27` and `/workspace/thesis/bootstrap_biomass_2026-11-25`, the compiled 500-replicate GOF table, the RPresence library at `/workspace/thesis/rerun_original_2026-11-24/Rlib`, and the 9 December 2026 Word S1/S2 file are not in this repository. The compact summary CSVs from those runs are here. Fig. 3 and Fig. 4 read the plot-data CSVs stored beside those scripts.

`refit5/R/fit5.R` reads `/workspace/thesis/results_5fam/tables/S5F_species_psi_p_by_region.csv` and `/workspace/thesis/drive/outputs/` merged AIC files. Those files are `data/results_5fam/S5F_species_psi_p_by_region.csv` and the csv files in `data/model_merge_outputs/`.

The shell scripts call Rscript from the rsim micromamba env, as written: `run_refit5.sh` uses `$HOME/micromamba/envs/rsim/bin/Rscript`, and the `refit_check` launchers put `/mnt/bot/box/micromamba/envs/rsim/bin` on `PATH`.

## Software

Versions below are only the ones written in the provided files.

- `CHANGES_LOG.md`: R 4.5.3 (micromamba env rsim); RPresence 2.15.20, installed from the USGS repository; the thesis says "R-Presence v13.17"; the 2020-21 run used the Windows RPresence.zip of that time (2.12/2.13 era). The same file says dplyr and data.table were attached before the runs. `REPORT_original_rerun_check_2026-11-25.md` also names RPresence 2.15.20 and "R-Presence v13.17".
- `original_scripts/Rhistory_FINAL_DATA_2020-10-31.txt`: installs RPresence from `RPresence.zip` and refers to a library folder `~/R/win-library/3.5`.
- `refit5/R/fit5.R` loads unmarked, parallel, and data.table. No version string for unmarked is written in these files.
- Original script headers also name RPresence, data.table, dplyr, detect, AICcmodavg, tidyverse, unmarked, MASS, and dbplyr. Those headers do not give version numbers.
- `as_parrotfish_refit_2026-12-16/refit_as_parrotfish_2026-12-16_v3.R` loads RPresence, dplyr, and data.table, and it names RPresence 2.15.20. `gof_as_parrotfish_2026-12-16.R` loads unmarked, parallel, and data.table. `bootstrap_ostar_refit3_2026-12-16_v4_replicates.R` uses base R and parallel.
- `supp_tables_2026-12-23/regen_aggregates_212_215_297_2026-12-23.R` uses base R. `build_S1_S2_2026-12-23.py` names pandas and python-docx.
- `figures_scarinae_2026-12-23/make_Fig2_1x5_Scarinae_2026-12-23.py` names numpy, pandas, and matplotlib. The Fig. 3 and Fig. 4 R scripts name ggplot2 and patchwork. Those files do not give version numbers.

## Checksums

`refit_check/scripts_original/SHA256SUMS.txt` is the SHA-256 list for the scripts in that folder. When I assembled this repository I ran `sha256sum -c` on that file from `refit_check/`. Each named file reported OK: `MARIANA.R`, `NWHI_Base_R-Code.txt`, `NWHI_MERGE.R`, `NWHI_RUN_25AUG2020.R`, `PRIA_CODE.R`, and `Samoa_Code_Run.txt`.

## About this code

I designed the analyses in this repository, including the occupancy model structure, priors, data filtering rules, and model comparisons. Parts of the R and JAGS code were drafted or debugged with help from an AI coding assistant. I reviewed, ran, and checked all of the code against the data and against published methods, and I'm responsible for its correctness. Questions or bug reports are welcome through Issues.

## License

The code is under the MIT license (see `LICENSE`). The data are NOAA's (see `DATA_NOTICE.md`).
