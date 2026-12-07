# Original thesis analysis: rerun with your own code, and accuracy check
Prepared 2026-11-25 (US Central). Everything below comes from files on the box that I read or ran; nothing is estimated.
Folder on the box: /workspace/thesis/rerun_original_2026-11-24/ (full audit trail; CHANGES_LOG.md lists every change I made).

## Short answer
Your RPresence analysis reproduces. For the five manuscript families I refit your 20-model set with your own scripts, and the results match your original outputs for 388 of 390 species (identical top model), with identical ranking tables for 320 species. Two species differ in a way that matters (one is an original-fit failure that the rerun fixes). The mismatches I found are mostly in the data plumbing around the models (biomass merge, a mislabelled model number, rounded values, zero standard errors), not in your occupancy models.

## What I ran
- Your scripts, unmodified: PRIA_CODE.R, MARIANA.R, Samoa_Code_Run.txt, NWHI_RUN_25AUG2020.R. Only file paths were redirected (list in CHANGES_LOG.md).
- MHI: your MHI RPresence script was never found. I generated one from your NWHI_Base_R-Code.txt template (names swapped only) and ran it on the MHI inputs.
- Software: RPresence 2.15.20 (the current version, installed on the box). Your thesis says "R-Presence v13.17"; you used the 2020-21 Windows build. A version difference is possible in diagnostics (see below), but the model likelihoods reproduce.
- Scope: only the five manuscript families (Acanthuridae, Scaridae, Holocentridae, Carangidae, Lutjanidae; species-level taxa), as you decided on Nov 24. That is 395 species x region combinations: MARI 94, MHI 54, NWHI 55, PRIA 99, SAMOA 93. Each species is refit with all 20 models, then model-averaged exactly as in your scripts.
- Not rerun: the other families, the biomass/SSB math (done in Excel in your workflow), the PCA (Table 3) and the Spearman correlations (no script was found), goodness of fit (your scripts had none; the earlier GOF work used unmarked).

## Results: do the model fits match?
| Region | Species in five families | Rerun | Same ranking, identical to 0.01 AIC | Same top model, minor AIC differences (<2.5) | Different top model |
|---|---|---|---|---|---|
| MARI | 94 | 94 | 73 | 18 | 1 |
| MHI | 54 | 53 | 45 | 7 | 1 |
| NWHI | 55 | 55 | 44 | 10 | 0 |
| PRIA | 99 | 98 | 80 | 16 | 0 |
| SAMOA | 93 | 90 | 78 | 11 | 0 |
| **All** | **395** | **390** | **320** | **62** | **2** |
(Six more species have the same top model but one or more non-top models that differ by 2.5 AIC or more; they are counted in the "same top model" total of 388 and listed below.)

- Individual model fits: 7,800 model fits compared; 7,644 (98.0%) agree within 0.01 AIC, 7,747 (99.3%) within 0.5 AIC.
- The set of models within 2 AIC of the best is the same for 387 of 390 species.
- Site-level occupancy (psi) for 50,353 site x species rows: 99.6% agree within 0.001 against the original *_FINAL_COMPLETE files, 99.8% within 0.01.
- By family, identical / minor / same top model: Acanthuridae 141 / 13 / 155 of 155; Carangidae 42 / 13 / 56 of 57; Holocentridae 45 / 18 / 66 of 67; Lutjanidae 34 / 3 / 37 of 37; Scaridae 58 / 15 / 74 of 74.

## Mismatches worth knowing about
1. **S. tiere (SATI, MHI) is an original fitting failure that the rerun fixes.** Original: top model is the null psi(1)p(1), null -2logL 921.03 (a collapsed fit), mean psi 6.8e-148. Rerun: psi(Lat+Long)p(1), mean psi 0.641, mean p 0.115 at the same 50 detection sites. This is the one result where the manuscript number should change.
2. **MARI TRBA**: different top model, but the two models are 0.45 AIC apart (effectively a tie).
3. **Six species with one or more non-top models that differ by 2.5 AIC or more** (the top model is unchanged, so conclusions do not change): NEAG (MARI; model 19 differs by 304.7 AIC, the original fit for that model is much worse, probably a failed optimization), CAZO (PRIA, 8.9), PAHP (PRIA, 5.3), MYAD (SAMOA 4.8 and MARI 3.1), SCLY (NWHI, 4.6). These are optimizer differences on hard fits, in both directions.
4. **A few PRIA/NWHI species have site-level psi that differ by 0.01 or more**: NWHI NESA (58 rows), PRIA MYWO (6), CAFE (4), MAMA (2), ACAL (1), LUSE (1). All have the same top model; the differences come from the small AIC differences above.
5. **Five species could not be rerun.** PRIA NAAN (7 detection sites in S1) and MHI ELBI (6 sites): RPresence 2.15.20 crashed with "subscript out of bounds" on the 16th/20th model; the originals fit. SAMOA SCRU, SCSC and SCSI: they have 20-model results in your original SAMOA_MODEL_MERGE.csv, but Samoa_Code_Run.txt contains no fitting block for them (only a select() line), so they were fit in another session.

## Bugs and data issues found in the original workflow
1. **NWHI biomass weights are misaligned (confirmed again).** NWHI_MERGE.R builds the weight table and the count table with two different aggregate() calls (lines 2485 and 2489). I ran both lines verbatim on NWHI rows rebuilt from the NOAA master: the two tables come out in different row orders, and only 15.75% of the WEIGHT_AVG values in NWHI_FINAL_COMPLETE.csv equal the correctly matched site x species weight (files in biomass_check/). That fits a row-position paste of the weight onto the wrong species rows. I did not see the paste line itself, so "positional paste" is my inference. It affects biomass only, not psi or p, and is the problem your Nov 20 biomass rebuild already fixed.
2. **Zero standard errors in the original files.** 16.4% of the five-family site rows in the FINAL files have psi SE exactly 0 (NWHI 51.5%, MARI 25.1%, PRIA 11.8%, MHI 4.9%, SAMOA 4.0%). The original per-species output (e.g. PRIA_ABAB_psi.csv) holds NA for SE and CI, and your merge scripts then set NA to 0 (x[is.na(x)] <- 0). In my rerun with RPresence 2.15.20 none of the 577 species outputs have a zero or missing psi SE. So the "collapsed" intervals of 0 to 0 are largely a missing-value artifact, not a real result. Intervals from the original files should not be used for those rows.
3. **MHI p values in MHI_FINAL_COMPLETE.csv are rounded to 2 decimals**, so they differ from the rerun by up to 0.005 (99.997% of the MHI p values are exactly two-decimal). Psi values are not rounded.
4. **Wrong model numbers in MHI_MODELS_MERGED.csv for ACNF.** 19 of its 20 rows carry a MODEL_NUMBER that does not match the model's name; the numbers look like AIC ranks (the best model is labelled "1"), not model IDs. Model names and AIC values are correct. Anything that counts top models by MODEL_NUMBER (Fig. 1/2 style tables) would miscount ACNF.
5. **Samoa script:** Samoa_Code_Run.txt calls remove() on about 250 species objects near the top, then later fits them; my first pass logged 201 errors for that. Your original output has results for many of those species, so you must have fit them in a session without those lines. The script as saved is not the one that produced all of your results.
6. **Site totals:** the model inputs have 4,284 sites (699 + 1,009 + 903 + 539 + 1,134); the thesis says 4,282. This matches COUNT_RECONCILIATION.md (two sites missing from the FINAL files).
7. **NWHI input:** the NWHI detection histories rebuilt on the box in Nov 2026 do not reproduce your thesis; your own Drive file NWHI_SPECIES_MASTER_Zero_Ones.csv (Aug 2020) does exactly. I used your file.
8. **Missing code:** the MHI RPresence script, the PCA/Table 3 script, any GOF code, and the SSB spreadsheet math are not in the folder.

## Thesis numbers checked (thesis_checks.csv)
- Matches: NWHI N = 539; Naso lituratus psi NWHI 0.63, PRIA 0.53, average across regions 0.72; occurrence 16% of NWHI surveys (87/539) and 57% of all surveys (2,444/4,284).
- Not reproduced: the family-by-habitat occupancy values in the Results text (e.g. Acanthuridae 0.81 ± 0.06 on aggregate patch reef, 0.60 ± 0.05 on pavement; Scaridae 0.65 ± 0.07 on spur and groove, 0.85 ± 0.10 on aggregate patch reef; Carangidae 0.50 ± 0.05). Both the rerun and your original FINAL files give identical, lower values by my method (mean of per-species means, five-family species only: 0.643, 0.435, 0.505, 0.637, Carangidae 0.19). So these thesis numbers do not come from these files by this method; I do not know how they were computed (the PCA/Excel step). Lutjanidae is pooled with Lethrinidae in the thesis, so it is not comparable.

## What this means
- Occupancy and detection from your RPresence models are reproducible; the manuscript can rely on them, with the S. tiere fix, and with the five unrerun species flagged.
- Do not use the original SE/CI columns for rows with SE = 0; use refit uncertainty instead.
- Biomass numbers from the original FINAL files are unreliable for NWHI (weights misaligned); use the Nov 20 rebuild.
- Check how the family-by-habitat occupancy values in the Results were computed before they go into the manuscript.

## Files
- rerun_vs_original_species_v2.csv: one row per species x region (verdict, AIC and site-level comparison).
- rerun_vs_original_region_summary_v2.csv: counts above.
- thesis_checks.csv: thesis statements vs rerun/original values.
- top_model_frequency_original_vs_rerun.csv: models within 2 AIC of the best, counted per model (original 759 vs rerun 758 entries).
- family_habitat_psi_vs_thesis.csv; rerun_site_rows_five_families.csv (all 50,353 site rows).
