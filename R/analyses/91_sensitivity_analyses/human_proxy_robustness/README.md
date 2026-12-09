# Single-proxy H1 robustness checks

This optional workflow reruns the R1 robustness checks for each main human proxy (square-root SPD, KK10 land use, HYDE 3.5 land use) of the single-proxy H1 runs in `R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/`. Every check has its own target store under `sensitivity_analyses/human_proxy_robustness/` and only reads the stores of the main runs, so it cannot overwrite them.

| Store | Script | Content |
| --- | --- | --- |
| `neighbourhood_size` | `variant_runs/pipeline.R` | Refits with SPD at strict 250 and 500 km and with KK10 and HYDE at the extraction cell, 10 km and 25 km. |
| `reduced_paps` | `variant_runs/pipeline.R` | Supplementary, at reviewers' request: refits with the reduced PAP response set (VIF and absolute-correlation selection within region-by-climate-zone groups, as in R1). |
| `model_diagnostics` | `variant_runs/pipeline.R` | Reruns of the six main SPD-buffer runs; must reproduce their decision metric and supplies residual Moran's I and adjusted R2. |
| `spatial_robustness` | `spatial_robustness/pipeline.R` | Spatial thinning (250 and 500 km, 100 repetitions), leave-one-region-out and leave-one-climate-zone-out for spatial H1 (with a new dbMEM selection per omission; the fixed full-data selection is the secondary check `_fixed_dbmem`), and leave-one-region-out for temporal H1, without refitting the record or unit models. |
| `summary` | `summary/pipeline.R` | One comparison table per check and proxy against the main run, with the outcome class under the decision metric. |

Variant runs are listed in `robustness_runs.csv`. Run everything with `00_run.R`; the summary must run last. Tables are written to `Outputs/Tables/H1/Proxies/Robustness/`.

## Decisions (O. Mottl, 2026-12-08)

1. Variants are listed in the local `robustness_runs.csv`, not in `analysis_profiles.csv`.
2. Spatial H1 leave-one-out is reported with a new dbMEM selection per omission; the version with the full-data dbMEM selection held fixed is only the secondary check `_fixed_dbmem`.
3. The thinning class comes from the 2.5-97.5% range of the balance across the 100 repetitions, together with the share of repetitions with the full-data sign.
4. The reduced PAP set is selected with VIF and |r| and kept unchanged. The check is supplementary, at reviewers' request, and is not evidence that redundancy among PAPs matters.
5. Temporal H1 thinning and leave-one-climate-zone-out are not run, because R1 covered spatial H1 only.
6. The spatial human class of KK10 and HYDE 3.5 land use is described as weak and dependent on Europe and on the neighbourhood size (support).

## Decisions (O. Mottl, 2026-12-09)

1. R code and comments carry no issue numbers; the header comments of the four scripts were changed accordingly.
2. The residual Moran's I summary reports, per group, the number of permutations (`min_permutations`, `max_permutations`), the smallest attainable p-value (`min_attainable_p`) and the smallest observed p-value (`min_p_greater`, informative only). The smallest attainable p-value is 1 / (permutations + 1) for the region-by-age spatial tests and 2 / (permutations + 1) for the within-record temporal series tests, because the mirror permutation of an ordered series always reproduces the observed statistic (symmetric weights). Where a group's smallest attainable p-value is above alpha (0.05), only Moran's I is reported: `n_positive` and `share_positive` are `NA` and `positive_reporting` is `attainable_p_above_alpha` (otherwise `reported`). In the current table this applies to the 12 within-record groups (19 to 25 permutations, smallest attainable p-value 0.0769, the same as the smallest observed one); the 27 spatial groups (999 permutations) are reported.
3. Five per-record tables are written by the pipelines but not committed, because of their size; they are listed in `.gitignore` and can be regenerated from the stores: `residual_moran` of `model_diagnostics`, `neighbourhood_size` and `reduced_paps`, and `unique_adjusted_r2` of `neighbourhood_size` and `reduced_paps` (files `human_proxies__robustness__<store>__<table>.csv` in the store subfolders).
4. The reduced-PAP rows stay in the combined comparison and class-change tables, labelled by the `check` column.
5. Long multi-step code inside target commands stays as it is until after resubmission; a follow-up issue asks for it to be moved into tested functions.
