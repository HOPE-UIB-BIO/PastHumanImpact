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
