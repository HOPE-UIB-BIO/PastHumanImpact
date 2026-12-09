# Demography and land-use overlap in H1

These pipelines measure how much of the variation in pollen-assemblage properties explained by human impact is shared between its demography and land-use representations. Demography and land use enter H1 as two separate focal groups next to climate and the protected structural control (time in spatial H1, dbMEMs in temporal H1). The results are supplementary; the single-proxy runs in `../human_proxies/` remain the main analysis and are read only.

## Runs

Each run is one row of `R/analyses/00_profiles/analysis_profiles.csv` with `configuration_reference == "human_proxy_h1_overlap"`:

| Pairing (`human_proxy`) | Demography | Land use | Role |
| --- | --- | --- | --- |
| `spd_kk10` | square-root SPD | KK10 land-use fraction | main |
| `hyde_3_5_population_kk10` | square-root HYDE 3.5 population density | KK10 land-use fraction | check |

- Both pairings use the common cohort (2,000–8,000 BP) and the SPD buffer for every proxy (KK10 at the SPD buffer, decision D14), with original (not detrended) proxies.
- Records, ages, response variables, and the climate block of every unit are those of the single-proxy runs, read from `analyses_h1/human_proxy_inputs`. Each proxy is filtered separately against that climate block, as in the single-proxy runs.
- Spatial H1 (`01_time_control/`): one time-controlled HVarPart model per record. A record is fitted only when both proxies vary and the model with both proxies keeps at least five residual degrees of freedom; otherwise it gets an explicit status.
- Temporal H1 (`02_spatial_control/`): one model per continental region and 500-year age. dbMEMs are selected conditional on all focal groups with the thresholds of the single-proxy runs.
- Every run has its own store, `analyses_h1/human_proxy_overlap/<profile_id>`, and its own output folder, `Outputs/Tables/H1/Proxies/Overlap/<profile_id>/`.

## Fractions

With four groups, each model has 15 commonality fractions. Their sum is checked against the total adjusted R² of the model, computed independently. The fractions are reduced to additive categories: the unique fractions of demography, land use, climate, and the structural control; the demography–land-use common fraction; the fractions shared by each proxy with climate; the fraction shared by both proxies and climate; and the human fractions shared with the structural control.

- `demography_marginal`, `land_use_marginal`: all fractions containing that proxy.
- `human_joint`: all fractions containing either proxy.
- `human_common`: all fractions containing both proxies.
- `overlap_share = human_common / human_joint`: missing when `human_joint <= 0`.

Negative fractions are reported signed, without truncation, and counted.

## Summary

`03_summary/pipeline.R` (store `analyses_h1/human_proxy_overlap/summary`, tables in `Outputs/Tables/H1/Proxies/Overlap/Summary/`):

- record retention in spatial H1: records estimable in both single-proxy runs of the pairing but not in the overlap model are reported by region and status;
- means and medians of every category per continental region and overall, with 95 % and 50 % descriptive percentile bootstrap intervals (1,999 replicates, no refitting). Records are resampled within region-by-climate-zone strata; region-by-age units are resampled in moving blocks of three consecutive ages within regions. The overall `overlap_share` is a ratio of sums;
- the same summaries for the units shared by the three main proxies in the single-proxy outcome table (`main_shared`; 580 records and 51 region-by-age units);
- the within-unit correlation of the two proxies;
- the fraction values of every region-by-age unit for figures through time.

No outcome classes are assigned. The means are recommended for stacked-bar figures because they are additive across categories; the medians are not.

## Run

`00_run.R` runs the four overlap stores and then the summary with `run_target_pipeline()`. It expects the single-proxy pipelines (`../human_proxies/00_run.R`) to have been built.
