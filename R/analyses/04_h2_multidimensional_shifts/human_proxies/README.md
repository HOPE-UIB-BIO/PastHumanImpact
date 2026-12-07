# Single-proxy H2 runs

This pipeline fits H2 (multidimensional shifts, the m2 distance matrix of each region-by-climate-zone group) once per main human proxy, with exactly one human predictor per model and a climate block selected once per unit and shared by every proxy in that unit. It follows decisions D8, D9, and D14 of `Data/Plans/decision_record_human_impact_reframing_2026-11-16.md` and the H2 plan approved on 2026-12-04. The reference H2 pipeline (`../pipeline.R`, store `analyses_h2/multidimensional_shifts`, raw SPD and all four climate variables) is unchanged and still feeds the H2 figure.

## Runs

Each run is one row of `R/analyses/00_profiles/analysis_profiles.csv` with `configuration_reference == "human_proxy_h2"`:

| Proxy | Predictor | Support |
| --- | --- | --- |
| `spd` | `sqrt_spd` (square-root SPD) | `spd_buffer` |
| `kk10` | `kk10` (land-use fraction) | `spd_buffer` |
| `hyde_3_5_land_use` | `hyde_3_5_land_use` (land-use fraction) | `spd_buffer` |

- Windows: `common_cohort` is 2,000–8,000 cal yr BP for every proxy; `native` is the range of ages with an observed proxy value in the predictor-model records, capped at the response window 500–8,500 cal yr BP (SPD 2,000–8,500, KK10 500–8,000, HYDE 3.5 500–8,500 cal yr BP). Because of this cap, the HYDE 3.5 extension of H2 stops at 8,500 cal yr BP and does not cover the whole-Holocene window of D9 (500–11,500 cal yr BP) used in H1.
- Response: `data_m2_filtered` (PAP store, 2,000–8,500 cal yr BP) for the main window and `data_m2_native` (500–8,500 cal yr BP, same settings) for the extension. `table_h2_m2_overlap_check` confirms that the two are equal at their shared ages.
- Predictors: the temporal-model trends of `data_temporal_model_predictions`. The human-proxy predictors are fitted in `03_temporal_models` with an age-varying zero part (`hurdle_gamma_log_zero_by_age` for square-root SPD, `zero_inflated_beta_logit_zero_by_age` for KK10, and `zero_inflated_beta_logit_zero_by_age_pooled`, without a dataset intercept in the zero part, for HYDE 3.5); records without SPD are dropped from the SPD models, and HYDE zeros before the onset of agriculture are kept as estimates (D9). Eight predictor models whose evaluation still failed after repeated refits (six HYDE 3.5, one KK10, one square-root SPD) are used anyway, because their predicted trends were checked without refitting (`temporal_accepted_model_ids` in `03_temporal_models/05_predictions/pipeline.R`; check script `03_temporal_models/99_manual_checks/diagnose_accepted_human_proxy_models.R`). Their groups are flagged (`has_accepted_predictor_model` in the status table, `is_evaluation_failure_accepted` in the fit diagnostics), and the metric is repeated without them.
- Each run has its own pair of targets: `data_h2_proxy_run_<proxy>_<window>` (design) and `output_hvar_h2_<proxy>_<window>` (fits, public).

## Estimable groups

The climate block of each window and group is selected from the climate columns only (`temp_annual`, `temp_cold`, `prec_summer`, `prec_win` in that preference order; `max_cor = 0.8`, `max_vif = 5`), as in single-proxy H1. A group is not estimable for a proxy when no climate predictor is retained, the human trend is missing or covers fewer ages than the climate unit, the group has no observed proxy value in the window, or the observed proxy takes a single value in the window (for example HYDE zero at every record and age). A fitted group enters the metric only when its HVarPart result is eligible (`compute_hvarpart_importance()`). Within each window, the groups estimable for all three proxies form the common groups.

## Decision metric

The analysis-level human-minus-climate allocation across groups, `sum(h - c) / sum(h + c)` (a ratio of sums of the HVarPart individual contributions), with a 95 % percentile bootstrap interval (1,999 replicates, groups resampled within continental regions, fits held fixed, seed 1234). Profiles: zero-truncated (headline), signed, and exclude-negative. Classes: human (interval above zero), climate (below zero), no clear dominance (includes zero). Metrics are computed on the common groups and on all estimable groups of each run. The outcome table follows D8: the main window (`common_cohort`) uses the common groups, so the proxy is the only thing that varies; the extension (`native`) uses each proxy's full data over its native window, that is, all groups estimable for that proxy. As a sensitivity check, both sets are repeated without groups that use an accepted failing predictor model (`common_groups_converged`, `all_estimable_groups_converged`). Such a model may be the human predictor of the run or any climate candidate of the group. The converged common groups drop a group from every proxy when any proxy's run uses such a model there, so the proxies are still compared on identical groups.

## Outputs

Tables in `Outputs/Tables/H2/Proxies/`:

- `h2_human_proxies__outcome_table.csv`: one row per proxy, one class per window (`common_cohort` on the common groups, `native` on all estimable groups of the proxy), and `all_cells_same_class`;
- `h2_human_proxies__outcome_summary.csv`: the metric of each outcome-table cell with its class under every allocation profile and `class_changes_between_profiles`;
- `h2_human_proxies__metrics.csv`: estimates and intervals for every profile and group set;
- `h2_human_proxies__group_contributions.csv`, `__status.csv`, `__common_groups.csv`, `__windows.csv`, `__observed_variation.csv`, `__climate_selection.csv`, and `__m2_overlap_check.csv`.

The convergence and LOO diagnostics of every human-proxy predictor model are written to `Outputs/Tables/Diagnostics/Temporal_models/human_proxy_predictors__fit_diagnostics.csv`.

## Run

The human-proxy predictor models must be fitted, evaluated, and predicted first (`R/analyses/03_temporal_models/00_run.R`, with authorised run requests).

```r
source("R/00_Config_file.R")
source("R/analyses/04_h2_multidimensional_shifts/human_proxies/00_run.R")
```
