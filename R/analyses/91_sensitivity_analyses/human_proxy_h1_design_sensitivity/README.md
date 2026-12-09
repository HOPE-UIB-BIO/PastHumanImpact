# Single-proxy H1 design sensitivities

These pipelines repeat the single-proxy H1 runs (`R/analyses/02_h1_spatiotemporal_hvarpart/human_proxies/`) with one change to the model design at a time, to test reviewer-style objections to the one-proxy-per-model design. They cover the three main-comparison proxies (square-root SPD, KK10 land use, HYDE 3.5 land use) at the SPD buffer, both windows (common cohort 2,000–8,000 BP and each proxy's native window), and both scales (spatial H1, `within_dataset`; temporal H1, `time_slice`). The reference runs and their stores are read only.

## Design variants

Each run is one row of `R/analyses/00_profiles/analysis_profiles.csv` with `configuration_reference == "human_proxy_h1_design_sensitivity"`. The variant is the suffix of `human_predictor_specification` after `__`.

The settings below were decided by O. Mottl on 2026-12-08.

| Variant | Change against the reference run | Setting |
| --- | --- | --- |
| `climate_principal_components` | The climate block is the leading principal components of the four climate variables (centred and scaled within the unit) that together explain at least 90 % of the climate variance, instead of the filtered selection (decision record D10 sensitivity) | 90 % threshold |
| `proxy_rank_within_unit` | The proxy is replaced by its rank within the fitted unit (record or region-by-age unit; average ties) | reported for temporal H1 only: in spatial H1 the within-record rank is collinear with the time control (rank-deficient models), so the spatial runs are not identifiable |
| `proxy_log_half_min_positive` | The proxy is replaced by log(x + c), with c half the smallest positive value of the proxy over all record histories, on the scale of the reference predictor (square-root SPD, KK10 and HYDE fractions) | half the smallest positive value; kept for SPD and KK10 |
| `proxy_log_hyde_fixed_floor` | HYDE 3.5 land use only: log(x + 1e-4) on the fraction scale, because half its smallest positive value (about 1.3e-10) gives near-zero values extreme leverage. Its comparisons on shared units take SPD and KK10 from `proxy_log_half_min_positive` | c = 1e-4 |
| `hyde_layer_ages` | Only ages within 50 years of a HYDE 3.5 source layer, for all three proxies so the age set is the same | 50-year tolerance |

- Proxy variants keep the reference climate selection unchanged; the inputs pipeline stops if they do not.
- No 500-year age is itself a HYDE 3.5 source layer (`is_native_layer` is false for every HYDE value), while every 500-year age is a native layer of SPD and KK10. The strict native-layer rule therefore leaves HYDE without ages and leaves SPD and KK10 unchanged, so `hyde_layer_ages` uses the ages nearest to the HYDE layers instead: 500, 1,000, 1,500 BP and the full millennia from 2,000 to 11,000 BP.
- With 7 layer ages in 2,000–8,000 BP, a record has fewer than the 10 ages that spatial H1 needs, so `hyde_layer_ages` has spatial H1 runs only for the native windows of the three proxies: SPD (10 ages), KK10 (10 ages: 500, 1,000, 1,500 and then every 1,000 years to 8,000 BP) and HYDE 3.5 land use (13 ages). The KK10 native window meets the pipeline's own minimum (`min_unique_ages = 10`, tested with `>=` in `check_h1_proxy_layer_age_counts`), so its run was added (O. Mottl, 2026-12-09).

## Pipelines and stores

| Script | Store (`Targets_data/`) |
| --- | --- |
| `01_inputs/pipeline.R` | `sensitivity_analyses/human_proxy_h1_design_sensitivity/inputs` |
| `02_time_control/pipeline.R` (spatial H1) | `sensitivity_analyses/human_proxy_h1_design_sensitivity/<profile_id>` |
| `03_spatial_control/pipeline.R` (temporal H1) | `sensitivity_analyses/human_proxy_h1_design_sensitivity/<profile_id>` |
| `04_outcomes/pipeline.R` | `sensitivity_analyses/human_proxy_h1_design_sensitivity/outcomes` |

- The inputs pipeline copies the reference record histories and region-by-age units under variant-specific window and unit-set identifiers (`<variant>__<reference id>`), changes them as the variant requires, and selects the climate block once per variant unit with the reference settings.
- The run scripts have the same targets as the reference run scripts, without the all-four-climate eligibility tables, and read the design-sensitivity inputs. They stay near-copies of the reference run scripts (`02_time_control` and `03_spatial_control`) by a written exception (O. Mottl, 2026-12-09): parameterising the reference scripts would change their target commands and force refits of the reference stores, so the exception holds until after resubmission.
- The outcomes pipeline checks that every run used the shared climate block of its unit and that the common-cohort runs of a variant had identical units, recomputes the decision metrics on the units estimable for all three proxies, builds one outcome table per variant, and pairs every metric with the reference metric of the same scale, proxy, window, record set, and profile. It adds two sensitivities that the reference runs already contain, without refitting: the 50 km support of KK10 and HYDE 3.5 land use (D14) and the native-window extension (D8).

Tables are written to `Outputs/Tables/H1/Sensitivity/Human_proxy_h1_design_sensitivity/` (one folder per run, plus `Inputs/` and `Outcomes/`). `Outcomes/human_proxies__design_sensitivity__acceptance.csv` is the summary: one row per sensitivity, scale, proxy, and decision-record cell, with the change in the balance, in the share and number of units where human exceeds climate, and whether the outcome class changes. The acceptance, changes, and outcome tables carry `is_reported` and `not_reported_reason` (O. Mottl, 2026-12-09): rows that are computed but not reported as results have `is_reported = FALSE` and a reason. These are the spatial `proxy_rank_within_unit` rows (not identifiable; the rank is collinear with the time control) and the HYDE 3.5 `proxy_log_half_min_positive` rows (superseded by `proxy_log_hyde_fixed_floor`). The rules are `config_h1_design_reporting` in `04_outcomes/pipeline.R`, applied by `classify_human_proxy_reporting_status()`.

## Run

```r
source("R/00_Config_file.R")
source(
  "R/analyses/91_sensitivity_analyses/human_proxy_h1_design_sensitivity/00_run.R"
)
```

The runner builds the inputs, the 49 run stores in turn, and the outcomes; serially this takes about six and a half hours (on 2026-12-08: 3.4 min inputs, 350 min of runs, 31 min outcomes; the KK10 native spatial layer-age run was added on 2026-12-09).
