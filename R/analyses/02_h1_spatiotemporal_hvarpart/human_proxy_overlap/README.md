# Demography and land-use overlap in H1

These pipelines measure how much of the variation in pollen-assemblage properties explained by human impact is shared between its demography and land-use representations. Demography and land use enter H1 as two separate focal groups next to climate and the protected structural control (time in spatial H1, dbMEMs in temporal H1). The results are supplementary; the single-proxy runs in `../human_proxies/` remain the main analysis and are read only.

## Runs

Each run is one row of `R/analyses/00_profiles/analysis_profiles.csv` with `configuration_reference == "human_proxy_h1_overlap"`:

| Pairing (`human_proxy`) | Demography | Land use | Role |
| --- | --- | --- | --- |
| `spd_kk10` | square-root SPD | KK10 land-use fraction | main |
| `hyde_3_5_population_kk10` | square-root HYDE 3.5 population density | KK10 land-use fraction | check |

- Both pairings use the common cohort (2,000–8,000 cal yr BP) and the SPD buffer for every proxy (KK10 at the SPD buffer, decision D14), with original (not detrended) proxies.
- Records, ages, response variables, and the climate block of every unit are those of the single-proxy runs, read from `analyses_h1/human_proxy_inputs`. The climate block is reused unchanged. Each proxy is only checked for non-finite or constant values; the proxies are not filtered against climate or against each other, because their shared variation is the quantity of interest.
- Spatial H1 (`01_time_control/`): one time-controlled HVarPart model per record. A record is fitted only when both proxies vary and the model with both proxies keeps at least five residual degrees of freedom; otherwise it gets an explicit status.
- Temporal H1 (`02_spatial_control/`): one model per continental group and 500-year age. dbMEMs are selected conditional on all focal groups with the thresholds of the single-proxy runs. Units where no dbMEM is selected (status `no_spatial_terms_selected`) are fitted without space, as three-group models. The status table of every unit, with its dbMEM selection status and selected dbMEMs, comes from `prepare_human_overlap_slice_status()`.
- Every run has its own store, `analyses_h1/human_proxy_overlap/<profile_id>`, and its own output folder, `Outputs/Tables/H1/Proxies/Overlap/<profile_id>/`.

## Fractions

With four groups, each model has 15 commonality fractions; temporal units fitted without space have three groups and 7 fractions. Their sum is checked against the total adjusted R² of the model, computed independently. The fractions are reduced to additive categories: the unique fractions of demography, land use, climate, and the structural control; the demography–land-use common fraction; the fractions shared by each proxy with climate; the fraction shared by both proxies and climate; and the human fractions shared with the structural control.

- `demography_marginal`, `land_use_marginal`: all fractions containing that proxy.
- `human_joint`: all fractions containing either proxy.
- `human_common`: all fractions containing both proxies.
- `overlap_share = human_common / human_joint`: missing when `human_joint <= 0`.

By the definition of commonality fractions, `human_joint` equals the adjusted R² of a model with the two proxies alone, and `human_common` equals the variation the two proxies explain in common in such models (adjusted R² of demography alone plus that of land use alone, minus that of both). The overlap share therefore depends only on the two proxies; climate and the structural control change only how the human-explained variation splits into the categories above.

Negative fractions are reported signed, without truncation, and counted.

## Summary

`03_summary/pipeline.R` (store `analyses_h1/human_proxy_overlap/summary`, tables in `Outputs/Tables/H1/Proxies/Overlap/Summary/`):

- record retention in spatial H1: records estimable in both single-proxy runs of the pairing but not in the overlap model are reported by continental group and status;
- means of every category per continental group and overall, with 95 % percentile bootstrap intervals of the mean (1,999 replicates, no refitting), and medians with the interquartile range of the unit values. Records are resampled within continental-group-by-region strata (data columns `region` and `climatezone`); continental-group-by-age units are resampled in moving blocks of three consecutive ages within continental groups. The overall `overlap_share` is a ratio of sums. When resampling cannot change a group (a group of one unit, or continental groups with no more ages than the block length), the bootstrap interval is left empty (`NA`);
- the same summaries for the units shared by the three main proxies in the single-proxy outcome table (`main_shared`: 580 records and 51 continental-group-by-age units, of which those estimable in the overlap model are summarised);
- the within-unit correlation of the two proxies;
- the fraction values of every continental-group-by-age unit for figures through time.

Each target that computes a reported table calls a tested function (`diagnose_human_overlap_run_retention()`, `prepare_human_overlap_record_categories()`, `summarise_human_overlap_continental_groups()`, `prepare_human_overlap_unit_values()`, `prepare_human_overlap_unit_record_sets()`, `summarise_human_overlap_proxy_correlation()`, `build_human_overlap_provenance()`); the remaining targets only import store values, fingerprint the input stores, or write the output files. Table files: `human_proxy_overlap__record_retention{,_summary}__time_control.csv`, `human_proxy_overlap__continental_group_summary__{time,space}_control.csv`, `human_proxy_overlap__continental_group_age_values__space_control.csv`, `human_proxy_overlap__proxy_correlation_summary.csv`, and `human_proxy_overlap__summary__provenance.csv`.

No outcome classes are assigned. The means are recommended for stacked-bar figures because they are additive across categories; the medians are not.

## Figure

`R/analyses/05_visualisations/h1/human_proxies/overlap_fractions.R` draws the mean total adjusted R² per continental group as horizontal bars, split into demography but not land use, shared by both proxies, land use but not demography, and other explained variation (`plot_human_proxy_overlap_fractions()`), for all estimable units and for the shared units. Continental groups are rows (all groups together on top, then the configured order), the columns are spatial and temporal H1, and the panel rows are the pairings. Output: `Outputs/Figures/H1/Proxies/Overlap/human_proxy_overlap__untruncated_commonality_fractions__{all_records,shared_records}.{png,pdf}`, two columns wide (`image_width_vec`) and `image_height_vec[["2row"]]` high. The figures are saved with the project helper `save_diagnostic_figure_formats()`, as are the other H1 proxy figures.

## Run

`00_run.R` runs the four overlap stores and then the summary with `run_target_pipeline()`. It expects the single-proxy pipelines (`../human_proxies/00_run.R`) to have been built.
