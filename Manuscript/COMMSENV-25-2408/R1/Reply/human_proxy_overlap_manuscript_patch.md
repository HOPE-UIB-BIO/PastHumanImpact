# Overlap between demography and land-use proxies in H1 (manuscript patch)

This patch is kept separate from the live manuscript for author review.
It holds the Supplementary Methods, Supplementary Results, and figure caption for the analysis that measures how much of the human-explained variation in H1 is shared between a demography proxy and a land-use proxy, and one sentence for the Main Text.
The live manuscript does not yet describe the single-proxy design; the paragraphs below are written to sit in that description when it is added.
Numbers are literal here; the section "Sources of the numbers" says where each comes from, and the `.qmd` version should read them from those files with inline R.

## Main Text

To follow the sentence that introduces the single-proxy H1 results.

Demography and land-use proxies carried partly different signals: in spatial H1, the variation shared by square-root SPD and KK10 was about a fifth of all human-explained variation (22 %; Supplementary Fig. SX).

## Supplementary Methods

New subsection under "Result-validation analyses", after the single-proxy H1 runs are described.

### Overlap between demography and land-use proxies

The main H1 models contain one human proxy each.
To test whether a demography proxy and a land-use proxy carry the same human signal, we refitted H1 with both proxies as separate predictor groups, next to climate and the structural control (time in spatial H1, spatial eigenvectors in temporal H1).
We used two pairings: square-root SPD with KK10 land use [@main-ref-57; @new-ref-kk10], and square-root HYDE 3.5 population density [@new-ref-hyde35] with KK10 land use.
All proxies were taken at the SPD neighbourhood, without age detrending, on the common cohort (2.0–8.0 cal ka BP).
Sequences, ages, response variables, and the climate predictors of each analytical unit were those of the single-proxy runs.
Each proxy was only checked for missing or constant values; the two proxies were not screened against each other, because their shared variation is the quantity of interest.
In spatial H1, a sequence was fitted only when both proxies varied and the model kept at least five residual degrees of freedom.
In temporal H1, spatial eigenvectors were selected conditional on all three predictor groups; continental-group–age units without a selected eigenvector were fitted without the spatial group.

With four predictor groups, hierarchical variation partitioning gives 15 commonality fractions per model (7 for temporal units fitted without the spatial group); their sum equals the model's total adjusted R², which we checked against an independent fit of every model.
We summarised the fractions as the variation explained by demography but not land use, by land use but not demography, and by both (the common human fraction); each of these includes the variation the proxy shares with climate and the structural control.
The overlap share is the common human fraction divided by all variation that involves either proxy (the joint human fraction).
By the definition of commonality fractions, the joint human fraction equals the adjusted R² of a model with the two proxies alone, and the common human fraction equals the variation the two proxies explain in common; the overlap share therefore depends only on the two proxies, and climate and the structural control change only how the human-explained variation splits into the parts above.
Negative fractions were kept with their sign.
We report means per continental group and overall, with the overlap share as a ratio of summed fractions.
Their 95 % intervals are percentile bootstrap intervals (1,999 replicates) of the summaries, without refitting: sequences were resampled within continental-group-by-region strata, and continental-group–age units in moving blocks of three consecutive ages within continental groups.
These intervals describe the uncertainty of the summaries, not of the fractions of single models.

## Supplementary Results

To follow the single-proxy H1 results in "Result validation".

The overlap model with SPD and KK10 was fitted for 1,132 sequences; 16 sequences that were estimable in both single-proxy runs fell below the residual-degrees-of-freedom minimum once both proxies were in the model.
The HYDE 3.5 population and KK10 model was fitted for 1,111 sequences; 15 sequences estimable in both single-proxy runs were lost.
All 65 continental-group–age units were fitted for both pairings; no spatial eigenvector was selected in 24 units with SPD and KK10 and in 26 units with HYDE 3.5 population and KK10.

In spatial H1, SPD and KK10 jointly explained 0.34 (95 % interval 0.33–0.35) of a total adjusted R² of 0.46, but only 0.077 (0.069–0.084) was common to both, an overlap share of 22 % (20–25 %) (Supplementary Fig. SX).
The overlap was lowest in Europe (9 %, 6–13 %) and Asia (11 %, 4–17 %) and highest in Oceania (45 %, 31–58 %; 32 sequences) and North America (31 %, 28–34 %).
Most of the human-explained variation was shared with time: 0.21 (0.20–0.22) of the 0.34.
The unique fraction of SPD, shared with no other predictor group, was small (mean 0.021, median 0.001) and smaller than that of KK10 (0.059).
In temporal H1, both proxies together explained little (0.027 of 0.17), and the overlap share was 6 % (1–12 %).

HYDE 3.5 population and KK10 overlapped more: 40 % (37–42 %) in spatial H1 and 7 % (−1 to 10 %) in temporal H1.
The two proxies followed each other closely within sequences (median correlation 0.96, against 0.55 for SPD and KK10), consistent with both being built largely from the same historical population estimates [@new-ref-kk10; @main-ref-58].
This pairing therefore checks the method rather than providing a second, independent measure of demography.
Its overlap share stayed well below the near-complete overlap expected for two proxies of nearly the same population signal; we have not identified why, so we do not use it as a reference value for the SPD and KK10 share.

On the units shared by the three main proxies (573 sequences and 51 continental-group–age units), the overlap share of SPD and KK10 was 12 % (9–15 %) in spatial H1 and 7 % (2–16 %) in temporal H1.
The common fraction was negative in 388 of the 1,132 sequences, mostly where SPD and KK10 ran in opposite directions within the sequence: in 190 of the 296 sequences with a negative within-sequence correlation of the two proxies, against 198 of the 836 with a positive correlation.
In these sequences each proxy suppresses part of the variation explained by the other, which lowers the overlap share and is a further sign that the two proxies carry different signals.

## Supplementary figure caption

**Supplementary Fig. SX | Overlap between demography and land-use proxies in H1.**
Mean adjusted R² of the H1 models with a demography proxy and a land-use proxy as separate predictor groups, per continental group and overall, on the common cohort (2.0–8.0 cal ka BP).
Bars are split into variation explained by demography but not land use (dark), by both proxies (medium), by land use but not demography (light), and by climate and the structural control without either proxy (grey); each human part includes variation shared with climate and the structural control.
Each row is a continental group, with all continental groups together at the top.
Columns: spatial H1 (one model per sequence, controlled for time) and temporal H1 (one model per continental group and age, controlled for space), each with its own axis.
Panel rows: square-root SPD with KK10 land use, and square-root HYDE 3.5 population density with KK10 land use.
Labels give the overlap share (common over joint human fraction) and the number of sequences or continental-group–age units.
Negative parts are drawn left of zero.

## Notes for the authors

- The common population basis was checked against the source papers. KK10 population estimates "are based primarily on McEvedy and Jones (1978)" from 1000 BC onward, and before 3 ka they follow the global population simulated by GLUES (Kaplan et al. 2011, Methods). HYDE 3.2 pre-1950 estimates "were largely taken from McEvedy and Jones (1978), Livi-Bacci (2007), and Maddison (2001)" (`main-ref-58`, section 2.1). The HYDE 3.5 release describes its population only as "updated historical population estimates", so the shared basis is documented for HYDE 3.2; HYDE 3.5 is a later update of the same database. Within the common cohort, the KK10 population before 3 ka therefore comes from a model, not from historical estimates.
- HYDE 3.5 has no peer-reviewed description yet: its readme (March 2025) gives "Klein Goldewijk, Beusen, Vander Linden, Doelman 2025, Earth System Science Data (in prep)". Cite the dataset (`new-ref-hyde35`) and, for the method, the HYDE 3.2 paper (`main-ref-58`); replace the dataset citation with the paper when it appears.
- The figure exists in two versions: all estimable sequences (`...__all_records`, recommended for the Supplementary Information because the shared set has cells with two sequences or units) and sequences shared by the three main proxies (`...__shared_records`). The Main Text value ("about a fifth", 22 %) is the all-sequences value; on the shared sequences it is 12 %.
- The temporal intervals of the HYDE pairing include negative overlap shares; the temporal means per continental group rest on 13 ages each, so do not interpret them individually.
- "Supplementary Fig. SX" needs a number when the Supplementary Information is reassembled.
- The HYDE 3.5 population and KK10 pairing was expected to overlap almost completely (issue #349) but reached 40 %. In spatial H1, the share rose with the within-sequence correlation of the two proxies, from 28 % (r ≤ 0.90, 265 sequences) through 40 % (0.90 < r ≤ 0.97, 496) and 51 % (0.97 < r ≤ 0.99, 314) to 58 % (r > 0.99, 36). The cause of the shortfall is not known, so the HYDE pairing is not used as a benchmark, and the Main Text reports the SPD and KK10 share on its own. A positive control is planned as a follow-up (issue #381); because the overlap share depends only on the two proxies (Supplementary Methods), it can use models with the two proxies alone.
- The design choices of this analysis (pairings, df minimum, bootstrap strata) were made by the authors; the code and this draft were written with generative AI and should be covered by the AI statement. The reading of the negative common fractions as suppression between proxies that run in opposite directions was proposed in an AI-assisted review of the analysis, so it counts as AI-assisted interpretation.

## Sources of the numbers

All tables are in `Outputs/Tables/H1/Proxies/Overlap/`, written by the pipelines in `R/analyses/02_h1_spatiotemporal_hvarpart/human_proxy_overlap/`. The data column `region` holds the continental group and `climatezone` the region.

- Sequences fitted and lost (1,132 and 16; 1,111 and 15): `Summary/human_proxy_overlap__record_retention_summary__time_control.csv`, region `all`, classes `estimable_in_all_models` and `dropped_by_overlap_model`.
- Fitted temporal units (65) and units without a selected eigenvector (24 and 26): column `status` of `model_status__space_control.csv` in each `time_slice_...` run folder (`no_spatial_terms_selected`).
- Sum check: `commonality_total_check__*.csv` of each run folder (all rows `passed`).
- Spatial means and intervals (0.34, 0.46, 0.077, 22 %, also in the Main Text; 0.21, unique fractions 0.021 and 0.059; HYDE 40 %): `Summary/human_proxy_overlap__continental_group_summary__time_control.csv`, record set `all_estimable`, region `all`, quantities `human_joint`, `total_fraction`, `human_common`, `overlap_share`, `human_structure`, `demography_unique`, `land_use_unique`; overlap shares per continental group from the same file and quantity.
- The common fraction negative in 388 of 1,132 sequences: column `n_negative` of `human_common` in the same file.
- The split of the negative common fractions by the sign of the within-sequence correlation (190 of 296; 198 of 836): join `human_proxy_overlap__fraction_categories__time_control.csv` (column `human_common`) and `human_proxy_overlap__proxy_correlation__time_control.csv` (column `correlation`) by `dataset_id` in the SPD and KK10 run folder `within_dataset_spd_kk10_overlap_spd_buffer_common_cohort_time_control/`.
- HYDE 3.5 population and KK10 overlap share by within-sequence correlation (28 %, 40 %, 51 %, 58 %; 265, 496, 314, 36 sequences): join `human_proxy_overlap__fraction_categories__time_control.csv` and `human_proxy_overlap__proxy_correlation__time_control.csv` by `dataset_id` in the run folder `within_dataset_hyde_3_5_population_kk10_overlap_spd_buffer_common_cohort_time_control/`, bin `correlation` at 0.90, 0.97 and 0.99 (bins closed on the right), and divide the sum of `human_common` by the sum of `human_joint` in each bin.
- Temporal means and intervals (0.027, 0.17, 6 %; HYDE 7 %): `Summary/human_proxy_overlap__continental_group_summary__space_control.csv`, record set `all_estimable`, region `all`.
- Shared-set values (573, 51; 12 % and 7 %): the same two files, record set `main_shared`.
- Correlations (0.96, 0.55): `Summary/human_proxy_overlap__proxy_correlation_summary.csv`, region `all`, column `median`.
- Figure: `Outputs/Figures/H1/Proxies/Overlap/human_proxy_overlap__untruncated_commonality_fractions__all_records.png`, from `R/analyses/05_visualisations/h1/human_proxies/overlap_fractions.R`.

## References to add

Verified on 2026-12-09 against the article PDF and the DataCite record of the dataset.

- `new-ref-kk10`: Kaplan, J. O., Krumhardt, K. M., Ellis, E. C., Ruddiman, W. F., Lemmen, C. & Klein Goldewijk, K. Holocene carbon emissions as a result of anthropogenic land cover change. The Holocene 21, 775–791 (2011) doi:10.1177/0959683610386983.
- `new-ref-hyde35`: Klein Goldewijk, K. HYDE data for the Global Carbon Budget (2025), version 1.0. Utrecht University – Yoda (2025) doi:10.24416/UU01-F45D44.
