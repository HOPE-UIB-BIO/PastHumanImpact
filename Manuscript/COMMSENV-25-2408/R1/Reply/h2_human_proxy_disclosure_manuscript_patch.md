# Single-proxy H2: methods disclosure and generative-AI statement (manuscript patch)

This patch is kept separate from the live manuscript for author review.
It holds what the Supplementary Information must disclose about the temporal models of the three human proxies (square-root SPD, KK10 land-use fraction and HYDE 3.5 land use) and about the H2 runs fitted once per proxy, and a revised generative-AI statement.
The Supplementary Methods do not yet describe the single-proxy H2 runs; the paragraphs below are written to sit in that description when it is added.
Numbers are literal here; the section "Sources of the numbers" says where each comes from, and the `.qmd` version should read them from those files with inline R.

## Supplementary Methods

To follow the HGAM paragraph in "Equal temporal spacing of samples", which gives the sampler settings and acceptance criteria of the PAP models.

The group trends of the three human proxies used in the single-proxy H2 runs were estimated with one HGAM per proxy, continental group and climate zone, each with a global smooth of age (cubic regression spline, k = 8) and record-specific factor smooths (k = 3).
All three proxies contain exact zeros, so each model had a zero part that varied smoothly with age (k = 8): a hurdle-gamma model with a log link for square-root SPD and a zero-inflated beta model with a logit link for KK10 and HYDE 3.5 land use.
For square-root SPD and KK10, the zero part also contained a random intercept for each pollen record.
For HYDE 3.5 land use, this intercept was omitted, because many HYDE records are zero at every age and, in diagnostic refits of a pilot model, the record-level intercept in the zero part caused the leave-one-out criterion to fail.
The KK10 and HYDE models therefore differ in their zero part.

Sampling started from the settings of the PAP models, with all chains initialised randomly.
HYDE 3.5 land use models used a target acceptance rate of 0.99 and a maximum tree depth of 12 from the start.
Models that did not meet the acceptance criteria were refitted with a new, recorded random seed; square-root SPD and KK10 models for which this was not sufficient were refitted with a target acceptance rate of 0.99, a maximum tree depth of 12 and, for models that failed the $\hat{R}$ criterion, more iterations (up to 12,800 in total).
In total, 54 of the 90 human-proxy models were sampled with a target acceptance rate of 0.99 and a maximum tree depth of 12: all 30 HYDE 3.5 land use models, 18 of the 31 KK10 models and 6 of the 29 square-root SPD models.

Human-proxy models were accepted under the same criteria as the PAP models.
Of the 82 human-proxy models accepted, 9 (7 KK10 and 2 HYDE 3.5 land use models) were accepted only because transitions that reached the maximum tree depth were tolerated, and 31 had between one and five divergent transitions.

Eight models (six HYDE 3.5 land use, one KK10 and one square-root SPD model) did not meet the criteria after repeated refits: two failed the $\hat{R}$ criterion, five had between 7 and 19 divergent transitions, and one had a single divergent transition and failed the leave-one-out criterion.
Instead of discarding their groups, we checked the predicted group trends of these models without refitting, against one accepted reference model per proxy (Supplementary Table SX).
All eight trends were stable across chains (correlation of each chain's trend with the pooled trend at least 0.96) and, for the two models with earlier fits, across refits (correlation at least 0.999).
Six of the eight trends followed the observed mean of the records closely (Pearson's r between 0.90 and 0.998); the other two (HYDE 3.5 land use in North American polar and Oceanian temperate groups) are nearly constant, with a trend range smaller than the width of their 95% credible interval.
All eight models were therefore used, and every single-proxy H2 result was also computed without the groups whose predictor depends on one of them; for the groups shared by all three proxies, a group was left out when the model of any of the three proxies was one of the eight.

The m² response of H2 is computed only up to 8.5 cal ka BP.
The native-window HYDE 3.5 land use run therefore covers 0.5–8.5 cal ka BP, although HYDE 3.5 land use itself extends to 11.5 cal ka BP.

## Supplementary Results

To accompany the single-proxy H2 outcome table.

Two outcome classes depend on sensitivity choices.
In the native window, HYDE 3.5 land use shows climate dominance on all 30 estimable groups under the zero-truncated profile (human-minus-climate balance −0.13, 95% interval −0.28 to −0.0003), but no clear dominance under the exclude-negative profile (27 groups) and under all three profiles when the groups that depend on the accepted models are left out (24 groups under the zero-truncated profile; −0.08, −0.23 to 0.08).
In the main window (2.0–8.0 cal ka BP), square-root SPD shows climate dominance under every profile and group set except one: the exclude-negative profile on the shared groups without the accepted models (16 groups; −0.19, −0.36 to 0.02).
The KK10 classes and the remaining HYDE 3.5 land use and SPD classes do not change.

## Use of generative AI

Proposed replacement for the current section "Use of generative AI" in the Supplementary Methods.

Agentic engineering with generative AI (Claude Code, Anthropic) was used during the revision to write and run analysis code.
The authors made all analytical decisions and take full responsibility for the code, its quality and the results.

## Notes for the authors

- The sentence on the HYDE zero part rests on diagnostic refits of one pilot model (North America, Cold Dry Summer) that were run outside the model register; keep the claim qualitative or add those fits to the register.
- The PAP paragraph in `_sections/07-supplementary-methods.qmd` states the rule the evaluation pipeline applies to every temporal model, and the human-proxy paragraph above refers to it. In `general_model_config_table_2026-12-07.csv`, none of the 310 accepted PAP models reached the maximum tree depth and one (DCCA axis 1, Asia, Polar; initialised at zero) had a single divergent transition, so no PAP result changes.
- The PAP counts in the `.qmd` are read with inline R from `Outputs/Tables/Diagnostics/Temporal_models/temporal_models__acceptance_summary.csv`, written by `R/analyses/03_temporal_models/99_manual_checks/summarise_model_acceptance.R`.
- The AI statement is deliberately general and covers all AI-assisted coding in the revision. If generative AI was also used for text (for example the reviewer replies or the manuscript), add that in one clause.
- Add the model versions if the journal asks for them.
- "Supplementary Table SX" is the accepted-model diagnosis table; it still needs a table number and a caption.

## Sources of the numbers

- Model structure: `formula_text` and `family_key` columns of `general_model_config_table_2026-12-07.csv` in `Temporal_models/` of the external data storage; zero-part construction in `R/functions/modelling/configuration/build_zero_part_formula.R`.
- Sampler settings and counts (54 of 90; 30, 18 and 6; up to 12,800 iterations): columns `adapt_delta`, `max_treedepth`, `total_iterations` and `init` of the same table, restricted to eligible models of `sqrt_spd`, `kk10` and `hyde_3_5_land_use`; HYDE family settings in `R/analyses/03_temporal_models/02_configuration/pipeline.R` (`temporal_family_sampler_settings`).
- Acceptance rule: `R/functions/modelling/fitting/evaluate_brms_model.R`, called with `max_divergent_transitions = 5` and `tolerate_max_treedepth = TRUE` in `R/analyses/03_temporal_models/04_evaluation/pipeline.R`.
- 82 accepted models, 9 with tree-depth transitions, 31 with one to five divergent transitions, and the failure reasons of the eight others: columns `need_to_run`, `last_run_max_treedepth_transitions`, `last_run_divergent_transitions`, `last_run_rhat_test_pass` and `last_run_loo_test_pass` of the same table.
- Accepted models and their checks: `temporal_accepted_model_ids` in `R/analyses/03_temporal_models/05_predictions/pipeline.R`; values from `Outputs/Tables/Diagnostics/Temporal_models/human_proxy_predictors__accepted_model_diagnosis.csv` (columns `min_cor_chain_vs_full`, `min_cor_previous_attempt`, `cor_trend_vs_raw`, `trend_range`, `median_ci95_width`), written by `R/analyses/03_temporal_models/99_manual_checks/diagnose_accepted_human_proxy_models.R`.
- H2 windows and m² range: `Outputs/Tables/H2/Proxies/h2_human_proxies__windows.csv` and `response_window` in `R/analyses/04_h2_multidimensional_shifts/human_proxies/pipeline.R`.
- Outcome classes and intervals: `Outputs/Tables/H2/Proxies/h2_human_proxies__metrics.csv` (group sets `common_groups`, `common_groups_converged`, `all_estimable_groups`, `all_estimable_groups_converged`) and `h2_human_proxies__outcome_summary.csv`.
