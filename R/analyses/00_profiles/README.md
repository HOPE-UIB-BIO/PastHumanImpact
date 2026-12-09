# Analysis profiles

`analysis_profiles.csv` lists only intentionally supported analysis variants.
Pipelines select the rows relevant to their scientific operation and may branch
over those rows. They must not construct an implicit Cartesian product of
proxies, predictor sets, spatial scales, or controls.

Add a profile when an existing scientific operation needs another supported
parameter or predictor variant. Add a pipeline only when the scientific
operation itself is new.

All enabled profiles are validated by `validate_analysis_profiles()` before a
model pipeline reads them. Canonical and sensitivity profiles use the same
schema but write to separate stores and output paths.

`pipeline_contracts.csv` documents the owner, external store, public targets,
and prerequisite runner for every target graph. Downstream code may import
only these public targets.

## Pollen-count filters

`pollen_count_filters.csv` lists the pollen-count filters of `filter_all_data()` (sample minimum `min_n_grains`, rarefaction target `target_n_grains`, and the sequence rules). Exactly one row is canonical (`target_150_min_25`: samples with more than 25 grains, sequences with more than half of their samples at 150 grains or more). Each sensitivity row (`target_300_min_150`) names the single-proxy H1 configuration reference and the inputs table folder of its stores.

The pollen, events, SPD, PAP, predictor, and single-proxy H1 inputs pipelines resolve their filter from the store they run in: the `script_profile` column of `pipeline_contracts.csv` holds the filter identifier, and the upstream stores are looked up by script and filter. Canonical stores keep their paths and their target values; a sensitivity filter writes every store under its own path (for example `data_preparation/pollen_target_300_min_150`). Single-proxy H1 run profiles of a sensitivity filter carry that filter's configuration reference, which selects its inputs store (`resolve_human_proxy_h1_inputs_store()`).

Decisions on the stricter filter (O. Mottl, 2026-12-09):

- `data_assembly_filtered` in the canonical pollen store now calls `filter_all_data()` with explicit arguments; this changed command is accepted, and the target rebuilds to an identical value.
- Canonical single-proxy H1 targets that read the profile file rebuild when this registry changes; this is accepted.
- `data_meta` from the canonical filter is kept for every filter.
