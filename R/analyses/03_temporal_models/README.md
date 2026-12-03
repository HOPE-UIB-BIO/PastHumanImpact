# Protected temporal-model lifecycle

The temporal models are expensive persistent artifacts, not ordinary ephemeral
targets. The normal pipeline audits and reuses them. Fitting requires both a
current lifecycle need and a unique, definition-bound request in
`general_model_run_requests.csv`.

Each model's input data are hashed separately (`compute_temporal_model_input_hashes()`). When the data of a model change, the configuration stage sets `need_to_run` for that model and resets its evaluation and prediction flags, but keeps its saved configuration row (`resolve_temporal_model_input_changes()`). This keeps the tuned sampler settings and seeds, and also the data-derived fields (age-scaling constants, record counts, eligibility), which are not yet refreshed from the new data. Models whose data are unchanged keep their fits. A saved whole-file input hash that equals the hash of the current input file is replaced by the per-model hash without flagging the model, so a configuration run that converts saved whole-file hashes must use the input file the models were fitted on.

The input and configuration stages resolve the newest dated input data, specification, and lifecycle files on every run (`path_*_latest` targets). A file target alone keeps the path it first resolved, so without these targets a newer input file or lifecycle table written by the fitting stage would be ignored. Every stage that loads a result from an earlier stage's store depends on a `fingerprint_*` target of that store, so a changed input, configuration, or prediction set reaches the later stages.

The `init` column of the lifecycle table sets the starting values of the chains: `"random"` (the `brms` default) or `"zero"` (all unconstrained parameters start at zero). Lifecycle tables without the column are read as `"random"`. `init` is part of the definition hash, so changing it needs a new run request. The evaluation stage (`04_evaluation/pipeline.R`) tolerates up to `max_divergent_transitions` divergent transitions when the R-hat check passes and the LOO check passes; more divergences, any divergence with a failed or missing LOO check, an R-hat failure, or any maximum-tree-depth hit request a refit.

An empty request ledger authorizes zero fits. A request is consumed as soon as
its `fit_started` event is written, so failures and interruptions require a new
request ID. Evaluation and prediction may continue automatically after an
authorized fit succeeds.
