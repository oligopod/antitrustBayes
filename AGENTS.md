# Working in antitrustBayes

## Start with the current task

- Routine implementation may be performed directly on `main`, the maintained default branch. The `refactor` migration is integrated; do not recreate that branch. Start any necessary isolated task branch from `main`.

- Read [the documentation index](doc/README.md), then only the topic documents
  needed for the requested change. It owns the current operational agenda;
  historical plans and session checkpoints are evidence, not instructions to resume.
- Check `git status --short` before editing and preserve unrelated work.
- Use `DESCRIPTION`, current R/Stan source, help pages, and tests to establish
  implemented behavior. Use dated result reports for executed evidence. A proposed
  interface or a passing algebra check does not establish statistical recovery.
- Update the index when a task changes a recorded status or validation route;
  link detailed evidence rather than copying it into another status document.

## Repository and package boundaries

- `R/` owns estimation, posterior reconstruction, evidence, and policy draw plans;
  `inst/stan/` owns the four Stan kernels; `man/` contains generated help.
- `tests/testthat/` holds routine regressions. `doc/` contains mathematical
  contracts, research runners, compact evidence, and historical checkpoints.
- `antitrust` owns structural models and common counterfactual machinery;
  `coordination` supplies fringe/Stackelberg models. Do not duplicate their
  equilibrium solvers here or add a dependency on downstream applications.
- Read dependency minima in `DESCRIPTION` and the selected QA tier in
  `.github/workflows/qa.yml`; an installed package can differ from this checkout.
  Select a compatible R library explicitly before running integration checks.

## Choose proportionate verification

- Run commands from the repository root. Use `testthat::test_local(filter = ...)`
  for development-source checks of the behavior changed; see the index for
  commands and dependency preflight. Run the ordinary suite for broad changes.
- Keep opt-in Stan sampling, fixture checks, known-truth recovery, and large
  research benchmarks separate. Do not run HMC for documentation-only edits.
- The enterprise 124-task runner is archived RStan infrastructure; use the
  current CmdStanR validation entrypoint, and do not treat fixture checks as HMC.
- New tests should detect a named economic, numerical, API, or downstream failure.
  Prefer independent identities and small fixtures over implementation mirrors.

## Preserve scientific and execution evidence

- Keep demand/supply equations, likelihoods, priors, pooling, role support,
  normalization, and solver/sampler settings fixed during performance work
  unless the task explicitly changes them. Label separate experiments.
- Preserve failed/incomplete fits and unavailable evidence. Do not normalize
  model probabilities over successful positive-prior candidates only.
- Reuse compatible saved fits and fixed posterior draw plans when valid;
  verify source, prior, data, and draw provenance before avoiding a refit.
- Save long-run scripts, manifests, and completed-fit checkpoints in durable
  ignored workspace locations. `/tmp` session paths in old reports may be gone.
  Track compact evidence and reports, not raw fits, libraries, or native objects.
- Leave historical result bodies intact when clarifying status; use dated
  banners and links. Do not infer completion from an old running-session log.

## oligopod dependency versioning

- When a change to `antitrust` affects its public interface or behavior that
  downstream packages rely on, increment its development version in
  `DESCRIPTION` in the same commit. Reusing a version can cause R-universe
  to install a stale binary that still satisfies the version requirement.
- For each affected package, set the minimum `antitrust` version in
  `DESCRIPTION` to the first version that provides the required behavior.
  Use version floors for ordinary work. Update installer minima when needed.
- Before interpreting integration failures, verify the installed version,
  library path, and source revision or build provenance. Rebuild stale
  dependencies and rerun the affected checks before changing model code
  or test tolerances.

## Shared ioverse practices

### Issues and review

- Use [oligopod/ioverse issues](https://github.com/oligopod/ioverse/issues)
  for cross-package work, unresolved model limitations and decisions that
  future maintainers will need. Search first. Link the affected repositories,
  reproducer or evidence, decision rationale and completion criteria.
  Record the resolving commit and checks on the issue.
- Routine documentation, maintenance and straightforward fixes may go
  directly to the maintained branch. For substantive changes to equilibrium
  solvers, welfare calculations, estimation, mathematical derivations or
  shared APIs, use a short-lived branch and a pull request, even for a
  small diff. Link related issues with the full repository and issue number.
- Before merging those changes, have an independent AI reviewer examine
  the diff, assumptions, equations, edge cases and downstream effects.
  Ask for an independent calculation or counterexample where feasible.
  Record findings, responses and test evidence in the pull request.
  Resolve material findings and verify relevant checks before merging.

### Requirements for every new model

- **Inheritance.** Inspect existing model classes in the package and its
  dependencies, including `antitrust`. Inherit from the closest compatible
  class and override methods where the economics differ. If no class fits,
  name the closest candidate in the model documentation and explain which
  assumption or data requirement rules it out.
- **Operations.** Check the shared API and comparable models in the package.
  Implement or inherit every applicable operation, including entry, exit,
  quality or mean-value changes, product combinations, mergers and other
  ownership changes, cost and capacity changes, and combined and sequential
  counterfactuals. Cover fitting, simulation, equilibrium checks, standard
  results, welfare and comparisons. Include all applicable package-specific
  operations, such as tariffs, quotas and policy accounting in `trade`.
- **Coercion in both directions.** For every other model in the package,
  assess new-to-existing and existing-to-new conversions separately.
  Implement each economically valid direction through the package's public
  API. Reuse `model_transition()` and `respecify()` where applicable. Require
  any additional inputs explicitly. Document what each conversion preserves,
  recomputes or discards. Never silently recalibrate.
  Conversions between two existing models are exempt from these requirements
  unless the user explicitly requests them. Editing an existing model does
  not make it a new model.
- **Verification.** Test public calls on small markets, including inherited
  methods and both conversion directions. Check economic outcomes and
  preserved quantities. Test round trips where conversion is lossless.
  Document why any operation or direction is infeasible and test that
  unsupported requests fail clearly. Report the parent choice, operation
  coverage, conversion directions, exceptions and test results in the PR
  or final report. Flag any feasible but missing capability as unfinished.
- **Lean verification.** For every new model, check whether existing Lean
  theorems cover its key mathematical claims under the model's assumptions.
  Cite applicable theorems and explain why they apply. Add or extend proofs
  in `oligopod/ioverse` for uncovered results the model relies on, such as
  equilibrium margin conditions, welfare identities or conversion invariants.
  Pair each result with an independent numerical check of the R implementation.
  For new or changed proofs, update `lean/Audit.lean` and `lean/Evidence.md`
  as needed and run `bash check.sh` from `lean/`. Report what was proved,
  what remains unverified and, if no new proof is needed, why.

### Scientific checks

- Add a permanent regression test for every confirmed economic bug.
  Reproduce the failure before the fix and demonstrate the corrected
  result against an independent identity, benchmark or invariant. Put
  package-specific tests in the owning repository and cross-package
  scenarios in ioverse. Report what ran, including skips and limitations.
- Use low-resource antitrustBayes checks by default. Prefer small fixtures,
  supplied parameters and fixed draws. Match draws by ID across scenarios.
  Reserve Stan compilation, sampling and expensive recovery experiments
  for explicitly requested work or designated extended runs.

### Routine checks and breaking releases

- Run focused tests locally. Use the Linux fast suite for ordinary changes
  and R-universe for platform coverage. Keep extended tests weekly or
  manual.
- Use dependency version floors in DESCRIPTION. Avoid routine pin updates
  or commits in unaffected repositories. Check the published version and
  source revision of each changed package.
- Reserve exact release inputs, staged publication and archive snapshots
  for breaking changes that require coordinated updates. Follow the
  [release procedure](https://github.com/oligopod/ioverse/blob/main/ci/release/README.md)
  and verify each upstream stage before promoting dependents. Defer GitHub
  Releases until CRAN publication.
