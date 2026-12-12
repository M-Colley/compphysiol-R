# compphysiol (development version)

# compphysiol 0.5.7

* Fixed simulation and estimation failing with "package 'xml2' is required"
  when the suggested package xml2 of units is not installed. Custom units are
  now recognised without reading the udunits database.
* Breaking: direct simulation with `time` now has a `start` argument and
  integrates from it, as experiments do. It defaults to zero in the unit mode of
  `time`, so doses before the first output time are no longer silently dropped.
  Initial conditions now apply at the start rather than at the first output
  time; pass `start` to keep the previous behaviour for later first times.
  Output times and doses before the start are an error.
* Fixed rxode2 simulation applying initial conditions at time zero instead of
  at a positive simulation or experiment start. Explicit model time `t` and
  time-dependent parameters are evaluated at absolute time, and negative starts
  no longer trigger an rxode2 initialization warning.
* Fixed simulation of experiment collections whose observables have different
  units across experiments; values are combined into mixed units regardless of
  experiment order.
* Faster simulation of large experiment collections: per-experiment result
  tables are combined column by column, so the cost grows linearly instead of
  quadratically with the number of experiments.
* Fixed parametrized initial values ignoring parameter overrides in lowered
  models and in batched rxode2 simulation of experiments.
* Faster simulation of experiments with time-dependent parameters.
* Faster simulation and estimation with parameter overrides: merging experiment
  or runtime parameters into the model defaults no longer revalidates the whole
  parameter list once per override.

# compphysiol 0.5.6

* Initial CRAN submission.
* Added examples for `estimate()`, `to_nlmixr2()` and `from_nlmixr2()`; the
  `to_nlmixr2()` example is now self-contained.
* Unit shorthand such as `5 [mg]` is now accepted wherever a unit-bearing value
  can be passed, including `interpolate()`, `attach_observation_values()`, the
  `value` argument of `parameters()` and the parameter modification functions,
  additional columns of `observation_schedule()` and `observation_data()`, and
  parameter lists passed to `simulate()`.
* Fixed `parameters(name = , value = )` failing for more than one parameter
  when no `unit` was given.
* Estimation with the optim engine and the default (non-compiled) deSolve
  backend now lowers a compartment model to an ODE model once, instead of
  preparing it again for every objective evaluation.
* Fixed optim estimation with `deSolve_engine(compiled = TRUE)` failing for
  experiments containing infusions.
* Simulating or estimating with experiments now warns when the model defines
  dosing but an experiment does not specify any, because model dosing is not
  used for experiments. Use `dosing = dosing()` to state an experiment without
  doses deliberately.
* `make_depot()` is now exported. It requires a wired model and gives an
  informative error when an infusion's molecule or compartment is unresolved.

# compphysiol 0.5.5

* Added generalized estimation API for nlmixr2, supporting SAEM, likelihood evaluation methods, and correlated random effects.
* Unified transport and reaction shorthand under `scheme`; reaction `formula` is deprecated. Transports accept compartment schemes with a separate molecule or molecule-qualified compartments.

# compphysiol 0.5.4

* Fixed unit checks for source transports.
* Fixed state indexing in equations used by observables.
* Fixed observation-time matching on unit-aware simulation grids.
* Fixed coincident infusion events being averaged instead of added.
* Added support for logical `NA` compartment volumes.

# compphysiol 0.5.3

* Fixed a constructor forwarding bug
* Included logit-normal parameters and CV% parametrization for lognormal parameters
* Extended population modelling vignette by including prediction intervals
* Added "passive exchange" concept for common PK transports
* added a simulate help topic for improved discoverability

# compphysiol 0.5.2

* ODE solver options moved to `deSolve_engine(...)`, shared by simulation
  and `optim_engine(simulation = ...)` estimation. 
* Added `dosing_sets()` and scalar broadcasting of dosing schedules and parameter sets across experiments.
* Added parameter deletion via named `NULL` values in `overlay_parameter()`.
* Added `remove_*()` functions and `x[i] <- NULL` syntax for local component deletion.
* Removed experimental (singular) `compphysiol_transport` class: `as.list.compphysiol_transports()` 
  now creates a list of lists instead of a list of `compphysiol_transport` objects.

# compphysiol 0.5.1

* Introduced "rate type" concept for reactions and transports for improved clarity
* Introduced keyword "t" for current time in equations
* Support time-dependent continuous covariates

# compphysiol 0.5.0

* Implemented mixed-effect model estimation via `nlmixr2`; currently only 
  for uncorrelated random effects and FOCE with interaction.
* Introduced parameter uncertainty into the normalized estimation results, 
  calculated via the observed Fisher information + multivariate Delta method.
* Redesigned storage of simulation results for multiple experiments from list- 
  to data frame-like 
* Breaking change of the `compphysiol_experiments` class, simplifying responsibilities
* Introduced a unifying model/experiment modification vocabulary
* Expanded `parameter_specs()` construction.
* New `observations()` extractor and experiment naming/printing improvements.
* Estimation-result API/layout changes, including `fitted()` behavior.
* New population-modelling vignette.

# compphysiol 0.4.4

* Optimization methods now validate that effective parameter bounds are
  supported, and fitted coordinates and back-transformed values are checked
  before results are constructed.
* Implemented `rxode2`-based simulation
* Implemented several performance optimizations during repeated ODE solves 
  (either during simulation of a virtual population or during estimation),
  using repeated parameter schema/dosing/observation schedules/data whenever possible.
* Updated the simulation and estimation benchmark accordingly.

# compphysiol 0.4.3

* Added engine-neutral `EstimationProblem` specifications and `estimate()` with
  a `stats::optim()` engine, explicit parameter bounds and transformations,
  compositional observation-error models, unit-aware likelihood evaluation,
  and deterministic compartment, process, ODE, and compiled ODE model support.
  `statistical_model()` describes the underlying distributional assumptions.
* Added `sample_population()` and `sample_observations()` methods for creating 
  virtual populations. Correlations between parameters are supported during sampling.

# compphysiol 0.4.2

* `SimulationResult$observables` now uses the long-format `ObservationData`
  representation (`time`, `observable`, `value`, and optional `rep`); use
  `as_observables_wide()` for one unit-aware column per observable, or
  `as_observables_long()` for the long table.
* ODE simulation accepts `experiment =` as an alternative to `time`/`parameters`,
  including collections, sparse observation schedules, observation data, and
  experiment-specific dosing. Compiled models reuse their structure with
  runtime event schedules.

# compphysiol 0.4.1

* introduced a `CompiledOdeModel` class for more efficient repeated simulations, for example in parmeter estimation workflows, using deSolve's C interface
* better handling of large state or event counts in stochastic or hybrid simulations and numerically negative hybrid simulation propensities
* improved generation of ODE right-hand side expressions in `OdeModel` class
* fixed expression reconstruction bug for compound reaction rates

# compphysiol 0.4.0

* refactored and extended the package-internal model representations:
    * introduced a `ProcessModel` class which flattens `CompartmentModel` molecule-in-compartment pairs into states and transports/reactions into processes
    * added a `StochasticModel` representation that can be solved via SSA or a hybrid algorithm
    * the analytical simulation pathway uses an `AnalyticalModel` class now
* promoted `simulate()` to the main interface for simulation of all of the above models returning `SimulationResult` objects; older `to_ode()` and `to_analytical()` have been removed.
* better error handling for incomplete model specifications
* consolidate the function index by un-exporting package functions that are still under development

# compphysiol 0.3.7

* added recursive parameter definitions
* improved `print.OdeModel` unit handling

# compphysiol 0.3.6

* introduced an `OdeModel` class as an intermediate between `CompartmentModel` and deSolve-exported models, in particular for more efficient repeated simulations with varied parameters
* added support for custom base units, e.g. `"cell"`, via a session-persistent unit registry
* at dosing times, `SimulationResults` now contains post-dose instead of pre-dose values to better match standards in pharmacometrics

# compphysiol 0.3.5

* introduced parametrized initial conditions
* enhanced compartment volume handling (vectorized parametrized volumes)

# compphysiol 0.3.4

* introduced a high-level `simulate()` function, returning a `SimulationOutput` object
* added a vignette for a model definition-simulate-ggplot workflow with units
* added a `with_units()` helper supporting the units DSL

# compphysiol 0.3.3

* added cross-compartment reactions (e.g., receptor-ligand interaction) 
* introduced a reaction minilanguage (`scheme = "A+B -> C"`), complementing the programmatic specification via `input`/`output`.

# compphysiol 0.3.2

* documentation update, including a glossary
* unexported development features relating to physiology and drug data concepts

# compphysiol 0.3.1

* Updated authoring information and documentation.

# compphysiol 0.3.0

## Major refactor

* Split model structure more explicitly into compartments, molecules, transports, reactions, equations, observables, parameters, and dosing.
* Replaced the old flow concept with transports for movement between compartments and reactions for molecular transformations.
* Added reaction support to ODE export, including stoichiometry, synthesis/degradation, equations in reaction rates, and concentration-state reaction systems.
* Clarified ODE state handling: amount states are preferred when possible, with concentration states supported for reaction-only systems without volumes.
* Implemented unit checks for reaction rates using the concentration/time convention.
* Simplified `mergeModels()` to overlay-mode merging; copy/renaming workflows are left for future helpers.
* Created a modelling glossary.

# compphysiol 0.2.1

## Enhancements

* Minilanguage for units implemented: `name=value[unit]`.
* Uniformized behavior of `add_*` wrappers and removed code duplication.
* Now possible to specify output units when generating ODEs.

# compphysiol 0.2.0

## Initial release

* First public release.
* Working S3 framework for `CompartmentModel`s and related classes.
* PBPK workflows not yet finished.
