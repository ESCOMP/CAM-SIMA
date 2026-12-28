# CAM-SIMA and atmospheric_physics AI agent guidance

This file applies to work in **CAM-SIMA** ("host model") and **atmospheric_physics** (CCPP-compliant physics schemes, submoduled at `src/physics/ncar_ccpp`). atmospheric_physics is submoduled into CAM-SIMA but must remain portable: it contains the science codebase for physics parameterizations and is also shared with **CAM**, the production atmospheric component of CESM.

Full conversion and usage documentation is hosted at https://escomp.github.io/CAM-SIMA-docs/ (separate `CAM-SIMA-docs` repo; not checked out alongside the code). Scheme-side conventions and portability rules live in atmospheric_physics' own `AGENTS.md` (at `src/physics/ncar_ccpp/AGENTS.md` when checked out).

## If you remember nothing else

1. **Never hand-edit generated files.** Modify the generator inputs instead (see [the table below](#auto-generated-code-by-the-cam-sima-host-model-or-ccpp-framework)).
2. **Code under `src/physics/ncar_ccpp` stays portable:** no host-model `use` statements in schemes.
3. **Every PR states its answer impact.** The default for ports, refactors, and cleanups is bit-for-bit: do not reorder floating-point arithmetic, change parenthesization, or "simplify" expressions as a side effect of other work.
4. **Full builds and regression tests run only on NCAR clusters** (Derecho/Izumi). Verify with unit tests and hand off, unless the user explicitly authorizes and requests running them.

## Boundary between CAM-SIMA host model and atmospheric_physics (portable CCPP physics)

The **CAM-SIMA host model**:
- Located at `ESCOMP/CAM-SIMA`. The default branch is `development`. The `main` branch is empty and only contains a README to prevent users from inadvertently checking out unsupported development code.
- Provides infrastructure, coupling, dynamical cores, and I/O.
- Interfaces with CIME, ESMF, CMEPS/NUOPC, PIO, MPI, CESM_share (`shr_*`), and provides CAM-specific utilities like `cam_abortutils`, `cam_history`, etc.
- **Uses flat arrays, not chunks:** CAM-SIMA dropped CAM's chunking (`begchunk:endchunk`, `lchnk`, `ppgrid::pcols`) in favor of flat `(columns_on_task, pver)` arrays from `physics_grid`. `src/physics/utils/ppgrid.F90` exists only for backwards compatibility with legacy `to_be_ccppized/` code.
- Provides CCPP metadata via the registry (`src/data/registry.xml`) and host-side `.meta` files. Host code that populates a registry variable at runtime (e.g., `src/control/cam_comp.F90`, `src/physics/utils/gravity_wave_drag_ridge_read.F90`) must call `phys_vars_init_check::mark_as_initialized(standard_name)`, or the run will abort during initialization checks.

The **atmospheric_physics** portable CCPP physics:
- Located at `ESCOMP/atmospheric_physics` (default branch `main`) and checked out at `src/physics/ncar_ccpp`.
- Contains CCPP-compliant, portable physics parameterizations intended to work with any CCPP-enabled host model. Host quantities arrive as subroutine arguments threaded through via CCPP standard names, not via host `use` statements.
- Allowed `use` modules (including `ccpp_scheme_utils`), exceptions (`schemes/sima_diagnostics/` and SIMA-only chemistry/aerosol `tracer_data` schemes), standard-name rules, and scheme exemplars are documented in `src/physics/ncar_ccpp/AGENTS.md` and `src/physics/ncar_ccpp/doc/Code-style.md` (the latter applies to CAM-SIMA host Fortran as well).

### Host vs. physics quick reference

| Convention | CAM-SIMA (host) | atmospheric_physics (physics) |
|-|-|-|
| Real kind | `r8` from `shr_kind_mod` | `kind_phys` from `ccpp_kinds` |
| Error handling / abort | `cam_abortutils::endrun` (`call endrun(msg)`) | Set `errmsg`/`errflg` (or `errcode`) and return; never abort |
| Constituent lookup | `cam_constituents::const_get_index` | `ccpp_scheme_utils::ccpp_constituent_index` |
| Physical constants | `physconst` module | Passed as arguments via CCPP standard names |
| History output | `cam_history::history_add_field` / `history_out_field` | Dedicated `schemes/sima_diagnostics/*` (see atmos_phys `AGENTS.md` for exceptions) |
| Column/vertical dimensions | Flat `(columns_on_task, pver)` arrays (no chunks/`pcols`) | Assumed-shape `(:,:)` only |
| Module-level state | Allowed with care | Minimal; prefer arguments |

## Example code to scope for conventions

Learn the current conventions in the following files, which may be preferred over older code that predates recent convention updates:

* Host-side registry: `src/data/registry.xml`
  * Besides declaring host variables, the registry specifies the `ic_file_input_names` used by snapshot tests (see [Variable persistence](#variable-persistence-registry-vs-ccpp-framework)).
* Host-side metadata: `src/data/physconst.meta`, `src/physics/utils/physics_grid.meta`
* Host-side input of gridded/decomposed files threaded to a CCPP scheme: `src/physics/utils/gravity_wave_drag_ridge_read.{F90,meta}`
* Scheme-side exemplars (minimal scheme, namelist XML, diagnostics, SDF locations): see `src/physics/ncar_ccpp/AGENTS.md`.

## Code style

Fortran style rules are enforced by Fortitude in CI (with mandatory rules enforced as fatal; see [Testing](#testing)). The full standards are at https://escomp.github.io/CAM-SIMA-docs/development/cam-coding-standards/ and distilled in `src/physics/ncar_ccpp/doc/Code-style.md`. Python files modified in a PR must pass `pylint` (see [Testing](#testing)).

## Variable persistence: registry vs CCPP framework

The registry serves a dual purpose: it declares the variables providing the initial model state for "full" (e.g., CAM4/CAM7) runs, and its `ic_file_input_names` entries map registry variables to their names in snapshot files for snapshot tests (see [Snapshot testing](#snapshot-testing-and-null-dycore)).

- A quantity that must **persist across timesteps**, or be **read from an input file** (including snapshots), must be declared in `src/data/registry.xml`.
- A quantity needed only **within a single timestep** (e.g., passed from one scheme to a later one) needs no registry entry: the CCPP framework allocates and threads it automatically, as long as the producing and consuming schemes use matching standard names.
- **When porting a scheme, inputs produced by upstream schemes come from the registry + snapshot.** If a required input of the scheme being ported is normally produced by an upstream parameterization that is not in the test SDF (e.g., not in scope for this CCPPization), add that variable to `registry.xml` with an `ic_file_input_names` entry matching its name in the CAM snapshot file (often `pbuf_*`; check the snapshot NetCDF or CAM's snapshot code: `registry.xml` has many existing examples). Do **not** write a shim scheme to provide such inputs unless explicitly asked. These entries remain in use after conversion: snapshot tests run minimal SDFs, so upstream-provided inputs are always read from the snapshot.
- You may also need registry additions to make a **full** (e.g., CAM7) suite resolve. First consider whether the quantity should be provided by an interstitial before adding it to the registry with an `initial_value`.

## PRs and commits

- **CAM-SIMA** PRs target `development`; **atmospheric_physics** PRs target `main` (its `development` branch is deprecated). Branch from a personal fork: never push branches under `ESCOMP`.
- Feature branches are squash-merged into the target branch. Do not add `simaX_YY_ZZZ` version tags to commit subjects (as seen in `git log`); those are applied only at release time, and only when regression tests change answers.
- **Every PR states whether it changes answers.** An intentional answer change needs scientific justification in the PR; an accidental one is a bug.
- Unless explicitly authorized by the user, do NOT commit, post issues, or open pull requests on the user's behalf. Only offer to provide a draft if the user explicitly asks for one.
- The human contributor remains responsible for all committed code and posted content at all times. If you are committing or posting at a user's explicit request, you must disclose AI contribution using an `Assisted-by:` trailer or in the message body.

## CIME build system, not CMake

CAM-SIMA uses **CIME** (not CMake, not plain Make). A full build requires an NCAR cluster (Derecho or Izumi) with configured environment modules, ESMF/NUOPC, PIO, and a CIME case directory. **You cannot produce a working executable on a laptop.** If the user tells you they are running on Derecho or Izumi, a full `./case.build` is available (if authorized by the user); otherwise design the verify loop around local unit tests (see [Testing](#testing)).

- Externals (`src/physics/ncar_ccpp`, `ccpp_framework`, `cime`) are managed via `bin/git-fleximod` (not `git submodule`) and may be empty in a fresh clone.
- CAM-SIMA compiles every `.F90` file in every directory listed in a generated `Filepath` text file. **Adding a new Fortran file in an existing source directory compiles it automatically:** there is no build-system file to update. New scheme directories under `schemes/` and `test/test_schemes` are discovered by capgen via `.meta` files.
- If a new source directory is added, it must be added to `cime_config/buildlib`.
- Host namelist variables are defined in `cime_config/namelist_definition_cam.xml`; CCPP scheme namelists are defined in `<scheme>_namelist.xml` alongside the scheme and processed by `cime_config/create_readnl_files.py`.

## Auto-generated code by the CAM-SIMA host model or CCPP framework

These files live in the location specified by the `EXEROOT` CIME variable (found in the relevant case directory), are regenerated every build, and should not be edited directly. They may also not be present in a development copy:

| Generated file | Generator | Modify instead |
|-|-|-|
| `physics_types.F90`, `.meta` | `src/data/generate_registry_data.py` | `src/data/registry.xml` |
| `cam_ccpp_cap.F90`, `ccpp_<suite>_cap.F90` | CCPP capgen | `.meta` files, SDFs |
| `physics_inputs.F90`, `phys_vars_init_check.F90` | `src/data/write_init_files.py` | `src/data/registry.xml`, `.meta` files |
| `restart_physics.F90` | `src/data/write_restart_physics.py` | `src/data/registry.xml`, `.meta` files |
| Scheme namelist readers | `cime_config/create_readnl_files.py` | `<scheme>_namelist.xml` |
| `ccpp_datatable.xml` | CCPP capgen | `.meta` files |

## Testing

### What you can run locally

| Check | Command | Notes |
|-|-|-|
| CAM-SIMA Python unit & doctests | `pytest cime_config --doctest-modules && pytest src/data --doctest-modules && pytest test/unit/python` (or `test/run_python_unit_tests.sh`) | Fast; covers build scripts. Requires `ccpp_framework` and `cime` externals checked out |
| CAM-SIMA pylint | `test/pylint_test.sh` (or `PYTHONPATH=cime/scripts/lib:ccpp_framework/scripts pylint --rcfile=test/.pylintrc <files>`) | Must score >= 9.5; `PYTHONPATH` is needed to avoid false import errors |
| CAM-SIMA Fortitude (fatal CI rules) | `fortitude --config-file test/fortitude-errors.toml check <file>` | **Run this pass first:** these rules fail CI |
| CAM-SIMA Fortitude (advisory warnings) | `fortitude --config-file test/fortitude.toml check <file>` | `fortitude.toml` *ignores* the fatal rules in `fortitude-errors.toml`, so running only `fortitude.toml` will miss CI-blocking errors |
| CAM-SIMA Fortran unit tests | `cmake -S test/unit/fortran -B build/unit-tests -DCAM_SIMA_ENABLE_TESTS=ON -DCMAKE_PREFIX_PATH=<pfunit>/build/installed && cd build/unit-tests && make && ctest` | Requires pFUnit and OpenMP C support (Linux/HPC; macOS default clang lacks OpenMP C) |

atmospheric_physics scheme unit tests (pFUnit) run from that repo (see `src/physics/ncar_ccpp/AGENTS.md`).

Some Python tests (e.g., `test/unit/python/test_write_init_files.py`, `test/unit/python/test_write_restart_physics.py`) compare generated Fortran against reference files with `filecmp` and will fail whenever generator output legitimately changes. To update: run the test, inspect the newly generated files under `test/unit/python/tmp/` to verify they are correct, then copy them over the corresponding references in `test/unit/python/sample_files/`.

### What you cannot run locally (CIME regression tests)

- Defined by `cime_config/testdefs/testlist_cam.xml`
- Run **only on Derecho or Izumi** (NCAR clusters, human-accessible)
- Full suite runs dozens of science configurations for a few timesteps / simulated hours and checks for bit-for-bit reproducibility
- Takes approximately 5 hours for CAM and an hour for SIMA, so it is not a lightweight tool and should be used sparingly, when work is substantially complete

### Snapshot testing and null dycore

Snapshot testing validates that a CCPP-ported parameterization in CAM-SIMA produces bit-for-bit identical results to the original CAM implementation. CAM writes "before" and "after" snapshots (state, constituents, physics buffer) bracketing the parameterization; CAM-SIMA initializes from "before" via the null dycore, runs a test SDF containing only that parameterization, and compares the result against "after". Comparison uses absolute differences for small values and relative differences otherwise (`min_difference`, `min_relative_value` thresholds).

The null dycore (`src/dynamics/none`, CIME `--dyn none`) re-reads state from `ncdata` every timestep. There is no prognostic integration, so each timestep is an independent before -> run -> compare cycle.

Note: The null dycore is a general-purpose physics testbed and not snapshot-specific; the snapshot-comparison path activates only when `ncdata_check` is set. Currently only CAM generates snapshots; CAM-SIMA may generate its own in the future.

#### Key configuration

| Setting | Where | Purpose |
|-|-|-|
| `ncdata` | `user_nl_cam` | Path to the "before" snapshot file |
| `ncdata_check` | `user_nl_cam` | Path to the "after" snapshot file; **its presence triggers snapshot comparison mode** |
| `ic_file_input_names` | `src/data/registry.xml` | Maps registry standard names to the variable names in the snapshot NetCDF (e.g., `"T"` for temperature). Required for any state variable (including constituents) read from the snapshot |
| `cam_take_snapshot_before` / `cam_take_snapshot_after` | CAM `user_nl_cam` | Parameterization to snapshot (e.g., `"radiation_tend"`, or `"user_set"` for custom placement) |
| `cam_snapshot_before_num` / `cam_snapshot_after_num` | CAM `user_nl_cam` | History tape number for the before/after snapshot data |

#### Caveats

- **False passes from unapplied tendencies.** The "after" comparison only checks state variables that were *mutated* during the test suite. If tendencies are computed but never applied to state, the variable appears unchanged and is skipped, leading to a false positive. Raise `debug_output` to `>= DEBUGOUT_INFO (1)` to print exactly which variables were compared and their average values.
- **Scalar variables.** Scalar (non-array) variables cannot be read from the snapshot file. Initialize them directly in the scheme (`intent(out)`) or mark them `access="protected"` in the registry.
- **First timestep is skipped.** CAM does not write snapshot data on the first model timestep (fields may be incomplete); CAM-SIMA's comparison accounts for this.

Full mechanics and walkthrough: the conversion guide at https://escomp.github.io/CAM-SIMA-docs/ (see `create-snapshots` and `run-cam-sima`).
