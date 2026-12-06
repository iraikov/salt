# Numeric validation: step-scheduler->SML vs. the real dynamics.sml

Closes the gap flagged at the end of Phase 1 (hybrid-machine-ir-plan.md):
"numeric run-and-diff of `step-scheduler->SML`'s generated SML against live
`dynamics.sml` execution (needs MLton, not installed here)". MLton was
installed after that; this directory is the numeric validation performed
once it was available.

## Result

All three model shapes match the real `Dynamics.integral` **bit-for-bit**
(`max abs diff = 0`) over 20,000 adaptive steps each:

```
vdp:     PASS  (CONT,   flat-step)
iaf:     PASS  (EVENT,  phase-cycle, has-regime?=#f)
iafrefr: PASS  (REGIME, phase-cycle, has-regime?=#t)
```

This found and fixed one real bug in `dynamics.sml` itself along the way
(see "Bug found" below) — the numeric harness caught something the
earlier line-by-line static reading had missed. The goal here is to
verify `dynamics.sml`'s semantics, not merely reproduce them faithfully
warts and all, so the fix went into the source, not into a `step-scheduler.scm`
workaround.

## How it works

Each model's `<name>.sml` (the `Model` structure, via `codegen-ODE/ML` —
unchanged, existing pipeline) and `<name>_step_scheduler.sml` (just the
`<name>_integral` function, via `codegen-ODE/StepSchedulerSML` — Phase 1's new
code) are compiled together with the real `dynamics.sml`/`crklib.c`/etc
into one MLton binary (`harness.mlb`/`harness.sml`). For each model, the
harness builds one initial `model_state`, then runs N steps through
**both** `Dynamics.integral (...)` (the oracle) and `<name>_integral
(...)` (the generated driver) starting from independently-constructed
copies of the same initial state (state arrays are mutable, so a shared
initial state would let one run's aliasing corrupt the other's), and
diffs the final continuous state arrays.

`<name>_integral`'s signature was tightened (`step-scheduler.scm`'s
`flat-step->SML`/`phase-cycle->SML`) to accept the same wrapped
`model_stepper`/`model_condition` constructors dynamics.sml's real
`integral` does (`RegimeStepper stepper`, `SOME (SCondition fcond)`,
etc.) rather than a bare `stepper`/`fcond` — this makes the generated
function a genuine drop-in replacement, callable with the exact same
argument tuple as `Dynamics.integral (Model.odefun (p,fld), ...)`.

## Reproducing

`generate_models.scm` also writes `{vdp,iaf,iafrefr}_fdp.sml`, the same
models with the floating-point DOPRI5 stepper (`solver: 'fdp`); the ode egg's
`tests/oracle/dynamics-traj-options.sml` uses them.

```bash
# from the repo root
/home/igr/bin/chicken6/bin/csi -s mlton-check/generate_models.scm

cd mlton-check
mlton -default-ann "allowFFI true" \
  -mlb-path-var "RK_LIB /home/igr/src/scheme/salt/sml-lib/rk" \
  -mlb-path-var "DYNAMICS_LIB /home/igr/src/scheme/salt/sml-lib/dynamics" \
  -mlb-path-var "PRIOQ_LIB /home/igr/src/scheme/salt/sml-lib/prioq" \
  -mlb-path-var "STATE_LIB /home/igr/src/scheme/salt/sml-lib/state" \
  -mlb-path-var "MODEL_LIB /home/igr/src/scheme/salt/sml-lib/model" \
  -mlb-path-var "PRINTF_LIB /home/igr/src/scheme/salt/sml-lib/printf" \
  -mlb-path-var "FINDROOT_LIB /home/igr/src/scheme/salt/sml-lib/findroot" \
  -output harness harness.mlb
./harness
```

`-mlb-path-var` overrides are needed because this repo's `sml-lib/mlb-path-map`
+ `salt.setup`'s `copy-file-to-salt-dir` mechanism expects an installed
`$(chicken-home)/share/chicken/salt` tree that isn't actually populated by
`chicken-install` in this environment (unrelated to MLton — confirmed by
checking `chicken-home`/`find`ing that directory doesn't exist). Bypassed
here with explicit paths straight into the repo's `sml-lib/*` directories,
rather than trying to fix that separate, pre-existing installation gap.

Two MLton quoting/syntax gotchas hit while building this, worth knowing
if extending the harness: `-mlb-path-var`/`-default-ann` values must be
passed as `"NAME value"` (a single quoted shell argument, no embedded
single-quotes — the `'...'` in MLton's own `-help` text is just its
convention for "this is one shell word containing a space", not literal
quote characters to include); and SML real literals use `~` for a
negative exponent/sign, not `-` (`1E~9`, not `1e-9` — the latter parses
as a token sequence.

## Bug found (and fixed at the source)

`dynamics.sml`'s `EventStepper` clause's `RootAfter` `Far` and `NONE`
arms wrote `case hs of h1::_ => ...` (a wildcard for the tail) where the
otherwise-parallel `RegimeStepper` clause writes `case hs of h1::hs =>
...` (a shadowing rebind). Since `_` doesn't bind anything, `hs` inside
those two `EventStepper` arm bodies still referred to the *full,
un-popped* list, so `subtract_h(hev, h1::hs)` silently duplicated the
head before subtracting — unlike the shadowing form, which reconstructs
the original list exactly. This reads like a copy-paste slip between two
near-identical ~700-line clauses, not an intentional design choice.

Fixed directly in `dynamics.sml` (both occurrences changed from `h1::_`
to `h1::hs`, with a short comment at each explaining why, so nobody
"fixes" it back later). `step-scheduler.scm`'s `after`-phase `Far`/`NONE` arms,
which had briefly grown a `has-regime?`-conditional `hs-pop`+`hs-push`
workaround to faithfully reproduce the bug, were simplified back down
once the source was corrected — those two arms are now genuinely
identical modulo `d`/`r` between `EventStepper` and `RegimeStepper`, as
originally expected. See the 7-item asymmetry catalog (plus the note on
this eighth, now-resolved-at-source one) in `step-scheduler.scm`'s
`make-phase-cycle-scheduler` header comment.

Found by bisecting the step count where `iaf` (EVENT) first diverged
from the (then still-buggy) oracle (exact match through step 95, first
divergence at step 96 — traced by printing `Dynamics.showRoot` at each
step for both drivers) and reading off that the generated driver's `hs`
stack had one fewer element than the oracle's at the exact point a
`RootAfter -> RootStep` transition occurred with a non-empty leftover
stack. Confirmed fixed by rebuilding against the corrected `dynamics.sml`
and the simplified `step-scheduler.scm`: all three shapes still match
bit-for-bit (naturally, on a *different* trajectory than before the fix,
since the bug affected actual dynamics — the fix changes real simulation
output for any `event`-shaped model that happens to hit this exact
substep-stack code path, not just this validation harness).

## Files

- `generate_models.scm` — standalone script (not part of `tests/run.scm`)
  regenerating the six `.sml` files below from current `codegen.scm`/
  `step-scheduler.scm`.
- `vdp.sml`, `iaf.sml`, `iafrefr.sml` — generated `Model` structures
  (`codegen-ODE/ML`).
- `vdp_step_scheduler.sml`, `iaf_step_scheduler.sml`, `iafrefr_step_scheduler.sml` — generated
  `<name>_integral` functions (`codegen-ODE/StepSchedulerSML`).
- `harness_utils.sml` — `maxAbsDiff`/`showArr`/`report`/`iterate`,
  deliberately compiled *before* `dynamics.mlb` in `harness.mlb` (see
  "A third MLton gotcha" below).
- `open_dynamics.sml` — one line, `open Dynamics`, as a real SML
  declaration (`.mlb`'s own `open` keyword opens a previously-bound
  *basis*, not a structure — this can't be done inline in the `.mlb`).
- `harness.mlb`, `harness.sml` — the comparison program.

### A third MLton gotcha: `open Dynamics` shadows `+`/`-`/`>=`

`dynamics.sml` does `open Real` / `open Math` at `FunctionalHybridDynamics`'s
own top level (not scoped to an inner structure), so `open Dynamics`
shadows the default overloaded `+`/`-`/`>=`/etc. with `Real`'s monomorphic
versions for the *rest of the compilation unit*. Any of the harness's own
`int`-arithmetic code appearing textually after `open_dynamics.sml` in
`harness.mlb` gets nonsensical "expects real but got int" errors as a
result. Fixed by keeping such helpers (`iterate`'s step counter, etc.) in
`harness_utils.sml`, sequenced before `dynamics.mlb`/`open_dynamics.sml`
in the `.mlb`.
