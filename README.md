
# salt

A [Chicken Scheme](http://www.call-cc.org/) library for equation-based
modeling and simulations.

## Usage

salt [options...] [input files ...]

## Introduction


SALT is an implementation of a domain-specific language for
equation-based model. This implementation follows the work of Tom
Short and the Julia Sims.jl library
(http:https://github.com/tshort/Sims.jl), which is in turn based on
David Broman's MKL simulator and the work of George Giorgidze and
Henrik Nilsson in functional hybrid modeling.  Following Sims.jl, a
nodal formulation is used based on David Broman's thesis
(http://www.bromans.com/david/publ/thesis-2010-david-broman.pdf) :

```
David Broman. Meta-Languages and Semantics for
Equation-Based Modeling and Simulation. PhD thesis, Thesis No
1333. Department of Computer and Information Science, Linköping
University, Sweden,; 2010. 
```




## Library procedures

```
parse :: DECLARATIONS -> ASTDECLS
```

Parses equation declarations in the syntax described in the next
section, and returns an abstract syntax tree structure.

```
elaborate :: ASTDECLS -> EQUATIION-SET
```

Performs flattening of the given declarations and returns an equation set.
The main steps in flattening are:

- Creation of a name resolution environment (parameters,fields,externals,constants,variables,functions).
- Replacing of fixed initial values.
- Flattening models and populating equation, definition, function lists.
- Populating list of initials.
- Populating event list from event and structural event definitions.
- Handles structural events.

```
simcreate :: EQUATION-SET -> SIMRUNTIME
```

Given an equation set, creates a simulation runtime representation.


```
codegen-ODE :: SIMRUNTIME -> ODE LIST
```

Given a simulation runtime representation, creates an abstract code
representation aimed at ODE solvers.


```
codegen-ODE/Kernels :: NAME * SIMRUNTIME -> MODULE-TEXT * DEFINITIONS * INFO
```

Given a simulation runtime representation, creates the per-point
kernels of the model (right-hand side, conditions, event responses,
discrete-state and regime updates, initial values and parameters) as
CRUNCH source for the embedded compiler of the crunch egg.  Every
kernel takes numeric vectors (f64vector; s64vector for regime flags);
the argument list of each kind of kernel is given by `kernel-abi`.

### Compiling and simulating (module salt-crunch)

```
compile-model :: NAME * MODEL [backend: compiled | interpreted] [tab: TABLEAU] [stepper-kernel: rcl | float] -> COMPILED-MODEL
```

Generates the kernels of a parsed model as a CRUNCH unit and describes
them to the ode egg as a hybrid CRUNCH model (`make-crunch-hybrid-model`).
ode then generates an explicit Runge-Kutta stepper for the tableau `tab`
(DOPRI5 by default), calling the model's right-hand side directly, and
the model's step scheduler compiled with that stepper (salt's event
semantics), and compiles them with csc into one loadable library and
loads it.  Compiled libraries are kept in the ode egg's cache directory
(`$ODE_KERNEL_CACHE`, else `~/.cache/ode/kernels`, see
`ode-crunch-cache-directory`), named after a hash of their source, so a
later process loads them without compiling.  When the compiler fails or
is missing, the same code is evaluated by the Scheme interpreter
instead, with a warning.  The stepper uses the arithmetic of ode's
`'rcl` kernel by default (rational coefficient lists), or of its
`'float` kernel with `stepper-kernel: 'float` (floating-point
coefficients).  Both reuse stages between steps in the same way, and
the module holds the compiled driver for either.

```
salt-simulate :: COMPILED-MODEL * TMAX [driver: compiled | phase-cycle | solver] [stepper: compiled | scheme]
                 [kernel: rcl | float] [controller: rcl | pi | i | FILTER] ...
```

Simulates the model with salt's event semantics (adaptive DOPRI5
steps, crossings located on the dense output).  By default the
compiled driver runs the whole simulation in one call into the
model's library, recording every state, and reuses its buffers from
one simulation to the next.  `driver: 'phase-cycle` runs the same
step scheduler in Scheme (the ode egg's phase-cycle driver, with the
compiled stepper, or with the ode egg's Scheme stepper given
`stepper: 'scheme`); all three give the same trajectory bit for bit.
`driver: 'solver` uses event location in ode's general solver
instead.

`kernel:` and `controller:` select the stepper arithmetic and the
step-size controller of the phase-cycle engine (ode's
`make-phase-cycle-engine`): the `'rcl` or `'float` kernel, and the
default integral controller (`'rcl`), the PI or I controller, or one
of Soderlind's digital filters by name (such as `'h211b`), whose error
history is part of every state.  The compiled driver runs either
kernel (the one the model was compiled for) with the default
controller; other choices run on the phase-cycle driver, with the
compiled stepper when the model was compiled for that kernel.  `on-state` receives every state and its step scheduler;
`hybrid-state-ref` reads a state's fields (with the compiled driver,
the recycled buffers `ynext`, `yrsp` and `enext` read as `#f`).

### Standard ML backend (optional)

```
codegen-ODE/ML :: NAME * SIM [solver: rkdp | fdp | rkoz3 | rkoz4 | rkoz5] [controller: rcl | pi | i | FILTER] ...
```    

Given a simulation runtime representation, creates a code
representation aimed at ODE solvers in the Standard ML language, for
the MLton-based runtime in `sml-lib`.  `solver: 'rkdp` (the default)
steps with DOPRI5 in rational coefficient list arithmetic
(`sml-lib/rk/rk.sml`), and `solver: 'fdp` with DOPRI5 in floating-point
arithmetic (`sml-lib/rk/frk.sml`); both reuse stages between steps, as
ode's phase-cycle engine does.  The C stepper (`csysname:`) evaluates
every stage of every step.  `controller:` selects the
step-size controller of the `dynamics.sml` driver, as
`Model.stepcontroller`: the default integral controller, the PI or I
controller, or a digital filter (with DOPRI5 only).  Each choice
computes the same values as the corresponding kernel and controller of
ode's phase-cycle engine.  This backend is kept as a
reference: `mlton-check/` compares it with the step-scheduler printed
to SML.  It is not used by the default code path or by the tests.

## Model description language

### Definitions

Definitions serve to define unknowns (state variables), parameters
(constants during integration), and units of measurement.


``` 
    (define millivolt = unit Potential (1e-3 * volt)) 

    (define Vinit = parameter (dim Potential) -65.0 * millivolt) 

    (define v = unknown (dim Potential) -65.0 * mV) 
```

### Equations

Equations serve to define differential and algebraic equations.

```
     ((der(u)) = (s - u) / tau)
     ((s) = b * ((v - a) ^ 3))
```


### Events

```
     (event (v - Vthreshold)
            ((v := Vreset))
            )
```


## Examples

```scheme

;; Van der Pol oscillator
(define vdp 
  (parse 
   `(
     (define x = unknown -0.25)
     (define y = unknown 1.0)
     ((der(x)) = (1 - y ^ 2) * x - y )
     ((der(y)) = x)
     )
   ))


;; Izhikevich Fast Spiking neuron
(define izhfs 
  (parse 
   `(
     (define millivolt = unit Potential (1e-3 * volt))

     (define Isyn = parameter (dim Current) 0.0 * nA)
     (define Iext = parameter (dim Current) 400.0 * nA)

     (define k     = parameter 1.0)
     (define Vinit = parameter (dim Potential)  -65.0 * millivolt)
     (define Vpeak = parameter (dim Potential)   25.0 * mV)
     (define Vt    = parameter (dim Potential)  -55.0 * mV)
     (define Vr    = parameter (dim Potential)  -40.0 * mV)
     (define Vb    = parameter (dim Potential)  -55.0 * mV)
     (define Cm    = parameter (dim Capacitance) 20.0 * uF)

     (define FS_a = parameter  0.2)
     (define FS_b = parameter  (dim Current)   0.025 * nA)
     (define FS_c = parameter  (dim Potential) -45.0 * mV)
     (define FS_U = parameter  (dim Current) FS_b * (Vinit / mV))

     (define v  = unknown (dim Potential) -65.0 * mV)
     (define u  = unknown (dim Current) FS_U)
     (define s  = unknown (dim Current) 0.0 * nA)

     ((der(v)) = (((k * (v - Vr) * (v - Vt) / millivolt) + (((- u) + Iext) * megaohm)) / Cm) / megaohm)
     ((der(u)) = (FS_a * (s - u)) / ms)
     ((s) = FS_b * ((v - Vb) / mV) ^ 3)


     (event (v - Vpeak)
            ((v := FS_c)
             (u := u)
             (s := s)
             )
            )
     ))
  )


;; Compile the kernels and simulate for 100 time units, printing
;; the time and state after every step
(import salt-crunch ode-hybrid)

(define cm (compile-model 'izhfs izhfs))

(salt-simulate cm 100.0
  on-state: (lambda (st sch)
              (print (hybrid-state-ref sch st 'x) " "
                     (hybrid-state-ref sch st 'y))))

```


## Tests

`chicken-install -test`, or `csi -s run.scm` in `tests/`, runs the test
suite: elaboration and kernel generation of every model in
`tests/models.scm`, compiled kernels compared with interpreted kernels
and with a direct evaluation of the code representation, simulations
of every model (the compiled driver compared field by field with the
Scheme driver), and closed-form event times.  No test needs MLton.

## Version history

- 1.0 : Model kernels, the Runge-Kutta stepper and the step-scheduler
  driver are generated as CRUNCH and compiled into the running process,
  using the ode egg; simulations no longer need MLton (the Standard ML
  backend is kept as an optional reference)
- 0.30-0.31 : Support for CHICKEN 6
- 0.22-0.28 : Various refactorings in support of CHICKEN 5
- 0.21 : Added step size controller
- 0.20 : Support for precise event time interpolation and adaptive solvers
- 0.5 : Support for using assigned quantities in external init equations 
- 0.1 : Initial release

## License

>
> Copyright 2015-2020 Ivan Raikov
> 
> This program is free software: you can redistribute it and/or modify
> it under the terms of the GNU General Public License as published by
> the Free Software Foundation, either version 3 of the License, or (at
> your option) any later version.
> 
> This program is distributed in the hope that it will be useful, but
> WITHOUT ANY WARRANTY; without even the implied warranty of
> MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
> General Public License for more details.
> 
> A full copy of the GPL license can be found at
> <http://www.gnu.org/licenses/>.
>

