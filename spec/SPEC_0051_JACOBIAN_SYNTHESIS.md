# SPEC_0051: Jacobian Synthesis by Forward-Mode Differentiation

## Status
PROPOSED

## Summary
`jacobian(f(a, b), a)` expands, before flattening, into a generated Modelica
function whose forward-mode tangent is checked against finite differences;
anything else refuses by rule id.

## Motivation
- Hand-written Jacobians are the flight filter's largest correctness risk and
  maintenance cost.
- Only an expansion that is ordinary Modelica, which another tool elaborates,
  is verifiable.
- A wrong Jacobian degrades an estimator silently, so refusal beats guessing.

**The dichotomy.** A construct is either differentiated correctly, with a
finite-difference row to say so, or refused at expansion time, identically in
both artifacts.

## Specification

### 1. Surface

| Rule | Owner/Where |
|---|---|
| JAC-S1: the recognized form is `jacobian(f(a1, …, ak), ai)`, already valid call syntax | `rumoca-phase-autodiff/src/sites.rs` |
| JAC-S2: `ai` must be one actual argument, a plain reference, appearing exactly once, so text decides the differentiated formal | `sites.rs::read_call_site` |
| JAC-S3: the result is `Real[m, n]`: `n` from the differentiated input, `m` from the output, scalars included | `emit.rs::jacobian_wrapper` |
| JAC-S4: recognition is by name and shape after parsing, so a file without `jacobian` parses bit-identically | `rumoca-phase-parse` untouched |
| JAC-S5: a file declaring a class named `jacobian` opts out: a declared name wins | `sites.rs::collect` |
| JAC-S6: a source is scanned, not parsed, to see whether it can expand: `right_jacobian(` and `Lib.jacobian(` are other names | `lib.rs::may_expand` |
| JAC-S7: every actual must carry the rank its formal declares, read from declarations at the call site; a wider actual is one call per element (MLS 12.4.6), not the `Real[m, n]` of JAC-S3 | `actuals.rs::check_actual_ranks` |

**Why this spelling:** a declaration (`Jacobian J(of = f, wrt = x)`) would need
a class restriction, a modifier vocabulary and a resolution rule for `of`.

### 1a. Extension register and portable calls

The call spellings below are local proposals, not Modelica keywords or approved
MLS functions, and have no Modelica Association issue number until submitted.
Record changes to the call contract, portable artifact and verification
evidence together.

| ID | Source spelling | Standard source and migration |
|---|---|---|
| AD-001 | `jacobian(f(a, b), a)` | Implemented: JAC-S3 matrix from a tangent per column. Export under JAC-E3. |
| AD-002 | `vjp(f(a, b), a, seed)` | One Real scalar or array shaped like `a`. Export under JAC-E3 using the same tangent, contracting each direction with `seed`. |
| AD-003 | `jvp(f(a, b), a, direction)` | The same tangent, applied once: the direction has the shape of `a`, the output that of the primal result. |
| AD-004 | `grad(f(a, b), a)` | AD-002 with seed `1.0`, for a scalar Real result only. |

| Rule | Contract | Evidence |
|---|---|---|
| JAC-V1 | JAC-S1–S7 except S3 apply per spelling; a declared name disables only that spelling. The seed is an independent argument with exactly the primal result's shape. | `tests/products.rs` |
| JAC-V2 | For each input component `i`, sum `seed[j] * partial f[j] / partial a[i]` over the result components `j`. Keep axes in declaration order and other arguments fixed. Scalars have one component. | `emit/product.rs` |
| JAC-V3 | Contract directions in a loop over the input shape, sharing the checked tangent of JAC-G1, in the shape of the selected argument and without a Jacobian matrix. The exported code needs no vendor facility. | `jacobian_standard_modelica.rs` |
| JAC-V4 | An unrepresentable declared shape, actual rank or required name refuses at the requesting site, as does a request nested in another. | JAC-R1, R3, R7, R10 |

Standardization evidence: use cases, examples, exact shape and nonsmooth
semantics, collision and refusal cases, and executable probes on both compilers.
Preserve source expansion for compilers predating a ratified spelling. Optional
tool metadata stays separate from callable semantics: an annotation alone cannot
introduce a callable symbol.

### 2. Expansion and provenance

| Rule | Owner/Where |
|---|---|
| JAC-E1: expansion runs on the document text before resolution, so later phases and targets see plain Modelica | `rumoca-compile/src/parse.rs::expanded_document_source` |
| JAC-E2: the stored document text *is* the expanded text, because spans are offsets into it | `session_impl.rs`, `session_impl_inputs.rs` |
| JAC-E3: `compile --emit-standard-modelica` writes that same expansion: portable and compiled programs are one artifact | `rumoca/src/standard_modelica.rs::run` |
| JAC-E4: every generated function's description names its minting site | `emit.rs`, `lib.rs::provenance_text` |
| JAC-E5: generated functions are siblings of the one they differentiate, so they resolve what it resolved | `lib.rs::synthesize` |
| JAC-E6: a refusal joins that file's parse diagnostics, with its rule id | `parse.rs::refusal_parse_error` |

### 3. Generated shape

For `f` with inputs `x[3], k` and output `y[2]`, expansion mints two functions
(`--emit-standard-modelica` output, elided):

```modelica
function f_ad_tangent "forward tangent of f, Probe.mo:17:18"
  input Real x[3]; input Real k; input Real x_ad[3]; input Real k_ad;
  output Real y_ad[2];
protected
  Real y[2]; Real t; Real t_ad;
algorithm
  t_ad := (k_ad) * (x[1]) + (k) * (x_ad[1]);
  t := k * x[1];
  ...
end f_ad_tangent;

function f_jacobian_x "jacobian(f(x, k), x) at Probe.mo:17:18"
  input Real x[3]; input Real k;
  output Real J_ad[2, 3];
algorithm
  J_ad[:, 1] := f_ad_tangent(x, k, {1.0, 0.0, 0.0}, 0.0*(k));
  ...
end f_jacobian_x;
```

| Rule | Owner/Where |
|---|---|
| JAC-G1: the tangent statement precedes its primal, so the chain rule is stated at incoming values | `engine.rs::assignment` |
| JAC-G2: a structurally zero tangent is `0.0*(value)`, never `0`, to keep the value's own shape | `engine.rs::zero_like` |
| JAC-G3: seeds are unrolled columns, not a loop | `emit.rs::jacobian_wrapper` |
| JAC-G4: `_ad` names the tangent companion, `J_ad` the wrapper output; both are collision-checked (JAC-R7) | `model.rs::TANGENT_SUFFIX`, `emit.rs::JACOBIAN_OUTPUT` |

### 4. Admission table

The admitted and refused surface is stated once, as machine-readable data, in
`rumoca-phase-autodiff/src/admission`: a construct, its operand shapes, its
probe and one verdict. Section 6's gates generate their probes from those rows.

| Verdict | Checked by |
|---|---|
| Differentiated | a finite-difference row in this compiler |
| DifferentiatedInOpenModelica | a finite-difference row in OpenModelica, plus this compiler failing on the row's probe with the diagnostic printed |
| Refused | the same refusal, by rule id and column, in both artifacts |
| Untypable | OpenModelica declining to instantiate the primal **and** no expansion here |

Every family below has rows. Statements, array literals, `if` expressions and
calls are matched by AST shape, not by name; `NAMED_FORMS` and `SHAPED_FORMS`
enumerate them for the closure check.

| Admitted | Rule | Shape restriction |
|---|---|---|
| Statements | assignment, `for`, `if`/`elseif`/`else`, `assert` (copied unchanged) | a `for` index runs over a range whose bounds carry no tangent |
| Declaration bindings | an assignment run before the algorithm, so its tangent is stated there, in declaration order | it reads only earlier declarations; a still variability may not be bound to a moving value (JAC-R9) |
| Operators | `+ - * /` and their elementwise forms, unary `+ - .+ .-` | operand ranks Modelica defines the operator at, by JAC-T1 (`engine.rs::arithmetic_rank`). Each rule uses the operator it differentiates; an additive rule writes the still operand as a structural zero |
| Composite expressions | array literals, `if` expressions | none: a literal adds a first dimension, an `if` expression keeps every branch's shape |
| Power | `^` | base and exponent must be rank 0 by JAC-T1 |
| Elementwise power | `.^` | the exponent must be rank 0 by JAC-T1; the base may have any shape |
| Builtins with a rule | `sin cos tan exp log log10 sqrt asin acos atan sinh cosh tanh atan2 transpose sum diagonal cross outerProduct cat fill` | a result rank JAC-T1 states, per builtin (`builtins.rs::result_rank`) |
| Builtin with a branching rule | `abs` | the argument must be rank 0 by JAC-T1 |
| Builtins with a zero tangent | `zeros ones identity size` | a result rank JAC-T1 states: a zero has a shape, and `size` is undefined on rank 0 |
| Calls | a function in scope whose tangent this engine can synthesize | the name is not also a builtin; at the `jacobian` site every actual carries its formal's rank (JAC-S7, JAC-R10) |
| Types | `Real` carries a tangent; `Integer`, `Boolean`, `String` are constant | a `constant` or `parameter` prefix holds any type still |

Conventions: at a conditional, and at `abs`, the derivative is that of the
branch the value takes; `abs` is not differentiable at zero, hence its scalar
rule. A name a function body does not declare is a translation-time constant.

### 4a. Shape

Between two vectors, `a*b` is the scalar product (MLS 10.6.3) and `a .* b` the
elementwise one. A chain rule with the scalar product where the primal was
elementwise stays well typed whenever the surrounding expression absorbs the
collapsed rank, and simulates to a wrong answer. Shape is therefore part of
every rule.

| Rule | Owner/Where | Why |
|---|---|---|
| JAC-T1: an expression's rank is stated exactly, or the construct refuses | `engine.rs::rank`, `arithmetic_rank`, `check_operand_shapes`, `builtin_derivative`, `call_derivative`, `builtins.rs::result_rank`, `actuals.rs` | The engine never guesses a rank |
| JAC-T2: where an elementwise form exists, the rule is written in elementwise operators | `builtins.rs::unary`, `binary`, `engine.rs::power_derivative` | On rank-0 values they are the ordinary operators (MLS 10.6.5) |
| JAC-T3: no rule needs a constant of the value's own shape | `builtins.rs::unary` | Modelica has no such constant; `cos(atan(v))^2`, `cos(asin(v))` and `sin(acos(v))` avoid one |
| JAC-T4: a rule this compiler has no runtime owner for is not stated | `builtins.rs::rule`, `CONSTANT` | No finite-difference row could check it here |
| JAC-T5: a still term is written when its shape is part of the result | `engine.rs::sum_text`, `difference_text`, `zero_like` | Dropping it drops the shape it contributed (MLS 10.6.5) |
| JAC-T6: a call inside a differentiated body may vectorize, one at the `jacobian` site may not | `engine.rs::user_call_derivative`, `actuals.rs` | Vectorization commutes with the tangent; only the wrapper *declares* a shape |

### 5. Refusal set

Each row refuses with `jacobian refusal [<id>] at <file>:<line>:<column>: …`,
in both artifacts, which share one `lib.rs::expand_source`. The stated reason
is the shape or scope rule of section 4 or 4a.

| Id | Refuses |
|---|---|
| JAC-R1 | a call that is not the recognized form, or an argument that is not a plain reference appearing once |
| JAC-R2 | a callee not reachable from the call site in this file, or both declared here and a builtin; every other name without a rule |
| JAC-R3 | more than one output, a non-Real output, a non-literal or rank > 1 differentiated input, an output shape the wrapper cannot state |
| JAC-R4 | `while`, `when`, `break`, `return`, `reinit`, call statements other than `assert`, equation sections; a `for` index over anything but a range, or over a range whose bounds carry a tangent |
| JAC-R5 | `sign floor ceil integer div mod rem max min noEvent smooth pre edge change sample semiLinear homotopy der delay terminal initial product linspace cardinality`, any unlisted expression form; any construct outside its section 4 shape restriction; `^` or `.^` with an exponent carrying a tangent |
| JAC-R6 | an external function, a function without a synthesizable tangent, a recursive call chain, a mismatched argument count |
| JAC-R7 | a declared name equal to a generated `_ad` companion or `J_ad` |
| JAC-R8 | a port whose declared type is not `Real`, `Integer`, `Boolean` or `String` |
| JAC-R9 | a binding reading a declaration no earlier than its own; a `constant` or `parameter` binding that carries a tangent |
| JAC-R10 | at the `jacobian` site, an actual whose rank differs from its formal's or is not stated by the declarations there |

### 6. Gates

The admission table is closed against three lists: the builtin names in
`builtins.rs`, the operators in `engine.rs`, and the forms `NAMED_FORMS` and
`SHAPED_FORMS`. `admission::unstated_pairs` enumerates all three at every
operand shape and reports any pair the table does not state exactly once.

**The scope of the claim.** The first two lists are read out of the engine, so
a rule added there without a row is reported. The third is hand-written, as AST
shapes have no names to read. A form added to the engine's `match` arms but not
to that list is the one way to admit a construct without a row, and no gate
detects it: that needs the list of AST variants the engine handles. The rest is
enforced: a test pins the list, every entry owes rows at every shape, and every
construct section 4 admits is on it today. Subject to that, an admitted
construct either passes a generated finite-difference row, here or in
OpenModelica, or fails the closure check.

| Gate | Where |
|---|---|
| Every construct the engine reaches, stated exactly once at every shape | `rumoca-phase-autodiff/src/tests/admission.rs` |
| The hand-written list, pinned, so a reviewer sees a form leave the closure | `tests/admission.rs::the_forms_the_engine_matches_by_shape_are_pinned` |
| No probe reduces its result, so nothing absorbs a collapsed rank | `tests/admission.rs::no_probe_reduces_its_result` |
| Every admitted pair against central differences here, magnitude non-zero | `jacobian_admission_battery.rs` |
| Every pair this compiler cannot run, against central differences under `omc`, its failure here demanded and printed | `jacobian_admission_battery.rs::pairs_this_compiler_cannot_run_…` |
| Every refused pair refused by both artifacts, citing the same rule | `jacobian_admission_battery.rs::refused_pairs_refuse_identically_in_both_artifacts` |
| Every untypable pair declined by `omc` *and* left unexpanded here | `jacobian_admission_battery.rs::untypable_pairs_are_not_modelica_programs` |
| Every refused named form at one `file:line:column` in both artifacts, vectorized call included | `jacobian_refused_forms.rs::both_artifacts_refuse_with_the_same_rule_and_site` |
| Every expansion elaborates under `omc` | `jacobian_admission_battery.rs::the_generated_battery_elaborates_under_omc` |
| Named functions over every statement form and the retrodiction chain, 3 scales | `jacobian_finite_difference.rs` |
| The named battery *simulates* under `omc` and agrees with differences taken there | `jacobian_standard_modelica.rs` |
| One test per refusal-set row and per shape rule | `rumoca-phase-autodiff/src/tests/refusals.rs`, `tests/shapes.rs`, `tests/bindings.rs` |
| A matching call keeps its stated shape, a vectorized one refuses | `rumoca-phase-autodiff/src/tests/calls.rs` |
| A refusal reaches the user with its rule and line | `jacobian_refusal_diagnostic.rs` |

**Why elaboration is not enough.** Section 4a's collapsed rank elaborates and
simulates cleanly, with order-one errors. Only differences taken in the same
tool show it.

## Rationale

**Why a second differentiator.** `rumoca-phase-structural` differentiates a
checked DAE graph with respect to *time*; this engine differentiates *AST
statements* with respect to a *named argument*, before any DAE exists. They
share neither input, variable nor output, so they are cross-tested, not merged;
the DAE-level rules keep their oracle in `forward_param_jacobian_test.rs`.

**Why text.** Emitting and re-parsing Modelica text makes the compiled program
and the portable artifact the same bytes, and a generated function reviewable.
AST nodes built directly have spans in no source file (`EF017`).

## References
- MLS §12 (functions), §12.4.6 (vectorized calls), §3.7.1 (mathematical
  functions), §8.3.2 (assert), §10.6 (array operators)
- SPEC_0008 (diagnostics), SPEC_0021 (complexity), SPEC_0029 (crate boundaries)
- Acceptance requires resolving the SPEC_0000 §3 active-spec cap, at its limit
  of 20; PROPOSED until that vote.
