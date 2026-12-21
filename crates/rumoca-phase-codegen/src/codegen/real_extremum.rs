//! Real `min`/`max` (SPEC_0040 SOLVE-C66) in every generated language.
//!
//! The rule is written once, as [`rule`], and printed per language, so each
//! target defines `rumoca_real_min`/`rumoca_real_max` helpers with the value
//! `rumoca_ir_solve::real_extremum` computes: a single NaN operand is ignored,
//! two NaN operands give the quiet NaN `a + b`, and otherwise the strictly
//! smaller (larger) operand is returned, `b` on a tie. Generated code calls the
//! helpers instead of a library `fmin`/`fmax`/`minimum`/`min`, whose NaN and
//! signed-zero results differ between libraries and targets.

/// The helper names, the only place they are written (an architecture test
/// holds the rest of the crate to that). Generated code gets a name from
/// [`PrintedExtrema::call`], which records the call.
const fn helper_name(minimum: bool) -> &'static str {
    if minimum {
        "rumoca_real_min"
    } else {
        "rumoca_real_max"
    }
}

enum Rule {
    A,
    B,
    IsNan(Box<Rule>),
    And(Box<Rule>, Box<Rule>),
    Or(Box<Rule>, Box<Rule>),
    Add(Box<Rule>, Box<Rule>),
    /// `a < b` for the minimum, `a > b` for the maximum.
    Strict,
    Select(Box<Rule>, Box<Rule>, Box<Rule>),
}

/// `select(isnan(a) && isnan(b), a + b, select(isnan(b) || strict(a, b), a, b))`.
fn rule() -> Rule {
    use Rule::{A, Add, And, B, IsNan, Or, Select, Strict};
    let nan = |operand| Box::new(IsNan(Box::new(operand)));
    Select(
        Box::new(And(nan(A), nan(B))),
        Box::new(Add(Box::new(A), Box::new(B))),
        Box::new(Select(
            Box::new(Or(nan(B), Box::new(Strict))),
            Box::new(A),
            Box::new(B),
        )),
    )
}

/// One expression syntax: how each node of [`rule`] prints.
struct Syntax {
    is_nan: fn(String) -> String,
    and: fn(String, String) -> String,
    or: fn(String, String) -> String,
    select: fn(String, String, String) -> String,
}

fn print(rule: &Rule, syntax: &Syntax, minimum: bool) -> String {
    match rule {
        Rule::A => "a".into(),
        Rule::B => "b".into(),
        Rule::IsNan(operand) => (syntax.is_nan)(print(operand, syntax, minimum)),
        Rule::And(lhs, rhs) => {
            (syntax.and)(print(lhs, syntax, minimum), print(rhs, syntax, minimum))
        }
        Rule::Or(lhs, rhs) => (syntax.or)(print(lhs, syntax, minimum), print(rhs, syntax, minimum)),
        Rule::Add(lhs, rhs) => format!(
            "({} + {})",
            print(lhs, syntax, minimum),
            print(rhs, syntax, minimum)
        ),
        Rule::Strict => format!("(a {} b)", if minimum { "<" } else { ">" }),
        Rule::Select(condition, then, otherwise) => (syntax.select)(
            print(condition, syntax, minimum),
            print(then, syntax, minimum),
            print(otherwise, syntax, minimum),
        ),
    }
}

const C: Syntax = Syntax {
    is_nan: |x| format!("isnan({x})"),
    and: |x, y| format!("({x} && {y})"),
    or: |x, y| format!("({x} || {y})"),
    select: |c, t, f| format!("({c} ? {t} : {f})"),
};

const RUST: Syntax = Syntax {
    is_nan: |x| format!("{x}.is_nan()"),
    and: |x, y| format!("({x} && {y})"),
    or: |x, y| format!("({x} || {y})"),
    select: |c, t, f| format!("(if {c} {{ {t} }} else {{ {f} }})"),
};

const JAX: Syntax = Syntax {
    is_nan: |x| format!("jnp.isnan({x})"),
    and: |x, y| format!("({x} & {y})"),
    or: |x, y| format!("({x} | {y})"),
    select: |c, t, f| format!("jnp.where({c}, {t}, {f})"),
};

const CASADI: Syntax = Syntax {
    // CasADi has no isnan; NaN is the only value unequal to itself.
    is_nan: |x| format!("({x} != {x})"),
    and: |x, y| format!("ca.logic_and({x}, {y})"),
    or: |x, y| format!("ca.logic_or({x}, {y})"),
    select: |c, t, f| format!("ca.if_else({c}, {t}, {f})"),
};

const WGSL: Syntax = Syntax {
    is_nan: |x| format!("({x} != {x})"),
    and: |x, y| format!("({x} && {y})"),
    or: |x, y| format!("({x} || {y})"),
    select: |c, t, f| format!("select({f}, {t}, {c})"),
};

/// The definitions of the `called` helpers in `language`: `c`, `cuda`,
/// `rust`, `jax`, `casadi`, `wgsl`, or `mlir` over `element_type`. WebGPU lets a WGSL implementation
/// assume no NaN occurs, so only the NaN-free cases of the rule are
/// guaranteed there.
fn prelude_for(language: &str, called: CalledExtrema, element_type: &str) -> Option<String> {
    let helpers = |[minimum, maximum]: [bool; 2], each: &dyn Fn(bool) -> String| {
        [(true, minimum), (false, maximum)]
            .into_iter()
            .filter(|(_, called)| *called)
            .map(|(minimum, _)| format!("{}\n", each(minimum)))
            .collect::<String>()
    };
    let binary64 = [called.minimum, called.maximum];
    let c_family = |qualifier: &str| {
        let define = |real: &str, suffix: &str, minimum| {
            format!(
                "{qualifier} {real} {}{suffix}({real} a, {real} b) {{ return {}; }}",
                helper_name(minimum),
                print(&rule(), &C, minimum)
            )
        };
        helpers(binary64, &|minimum| define("double", "", minimum))
            + &helpers([called.minimum32, called.maximum32], &|minimum| {
                define("float", "32", minimum)
            })
    };
    Some(match language {
        "c" => c_family("static inline"),
        "cuda" => c_family("__host__ __device__ static inline"),
        "rust" => helpers(binary64, &|minimum| {
            format!(
                "#[allow(dead_code, unused_parens)]\n#[inline]\nfn {}(a: f64, b: f64) -> f64 {{\n    {}\n}}",
                helper_name(minimum),
                print(&rule(), &RUST, minimum)
            )
        }),
        "jax" | "casadi" => {
            let syntax = if language == "jax" { &JAX } else { &CASADI };
            helpers(binary64, &|minimum| {
                format!(
                    "def {}(a, b):\n    return {}\n",
                    helper_name(minimum),
                    print(&rule(), syntax, minimum)
                )
            })
        }
        "wgsl" => helpers(binary64, &|minimum| {
            format!(
                "fn {}(a: f32, b: f32) -> f32 {{ return {}; }}",
                helper_name(minimum),
                print(&rule(), &WGSL, minimum)
            )
        }),
        "mlir" => helpers(binary64, &|minimum| mlir_helper(minimum, element_type)),
        _ => return None,
    })
}

/// [`rule`] in MLIR, whose arithmetic is one operation per line.
fn mlir_helper(minimum: bool, ty: &str) -> String {
    let (name, strict) = (helper_name(minimum), if minimum { "olt" } else { "ogt" });
    format!(
        "  func.func private @{name}(%a: {ty}, %b: {ty}) -> {ty} {{
    %an = arith.cmpf uno, %a, %a : {ty}
    %bn = arith.cmpf uno, %b, %b : {ty}
    %both = arith.andi %an, %bn : i1
    %strict = arith.cmpf {strict}, %a, %b : {ty}
    %keep = arith.ori %bn, %strict : i1
    %chosen = arith.select %keep, %a, %b : {ty}
    %quiet = arith.addf %a, %b : {ty}
    %r = arith.select %both, %quiet, %chosen : {ty}
    func.return %r : {ty}
  }}"
    )
}

/// The Real extremum helpers one printed unit calls.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct CalledExtrema {
    /// The binary64 helpers (binary32 in WGSL, and `element_type` in MLIR).
    pub(crate) minimum: bool,
    pub(crate) maximum: bool,
    /// The C-family helpers of typed binary32 operations.
    pub(crate) minimum32: bool,
    pub(crate) maximum32: bool,
}

/// The helper calls one render has printed. A helper's name comes only from
/// [`Self::call`], so no route prints a call that is not in the record, and
/// [`Self::define`] closes the record, so no call follows its definitions.
#[derive(Debug, Default)]
pub(super) struct PrintedExtrema(std::sync::Mutex<Record>);

#[derive(Debug, Default)]
struct Record {
    called: CalledExtrema,
    defined: bool,
}

impl minijinja::value::Object for PrintedExtrema {}

impl PrintedExtrema {
    /// The record of `state`'s render: one per printed file.
    pub(super) fn of(state: &minijinja::State) -> std::sync::Arc<Self> {
        state.get_or_set_temp_object("rumoca-printed-real-extrema", Self::default)
    }

    fn locked(&self) -> std::sync::MutexGuard<'_, Record> {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// The helper a call of the Real `min` (`max`) names, recorded as called;
    /// `binary32` picks the C-family helper of typed binary32 operations.
    pub(super) fn call(&self, minimum: bool, binary32: bool) -> Result<String, minijinja::Error> {
        let mut called = CalledExtrema::default();
        *match (minimum, binary32) {
            (true, false) => &mut called.minimum,
            (false, false) => &mut called.maximum,
            (true, true) => &mut called.minimum32,
            (false, true) => &mut called.maximum32,
        } = true;
        self.merge(called)?;
        let suffix = if binary32 { "32" } else { "" };
        Ok(format!("{}{suffix}", helper_name(minimum)))
    }

    pub(super) fn called(&self) -> CalledExtrema {
        self.locked().called
    }

    /// Record that this unit also prints text whose calls are `called`.
    pub(super) fn merge(&self, called: CalledExtrema) -> Result<(), minijinja::Error> {
        let mut own = self.locked();
        if own.defined && called != CalledExtrema::default() {
            return Err(minijinja::Error::new(
                minijinja::ErrorKind::InvalidOperation,
                "a real min/max call is printed after `real_extremum_prelude`: \
                 print the unit's body first",
            ));
        }
        own.called.minimum |= called.minimum;
        own.called.maximum |= called.maximum;
        own.called.minimum32 |= called.minimum32;
        own.called.maximum32 |= called.maximum32;
        Ok(())
    }

    /// The calls to define. The unit prints no further call.
    fn define(&self) -> CalledExtrema {
        let mut own = self.locked();
        own.defined = true;
        own.called
    }
}

/// The template function `real_extremum_name(operator, binary32=false)`: the
/// helper a call of the Real `min` or `max` names, recorded as called.
pub(super) fn real_extremum_name(
    state: &minijinja::State,
    operator: &str,
    binary32: Option<bool>,
) -> Result<String, minijinja::Error> {
    let minimum = match operator {
        "min" => true,
        "max" => false,
        _ => {
            return Err(minijinja::Error::new(
                minijinja::ErrorKind::InvalidOperation,
                format!("`{operator}` is not a real extremum"),
            ));
        }
    };
    PrintedExtrema::of(state).call(minimum, binary32 == Some(true))
}

/// The template function `real_extremum_prelude(language, element_type)`: the
/// definitions of exactly the helpers this render has printed calls to. A
/// target prints its unit first and puts this before it; a call printed after
/// this is an error. Only `mlir` takes an element type.
pub(super) fn real_extremum_prelude(
    state: &minijinja::State,
    language: &str,
    element_type: Option<&str>,
) -> Result<String, minijinja::Error> {
    let called = PrintedExtrema::of(state).define();
    prelude_for(language, called, element_type.unwrap_or("f64")).ok_or_else(|| {
        minijinja::Error::new(
            minijinja::ErrorKind::InvalidOperation,
            format!("no real min/max helper for language `{language}`"),
        )
    })
}

#[cfg(test)]
mod tests;
