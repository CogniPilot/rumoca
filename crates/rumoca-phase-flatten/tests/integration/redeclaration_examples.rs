//! Redeclarations in extends clauses, class bodies and component modifiers,
//! each held to what OpenModelica 1.28 computes for it (MLS 3.7 §7.3), or to
//! the refusal this compiler gives where it is stricter and the MLS agrees
//! (a replacement that is no subtype, §7.3.2; a final element, §7.2.6).
//!
//! The binding of a redeclaration (`redeclare R2 r = R2(a = 7)`, D6, D7) is
//! not listed either. A redeclaration modified again in the same clause (D8)
//! is a parse error, so it is not in this source; its own test is
//! `extends_duplicate_modifications`.
//!
//! Three forms of a `redeclare` element in a class body that OpenModelica
//! refuses (B3, B6, B7) and a second redeclaration of an element redeclared
//! without `replaceable` (E1, §7.3.3, which OpenModelica accepts) are not
//! listed here.

use rumoca_core::{Expression, Literal, VarName, WithoutCallResults};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

use Expect::{Refused, Values};

const SOURCE_NAME: &str = "redeclaration_examples.mo";
const SOURCE: &str = r#"
package Redecl
  model One   parameter Real k = 1; Real y = k; end One;
  model Two   extends One(k = 2); parameter Real tag = 2; end Two;
  model Three extends One(k = 3); parameter Real tag = 3; end Three;
  model TwoPlain parameter Real k = 2; Real y = k; end TwoPlain;
  model Other Real w = 9; end Other;
  package PkgA constant Real c = 10; end PkgA;
  package PkgB constant Real c = 20; end PkgB;

  model BaseR replaceable One c; end BaseR;
  model MidR extends BaseR; end MidR;
  model BaseN One c; end BaseN;
  model BaseC replaceable model M = One; M c; end BaseC;
  model MidC extends BaseC; end MidC;
  model BaseP replaceable package Medium = PkgA; Real y = Medium.c; end BaseP;
  model MidP extends BaseP; end MidP;
  model BaseMod replaceable One c(k = 10); end BaseMod;
  model MidMod extends BaseMod; end MidMod;
  model BaseCb replaceable One c constrainedby One(k = 20); end BaseCb;
  model BaseArr replaceable One c[2]; end BaseArr;
  model MidArr extends BaseArr; end MidArr;
  model BaseCond parameter Boolean use = true; replaceable One c if use; end BaseCond;
  model MidCond extends BaseCond; end MidCond;
  model Holder replaceable One a[2]; end Holder;
  model WrapBase Holder h; end WrapBase;
  model Wrap extends WrapBase; end Wrap;
  model OuterM MidR m; end OuterM;
  model BaseCN model M = One; M c; end BaseCN;
  model Mid2R extends MidR; end Mid2R;
  model Side Real q = 1; end Side;
  model TwoBases extends Side; extends BaseR; end TwoBases;

  // A: class redeclaration in an extends clause
  model A1_ClassOwn       extends BaseC(redeclare model M = Two); end A1_ClassOwn;
  model A2_ClassInherited extends MidC(redeclare model M = Two); end A2_ClassInherited;
  model A3_ClassNotThere  extends BaseC(redeclare model Nope = Two); end A3_ClassNotThere;
  model A4_PkgInherited   extends MidP(redeclare package Medium = PkgB); end A4_PkgInherited;
  model A5_PkgNotThere    extends BaseP(redeclare package Nope = PkgB); end A5_PkgNotThere;

  model A6_ClassNotReplaceable extends BaseCN(redeclare model M = Two); end A6_ClassNotReplaceable;

  // B: redeclare as an element in the class body
  model B1_BodyOwn            extends BaseR; redeclare Two c; end B1_BodyOwn;
  model B2_BodyInherited      extends MidR;  redeclare Two c; end B2_BodyInherited;
  model B3_BodyNotThere       extends BaseR; redeclare Two nope; end B3_BodyNotThere;
  model B4_BodyClassOwn       extends BaseC; redeclare model M = Two; end B4_BodyClassOwn;
  model B5_BodyClassInherited extends MidC;  redeclare model M = Two; end B5_BodyClassInherited;
  model B6_BodyNotReplaceable extends BaseN; redeclare Two c; end B6_BodyNotReplaceable;
  model B7_BodyClassNotThere  extends BaseC; redeclare model Nope = Two; end B7_BodyClassNotThere;

  model B8_BodyClassNotReplaceable extends BaseCN; redeclare model M = Two; end B8_BodyClassNotReplaceable;
  model B9_BodyTwiceRefused extends E0_Once; redeclare Three c; end B9_BodyTwiceRefused;

  // C: redeclare in a component's modifier
  model C1_CompOwn            BaseR b(redeclare Two c); end C1_CompOwn;
  model C2_CompInherited      MidR b(redeclare Two c); end C2_CompInherited;
  model C3_CompNotThere       BaseR b(redeclare Two nope); end C3_CompNotThere;
  model C4_CompClassInherited MidC b(redeclare model M = Two); end C4_CompClassInherited;
  model C5_CompNotReplaceable BaseN b(redeclare Two c); end C5_CompNotReplaceable;
  model C6_CompPkgInherited   MidP b(redeclare package Medium = PkgB); end C6_CompPkgInherited;
  model C7_CompClassNotThere  BaseC b(redeclare model Nope = Two); end C7_CompClassNotThere;
  model C8_CompNested         OuterM o(m(redeclare Two c)); end C8_CompNested;

  model C9_CompClassNotReplaceable BaseCN b(redeclare model M = Two); end C9_CompClassNotReplaceable;

  // E: a redeclared element is replaceable again only if it says so
  model E0_Once              extends BaseR(redeclare Two c); end E0_Once;
  model E1_TwiceRefused      extends E0_Once(redeclare Three c); end E1_TwiceRefused;
  model E2_CompTwiceRefused  E0_Once e(redeclare Three c); end E2_CompTwiceRefused;
  model E3_OnceRepl          extends BaseR(redeclare replaceable Two c); end E3_OnceRepl;
  model E4_CompTwiceAllowed  E3_OnceRepl e(redeclare Three c); end E4_CompTwiceAllowed;
  model E5_FinalRefused      extends BaseR(redeclare final Two c); end E5_FinalRefused;
  model E6_AfterFinal        E5_FinalRefused e(redeclare Three c); end E6_AfterFinal;

  model EC0_ClassOnce extends BaseC(redeclare model M = Two); end EC0_ClassOnce;
  model E7_CompClassTwiceRefused EC0_ClassOnce e(redeclare model M = Three); end E7_CompClassTwiceRefused;
  model E8_ClassTwiceRefused extends EC0_ClassOnce(redeclare model M = Three); end E8_ClassTwiceRefused;

  // F: arrays
  model F1_ArrayOfComps    BaseR b[2](redeclare Two c); end F1_ArrayOfComps;
  model F2_ArrayEach       BaseR b[2](redeclare each Two c); end F2_ArrayEach;
  model F3_NewDims         extends BaseArr(redeclare Two c[3]); end F3_NewDims;
  model F4_KeepDims        extends BaseArr(redeclare Two c); end F4_KeepDims;
  model F5_InheritedDims   extends MidArr(redeclare Two c[3]); end F5_InheritedDims;
  model F6_CompArr         MidArr b(redeclare Two c[3]); end F6_CompArr;

  // G: conditional components
  model G1_CondOn        extends BaseCond(redeclare Two c); end G1_CondOn;
  model G2_CondOff       extends BaseCond(use = false, redeclare Two c); end G2_CondOff;
  model G3_CondInherited extends MidCond(redeclare Two c); end G3_CondInherited;
  model G4_CompCond      MidCond b(redeclare Two c); end G4_CompCond;
  model G5_CompCondOff   MidCond b(use = false, redeclare Two c); end G5_CompCondOff;

  // H: the original declaration's modifiers
  model H1_KeepMod          extends BaseMod(redeclare Two c); end H1_KeepMod;
  model H2_KeepModInherited extends MidMod(redeclare Two c); end H2_KeepModInherited;
  model H3_KeepModComp      MidMod b(redeclare Two c); end H3_KeepModComp;
  model H4_Constrainedby    extends BaseCb(redeclare Two c); end H4_Constrainedby;
  model H5_OwnMod           extends BaseMod(redeclare Two c(k = 7)); end H5_OwnMod;
  model H6_CbComp           BaseCb b(redeclare Two c); end H6_CbComp;

  // I: a redeclaration inside a component modification of an extends clause
  model I1_NestedOwn       extends WrapBase(h(redeclare Two a[3])); end I1_NestedOwn;
  model I2_NestedInherited extends Wrap(h(redeclare Two a[3])); end I2_NestedInherited;

  // J: wrong replacement
  model J1_TypeNotThere   extends BaseR(redeclare Nope c); end J1_TypeNotThere;
  model J2_NotASubtype    extends BaseR(redeclare Other c); end J2_NotASubtype;
  model J3_CompTypeNotThere BaseR b(redeclare Nope c); end J3_CompTypeNotThere;
  model J4_CompNotASubtype  BaseR b(redeclare Other c); end J4_CompNotASubtype;
  model J5_StructuralSubtype extends BaseR(redeclare TwoPlain c); end J5_StructuralSubtype;

  // K: further shapes of the inherited target
  model K1_ThreeLevels   extends Mid2R(redeclare Two c); end K1_ThreeLevels;
  model K2_SecondBase    extends TwoBases(redeclare Two c); end K2_SecondBase;
  model K3_RedeclAndMod  extends MidR(redeclare Two c(k = 5)); end K3_RedeclAndMod;
  model K4_ValueModOnly  extends MidR(c(k = 5)); end K4_ValueModOnly;
  model K5_CompThreeLevels Mid2R b(redeclare Two c); end K5_CompThreeLevels;

  // L: short class with a redeclaration
  model L1_Short          = BaseR(redeclare Two c);
  model L2_ShortInherited = MidR(redeclare Two c);
  model L3_ShortNotThere  = BaseR(redeclare Two nope);
  model L4_UseShort L2_ShortInherited s; end L4_UseShort;
end Redecl;
package Dia
  model One parameter Real k = 1; Real y = k; end One;
  model Two extends One(k = 2); parameter Real tag = 2; end Two;
  model Three extends One(k = 3); parameter Real tag = 3; end Three;
  model Base replaceable One c; end Base;
  model A extends Base; end A;
  model B extends Base; end B;
  model Own replaceable One c; Real own = 1; end Own;
  model BrkMid extends Base; replaceable One d; end BrkMid;

  model D1_DiamondSecond extends A; extends B(redeclare Two c); end D1_DiamondSecond;
  model D2_DiamondFirst  extends B(redeclare Two c); extends A; end D2_DiamondFirst;
  model D3_DiamondBoth   extends A(redeclare Two c); extends B(redeclare Two c); end D3_DiamondBoth;
  model D4_DiamondDiffer extends A(redeclare Two c); extends B(redeclare Three c); end D4_DiamondDiffer;
  model D5_OtherClauseName extends A; extends Own2(redeclare Two c); end D5_OtherClauseName;
  model Own2 Real z = 1; end Own2;
  model D6_BindingAndRedeclare extends RecBase(redeclare R2 r = R2(a = 7)); end D6_BindingAndRedeclare;
  record R1 parameter Real a = 1; end R1;
  record R2 extends R1; parameter Real b = 2; end R2;
  model RecBase replaceable parameter R1 r; Real y = r.a; end RecBase;
  model RecMid extends RecBase; end RecMid;
  model D7_BindingAndRedeclareInherited extends RecMid(redeclare R2 r = R2(a = 7)); end D7_BindingAndRedeclareInherited;
  model D9_ModsInRedeclare extends A(redeclare Two c(k = 9, tag = 8)); end D9_ModsInRedeclare;
  model DA_FinalRedeclare extends A(redeclare final Two c); end DA_FinalRedeclare;
  model DB_AfterFinal extends DA_FinalRedeclare(redeclare Three c); end DB_AfterFinal;
  model DC_ProtectedExtends protected extends A(redeclare Two c); public Real w = c.k; end DC_ProtectedExtends;
  model DD_EachArray extends ArrMid(redeclare Two c); end DD_EachArray;
  model ArrBase replaceable One c[2]; end ArrBase;
  model ArrMid extends ArrBase; end ArrMid;
end Dia;
"#;

enum Expect {
    /// The model instantiates; each named variable binds the given constant
    /// and each listed name is absent.
    Values(&'static [(&'static str, f64)], &'static [&'static str]),
    /// The model is refused with this error (variant or diagnostic code).
    Refused(&'static str),
}

const ROWS: &[(&str, Expect)] = &[
    // A: class redeclaration in an extends clause
    ("A1_ClassOwn", Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[])),
    (
        "A2_ClassInherited",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    ("A3_ClassNotThere", Refused("InvalidModPath")),
    ("A4_PkgInherited", Refused("RedeclareConstraintViolation")),
    ("A5_PkgNotThere", Refused("InvalidModPath")),
    ("A6_ClassNotReplaceable", Refused("RedeclareNonReplaceable")),
    // B: redeclare as an element in the class body
    ("B1_BodyOwn", Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[])),
    (
        "B2_BodyInherited",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "B4_BodyClassOwn",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "B5_BodyClassInherited",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "B8_BodyClassNotReplaceable",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "B9_BodyTwiceRefused",
        Values(&[("c.k", 3.0), ("c.tag", 3.0)], &[]),
    ),
    // C: redeclare in a component's modifier
    (
        "C1_CompOwn",
        Values(&[("b.c.k", 2.0), ("b.c.tag", 2.0)], &[]),
    ),
    (
        "C2_CompInherited",
        Values(&[("b.c.k", 2.0), ("b.c.tag", 2.0)], &[]),
    ),
    ("C3_CompNotThere", Refused("InvalidModPath")),
    (
        "C4_CompClassInherited",
        Values(&[("b.c.k", 2.0), ("b.c.tag", 2.0)], &[]),
    ),
    ("C5_CompNotReplaceable", Refused("RedeclareNonReplaceable")),
    (
        "C6_CompPkgInherited",
        Refused("RedeclareConstraintViolation"),
    ),
    ("C7_CompClassNotThere", Refused("InvalidModPath")),
    (
        "C8_CompNested",
        Values(&[("o.m.c.k", 2.0), ("o.m.c.tag", 2.0)], &[]),
    ),
    (
        "C9_CompClassNotReplaceable",
        Refused("RedeclareNonReplaceable"),
    ),
    // E: a redeclared element redeclared again
    ("E0_Once", Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[])),
    (
        "E2_CompTwiceRefused",
        Values(&[("e.c.k", 3.0), ("e.c.tag", 3.0)], &[]),
    ),
    ("E3_OnceRepl", Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[])),
    (
        "E4_CompTwiceAllowed",
        Values(&[("e.c.k", 3.0), ("e.c.tag", 3.0)], &[]),
    ),
    (
        "E5_FinalRefused",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    ("E6_AfterFinal", Refused("RedeclareFinal")),
    (
        "EC0_ClassOnce",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "E7_CompClassTwiceRefused",
        Values(&[("e.c.k", 3.0), ("e.c.tag", 3.0)], &[]),
    ),
    (
        "E8_ClassTwiceRefused",
        Values(&[("c.k", 3.0), ("c.tag", 3.0)], &[]),
    ),
    // F: arrays
    (
        "F1_ArrayOfComps",
        Values(&[("b[2].c.k", 2.0), ("b[2].c.tag", 2.0)], &[]),
    ),
    (
        "F2_ArrayEach",
        Values(&[("b[2].c.k", 2.0), ("b[2].c.tag", 2.0)], &[]),
    ),
    (
        "F3_NewDims",
        Values(&[("c[3].k", 2.0), ("c[3].tag", 2.0)], &[]),
    ),
    (
        "F4_KeepDims",
        Values(&[("c[2].k", 2.0), ("c[2].tag", 2.0)], &["c[3].k"]),
    ),
    (
        "F5_InheritedDims",
        Values(&[("c[3].k", 2.0), ("c[3].tag", 2.0)], &[]),
    ),
    (
        "F6_CompArr",
        Values(&[("b.c[3].k", 2.0), ("b.c[3].tag", 2.0)], &[]),
    ),
    // G: conditional components
    ("G1_CondOn", Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[])),
    ("G2_CondOff", Values(&[], &["c.k"])),
    (
        "G3_CondInherited",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "G4_CompCond",
        Values(&[("b.c.k", 2.0), ("b.c.tag", 2.0)], &[]),
    ),
    ("G5_CompCondOff", Values(&[], &["b.c.k"])),
    // H: the replaced declaration's modifiers
    ("H1_KeepMod", Values(&[("c.k", 10.0), ("c.tag", 2.0)], &[])),
    (
        "H2_KeepModInherited",
        Values(&[("c.k", 10.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "H3_KeepModComp",
        Values(&[("b.c.k", 10.0), ("b.c.tag", 2.0)], &[]),
    ),
    (
        "H4_Constrainedby",
        Values(&[("c.k", 20.0), ("c.tag", 2.0)], &[]),
    ),
    ("H5_OwnMod", Values(&[("c.k", 7.0), ("c.tag", 2.0)], &[])),
    (
        "H6_CbComp",
        Values(&[("b.c.k", 20.0), ("b.c.tag", 2.0)], &[]),
    ),
    // I: a redeclaration inside a component modification of an extends clause
    (
        "I1_NestedOwn",
        Values(&[("h.a[3].k", 2.0), ("h.a[3].tag", 2.0)], &[]),
    ),
    (
        "I2_NestedInherited",
        Values(&[("h.a[3].k", 2.0), ("h.a[3].tag", 2.0)], &[]),
    ),
    // J: a replacement that is refused
    ("J1_TypeNotThere", Refused("RedeclareConstraintViolation")),
    ("J2_NotASubtype", Refused("RedeclareConstraintViolation")),
    ("J3_CompTypeNotThere", Refused("MissingResolvedIdentity")),
    (
        "J4_CompNotASubtype",
        Refused("RedeclareConstraintViolation"),
    ),
    (
        "J5_StructuralSubtype",
        Refused("RedeclareConstraintViolation"),
    ),
    // K: further shapes of the inherited target
    (
        "K1_ThreeLevels",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "K2_SecondBase",
        Values(&[("c.k", 2.0), ("c.tag", 2.0), ("q", 1.0)], &[]),
    ),
    (
        "K3_RedeclAndMod",
        Values(&[("c.k", 5.0), ("c.tag", 2.0)], &[]),
    ),
    ("K4_ValueModOnly", Values(&[("c.k", 5.0)], &["c.tag"])),
    (
        "K5_CompThreeLevels",
        Values(&[("b.c.k", 2.0), ("b.c.tag", 2.0)], &[]),
    ),
    // L: short class with a redeclaration
    ("L1_Short", Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[])),
    (
        "L2_ShortInherited",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    ("L3_ShortNotThere", Refused("InvalidModPath")),
    (
        "L4_UseShort",
        Values(&[("s.c.k", 2.0), ("s.c.tag", 2.0)], &[]),
    ),
    // Dia: one element brought by two clauses (MLS 3.7 §5.6.1.4: redeclaring it
    // through one gives the name two different declarations), the clause that
    // names an element, modifiers in the redeclaration, final, protected, arrays
    ("Dia.D1_DiamondSecond", Refused("ConflictingInheritance")),
    ("Dia.D2_DiamondFirst", Refused("ConflictingInheritance")),
    // Stricter than the standard: both clauses give `c` the same declaration,
    // which MLS 3.7 §7.1 accepts as one element; refused because an earlier
    // clause already brought `c`. No class in MSL 4.1.0 or in ours does this.
    ("Dia.D3_DiamondBoth", Refused("ConflictingInheritance")),
    ("Dia.D4_DiamondDiffer", Refused("ConflictingInheritance")),
    ("Dia.D5_OtherClauseName", Refused("InvalidModPath")),
    (
        "Dia.D9_ModsInRedeclare",
        Values(&[("c.k", 9.0), ("c.tag", 8.0)], &[]),
    ),
    (
        "Dia.DA_FinalRedeclare",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    ("Dia.DB_AfterFinal", Refused("RedeclareFinal")),
    (
        "Dia.DC_ProtectedExtends",
        Values(&[("c.k", 2.0), ("c.tag", 2.0)], &[]),
    ),
    (
        "Dia.DD_EachArray",
        Values(&[("c[2].k", 2.0), ("c[2].tag", 2.0)], &[]),
    ),
];

/// The flat model, or the name of the error that refused it.
fn outcome(model: &str) -> Result<flat::Model, String> {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).map_err(|error| {
            let debug = format!("{error:?}");
            debug
                .split(|c: char| !c.is_alphanumeric())
                .next()
                .unwrap_or_default()
                .to_string()
        })?;
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .map_err(|diagnostics| {
            diagnostics
                .iter()
                .filter_map(|diagnostic| diagnostic.code.clone())
                .collect::<Vec<_>>()
                .join(",")
        })?;
    rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .map_err(|error| format!("flatten: {error}"))
}

fn binding_constants(flat: &flat::Model, variable: &str) -> Option<Vec<f64>> {
    let binding = flat
        .variables
        .get(&VarName::new(variable))?
        .binding
        .as_ref()?;
    let mut found = Vec::new();
    let _ = binding.contains_subexpression(&WithoutCallResults, |node| {
        match node {
            Expression::Literal {
                value: Literal::Real(value),
                ..
            } => found.push(*value),
            Expression::Literal {
                value: Literal::Integer(value),
                ..
            } => found.push(*value as f64),
            _ => {}
        }
        false
    });
    Some(found)
}

/// The bindings that differ from a row's values, and the variables it expects
/// absent that are present.
fn value_mismatches(
    model: &str,
    flat: &flat::Model,
    bindings: &[(&str, f64)],
    absent: &[&str],
) -> Vec<String> {
    let mut wrong = Vec::new();
    for (variable, value) in bindings {
        let found = binding_constants(flat, variable);
        if found.as_deref() != Some(&[*value][..]) {
            wrong.push(format!("{model}: {variable} = {found:?}, expected {value}"));
        }
    }
    for variable in absent {
        if flat.variables.contains_key(&VarName::new(*variable)) {
            wrong.push(format!("{model}: {variable} is present"));
        }
    }
    wrong
}

#[test]
fn each_redeclaration_example_gives_the_expected_model_or_error() {
    let mut wrong = Vec::new();
    for (model, expect) in ROWS {
        let qualified = if model.contains('.') {
            model.to_string()
        } else {
            format!("Redecl.{model}")
        };
        match (outcome(&qualified), expect) {
            (Ok(flat), Values(bindings, absent)) => {
                wrong.extend(value_mismatches(model, &flat, bindings, absent));
            }
            (Err(error), Refused(expected)) if error.contains(expected) => {}
            (Err(error), _) => wrong.push(format!("{model}: refused with {error}")),
            (Ok(_), Refused(expected)) => {
                wrong.push(format!("{model}: accepted, expected {expected}"));
            }
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}
