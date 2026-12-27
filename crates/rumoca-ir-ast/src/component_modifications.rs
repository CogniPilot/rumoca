//! A component's modification fields derived from its source modifier
//! arguments (MLS 3.7 §7.2): the one deriver for every phase that builds or
//! rewrites a component's `(...)` modifiers.
//!
//! `source_modifications` holds what was written; `modifications`, `start`
//! and their `each`/`final` sets are derived from it here, so a phase
//! that rewrites the source arguments re-derives the rest instead of keeping
//! several copies in step.

use crate::{Component, ComponentReference, Expression, ExtendModification};

/// Why a modifier argument cannot be applied to its component. It carries the
/// data; the caller words the diagnostic.
#[derive(Debug, Clone, PartialEq)]
pub enum ModificationDeriveError {
    /// The same element is modified twice (`x(a = 1, a = 2)`).
    Duplicate {
        name: String,
        target: ComponentReference,
    },
}

/// The result of deriving a modification; the error is boxed, being large.
pub type DeriveResult<T> = Result<T, Box<ModificationDeriveError>>;

/// Check that no argument of an extends clause or a short class definition
/// (`extends B(...)`, `model M = B(...)`) modifies an element that another
/// argument redeclares: `extends A(redeclare Two c, c(k = 9))` modifies `c`
/// twice, while the redeclaration may carry its own modifiers,
/// `redeclare Two c(k = 9)` (MLS 3.7 §7.2, §7.3). Arguments that modify
/// different attributes of one element, `x(start = 1), x(fixed = true)`, are
/// not refused here.
pub fn check_extend_modifications(modifications: &[ExtendModification]) -> DeriveResult<()> {
    let mut redeclared = Vec::new();
    for modification in modifications.iter().filter(|m| m.redeclare) {
        if let Some((name, target)) = modified_element(&modification.expr) {
            if redeclared.contains(&name) {
                return Err(duplicate(name, target));
            }
            redeclared.push(name);
        }
    }
    for modification in modifications.iter().filter(|m| !m.redeclare) {
        if let Some((name, target)) = modified_element(&modification.expr)
            && redeclared.contains(&name)
        {
            return Err(duplicate(name, target));
        }
    }
    Ok(())
}

/// The element a modifier argument modifies, the first name of its target
/// (`c` of `c(k = 9)`, `c.k = 9` and `redeclare Two c`), with that target.
fn modified_element(arg: &Expression) -> Option<(&str, &ComponentReference)> {
    let target = match arg {
        Expression::Modification { target, .. } | Expression::ClassModification { target, .. } => {
            target
        }
        Expression::Binary {
            op: rumoca_core::OpBinary::Assign,
            lhs,
            ..
        } => match &**lhs {
            Expression::ClassModification { target, .. } => target,
            _ => return None,
        },
        _ => return None,
    };
    let name = target.parts.first()?.ident.text.as_ref();
    Some((name, target))
}

fn duplicate(name: &str, target: &ComponentReference) -> Box<ModificationDeriveError> {
    Box::new(ModificationDeriveError::Duplicate {
        name: name.to_string(),
        target: target.clone(),
    })
}

impl Component {
    /// Apply one modifier argument (`start = 1`, `field(...)`, `x = e`) to the
    /// derived modification fields, as the declaration `T c(arg)` does.
    pub fn derive_modification(
        &mut self,
        arg: &Expression,
        has_each: bool,
        has_final: bool,
        is_redeclare: bool,
    ) -> DeriveResult<()> {
        // The parser gives every modifier argument as a value modification
        // (`x = e`), a class modification (`x(...)`), or a class modification
        // with a binding (`x(...) = e`); the attribute names of a predefined
        // type are checked once, where the component is typechecked.
        if let Expression::Modification {
            target,
            value: mod_value,
            ..
        } = arg
        {
            let param_name = modifier_target_name(target, is_redeclare);
            self.derive_value_modification(&param_name, mod_value, (has_each, has_final), target)?;
        }

        // MLS §7.2: `field(start = X)` arrives as a class modification, and
        // `field(start = X) = expr` as `Binary { Assign, ClassModification, rhs }`;
        // either is stored whole, so its nested modifications and binding both
        // reach instantiation.
        let nested_target = match arg {
            Expression::ClassModification { target, .. } => Some(target),
            Expression::Binary {
                op: rumoca_core::OpBinary::Assign,
                lhs,
                ..
            } => match &**lhs {
                Expression::ClassModification { target, .. } => Some(target),
                _ => None,
            },
            _ => None,
        };
        if let Some(target) = nested_target {
            let param_name = target.to_string();
            if self.modifications.contains_key(&param_name) {
                return Err(Box::new(ModificationDeriveError::Duplicate {
                    name: param_name,
                    target: target.clone(),
                }));
            }
            self.modifications.insert(param_name.clone(), arg.clone());
            if has_each {
                self.each_modifications.insert(param_name.clone());
            }
            if has_final {
                self.final_attributes.insert(param_name);
            }
        }

        Ok(())
    }

    /// A value modification (`x = e`, or `start = e`) of the component.
    fn derive_value_modification(
        &mut self,
        param_name: &str,
        mod_value: &Expression,
        (has_each, has_final): (bool, bool),
        target: &ComponentReference,
    ) -> DeriveResult<()> {
        if param_name != "start" {
            return self.store_modification(param_name, mod_value, has_each, has_final, target);
        }
        // MLS §7.2: alias-backed component declarations still carry `start`
        // as a component-style modifier.
        self.start = mod_value.clone();
        if rumoca_core::is_predefined_component_type(&self.type_name.to_string()) {
            self.start_is_modification = true;
            self.start_has_each = has_each;
        } else {
            self.store_modification(param_name, mod_value, has_each, false, target)?;
        }
        if has_final {
            self.final_attributes.insert("start".to_string());
        }
        Ok(())
    }

    fn store_modification(
        &mut self,
        param_name: &str,
        rhs: &Expression,
        has_each: bool,
        has_final: bool,
        target: &ComponentReference,
    ) -> DeriveResult<()> {
        if self.modifications.contains_key(param_name) {
            return Err(Box::new(ModificationDeriveError::Duplicate {
                name: param_name.to_string(),
                target: target.clone(),
            }));
        }
        self.modifications
            .insert(param_name.to_string(), rhs.clone());
        if has_each {
            self.each_modifications.insert(param_name.to_string());
        }
        if has_final {
            self.final_attributes.insert(param_name.to_string());
        }
        Ok(())
    }
}

/// MLS §7.3: a redeclaration's subscripts declare the replacement's
/// dimensions; they do not select an element for its nested value modifiers.
fn modifier_target_name(target: &ComponentReference, is_redeclare: bool) -> String {
    if is_redeclare && let [part] = target.parts.as_slice() {
        part.ident.text.to_string()
    } else {
        target.to_string()
    }
}
