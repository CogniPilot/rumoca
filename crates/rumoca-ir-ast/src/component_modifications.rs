//! A component's modification fields derived from its source modifier
//! arguments (MLS 3.7 §7.2): the one deriver for every phase that builds or
//! rewrites a component's `(...)` modifiers.
//!
//! `source_modifications` holds what was written; `modifications`, `start`,
//! `shape` and their `each`/`final` sets are derived from it here, so a phase
//! that rewrites the source arguments re-derives the rest instead of keeping
//! several copies in step.

use crate::{Component, ComponentReference, Expression};

/// Why a modifier argument cannot be applied to its component. It carries the
/// data; the caller words the diagnostic.
#[derive(Debug, Clone, PartialEq)]
pub enum ModificationDeriveError {
    /// The same element is modified twice (`x(a = 1, a = 2)`).
    Duplicate {
        name: String,
        target: ComponentReference,
    },
    /// A sub-modification of a predefined attribute of a predefined type
    /// (`Real x(start(y = 1))`).
    AttributeSubmodification {
        name: String,
        type_name: String,
        target: ComponentReference,
    },
    /// A modification of a predefined type naming no attribute of it.
    InvalidAttribute {
        name: String,
        type_name: String,
        valid: Vec<&'static str>,
        target: ComponentReference,
    },
    /// A `shape` modification whose dimension is not an unsigned integer.
    MalformedShapeDimension { token: rumoca_core::Token },
}

/// The result of deriving a modification; the error is boxed, being large.
pub type DeriveResult<T> = Result<T, Box<ModificationDeriveError>>;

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
        let type_name = self.type_name.to_string();

        if let Expression::FunctionCall { comp, .. } = arg {
            check_attribute_submodification(comp, &type_name)?;
        }

        // A named argument (`param = value`).
        if let Expression::Binary { op, lhs, rhs, .. } = arg
            && matches!(op, rumoca_core::OpBinary::Assign)
            && let Expression::ComponentReference(comp) = &**lhs
        {
            let param_name = comp.to_string();
            self.derive_named_argument(&param_name, rhs, has_each, has_final, comp)?;
        }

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

    fn derive_named_argument(
        &mut self,
        param_name: &str,
        rhs: &Expression,
        has_each: bool,
        has_final: bool,
        comp: &ComponentReference,
    ) -> DeriveResult<()> {
        let type_name = self.type_name.to_string();
        let is_predefined = rumoca_core::is_predefined_component_type(&type_name);
        match param_name {
            "start" => {
                // MLS §7.2: `start` is a predefined-style component attribute
                // even when declared through an alias type.
                self.start = rhs.clone();
                if is_predefined {
                    self.start_is_modification = true;
                    self.start_has_each = has_each;
                }
                if !is_predefined {
                    self.store_modification(param_name, rhs, has_each, has_final, comp)?;
                } else if has_final {
                    self.final_attributes.insert("start".to_string());
                }
            }
            "shape" => {
                self.shape = shape_of(rhs)?;
            }
            _ => {
                check_attribute_name(param_name, &type_name, comp)?;
                self.store_modification(param_name, rhs, has_each, has_final, comp)?;
            }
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

fn check_attribute_submodification(comp: &ComponentReference, type_name: &str) -> DeriveResult<()> {
    if !rumoca_core::is_predefined_component_type(type_name) {
        return Ok(());
    }
    let name = comp.to_string();
    if rumoca_core::is_any_predefined_component_attribute(&name) {
        return Err(Box::new(
            ModificationDeriveError::AttributeSubmodification {
                name,
                type_name: type_name.to_string(),
                target: comp.clone(),
            },
        ));
    }
    Ok(())
}

fn check_attribute_name(
    param_name: &str,
    type_name: &str,
    comp: &ComponentReference,
) -> DeriveResult<()> {
    if !rumoca_core::is_predefined_component_type(type_name) {
        return Ok(());
    }
    let valid = rumoca_core::predefined_component_modification_names(type_name);
    if !valid.contains(&param_name) {
        return Err(Box::new(ModificationDeriveError::InvalidAttribute {
            name: param_name.to_string(),
            type_name: type_name.to_string(),
            valid,
            target: comp.clone(),
        }));
    }
    Ok(())
}

fn shape_of(expr: &Expression) -> DeriveResult<Vec<usize>> {
    match expr {
        Expression::Terminal {
            token,
            terminal_type: crate::TerminalType::UnsignedInteger,
            ..
        } => Ok(vec![shape_dimension(token)?]),
        Expression::Parenthesized { inner, .. } => shape_of(inner),
        Expression::Array { elements, .. } | Expression::Tuple { elements, .. } => {
            let mut shape = Vec::new();
            for element in elements {
                if let Expression::Terminal {
                    token,
                    terminal_type: crate::TerminalType::UnsignedInteger,
                    ..
                } = element
                {
                    shape.push(shape_dimension(token)?);
                }
            }
            Ok(shape)
        }
        _ => Ok(Vec::new()),
    }
}

fn shape_dimension(token: &rumoca_core::Token) -> DeriveResult<usize> {
    token.text.parse().map_err(|_| {
        Box::new(ModificationDeriveError::MalformedShapeDimension {
            token: token.clone(),
        })
    })
}
