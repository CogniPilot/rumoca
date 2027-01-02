//! A compact construction witness for the initialized state of a GALEC block.
//! Whole-array writes and rectangular loop coverage are kept symbolic. The
//! intersection of every possible conditional arm must be covered; a write
//! in only one arm is never enough.

use crate::ast::{
    Block, Condition, Dimension, Expression, InterfaceKind, Name, Reference, Spanned, Statement,
    TypeRef, VariableDeclaration,
};
use crate::package::CheckedAlgorithmBlock;
use rumoca_core::Span;
use std::collections::{BTreeMap, BTreeSet};

/// A writable declaration for which Startup has not established full coverage.
#[derive(Debug, thiserror::Error)]
#[error("block state {name} not definitely assigned by Startup")]
pub struct StartupInitializationError {
    pub name: String,
    pub span: Span,
}

/// A witness correlated to the exact block; it cannot be constructed from a
/// list of asserted writes or reused with a different block.
#[derive(Debug)]
pub struct StartupInitialization<'a> {
    block: &'a CheckedAlgorithmBlock,
}

type Axis = (i64, i64);
type Rectangle = Vec<Axis>;
type Coverage = BTreeMap<String, Vec<Rectangle>>;
type Shapes = BTreeMap<String, Vec<i64>>;
type Iterators = Vec<(String, Axis)>;

fn key(name: &Name) -> String {
    match name {
        Name::Ident(..) => name.lexeme().to_owned(),
        Name::Quoted(..) => format!("'{}'", name.lexeme()),
    }
}

impl<'a> StartupInitialization<'a> {
    /// Prove every writable, primitive block declaration initialized. State
    /// compartments are conservatively refused until their nested domain
    /// coverage is modeled. This is an executable refinement witness, not a
    /// complete GALEC language validator.
    pub fn construct(
        checked: &'a CheckedAlgorithmBlock,
    ) -> Result<Self, StartupInitializationError> {
        let block = checked.block();
        let mut required = Vec::new();
        let mut shapes = Shapes::new();
        for variable in &block.interface {
            register(
                &variable.decl,
                variable.kind == InterfaceKind::Output,
                &mut shapes,
                &mut required,
            )?;
        }
        for protected in &block.protected {
            register(&protected.decl, true, &mut shapes, &mut required)?;
        }
        let mut iterators = Vec::new();
        let coverage = collect(&block.startup.statements, &shapes, &mut iterators);
        for decl in required {
            let name = key(&decl.name);
            let rectangles = coverage.get(&name).map_or(&[][..], Vec::as_slice);
            if !covers(&shapes[&name], rectangles) {
                return Err(missing(decl));
            }
        }
        Ok(Self { block: checked })
    }

    pub fn block(&self) -> &Block {
        self.block.block()
    }
}

fn missing(decl: &VariableDeclaration) -> StartupInitializationError {
    StartupInitializationError {
        name: key(&decl.name),
        span: decl.span,
    }
}

fn register<'a>(
    decl: &'a VariableDeclaration,
    writable: bool,
    shapes: &mut Shapes,
    required: &mut Vec<&'a VariableDeclaration>,
) -> Result<(), StartupInitializationError> {
    if !matches!(decl.ty, TypeRef::Primitive(_)) {
        return Err(missing(decl));
    }
    let dims = decl
        .dimensions
        .iter()
        .map(|dimension| match dimension {
            Dimension::Expr(expression) => {
                crate::static_integer::evaluate(expression, &|_, _| None).filter(|n| *n > 0)
            }
            Dimension::Derived => None,
        })
        .collect::<Option<Vec<_>>>()
        .ok_or_else(|| missing(decl))?;
    shapes.insert(key(&decl.name), dims);
    if writable {
        required.push(decl);
    }
    Ok(())
}

fn constant(expression: &Expression, shapes: &Shapes) -> Option<i64> {
    crate::static_integer::evaluate(expression, &|reference, axis| {
        let Reference::State(parts) = reference else {
            return None;
        };
        let [part] = parts.as_slice() else {
            return None;
        };
        if !part.subscripts.is_empty() {
            return None;
        }
        shapes.get(&key(&part.name))?.get(axis).copied()
    })
}

fn collect(
    statements: &[Spanned<Statement>],
    shapes: &Shapes,
    iterators: &mut Iterators,
) -> Coverage {
    let mut result = Coverage::new();
    for statement in statements {
        match &statement.node {
            Statement::Assignment { target, .. } => write(&mut result, target, shapes, iterators),
            Statement::MultiAssignment { targets, .. } => {
                for target in targets {
                    write(&mut result, target, shapes, iterators);
                }
            }
            Statement::If(statement) => {
                if let [branch] = statement.branches.as_slice()
                    && matches!(
                        branch.condition,
                        Condition::Expression(Expression::Bool(true))
                    )
                {
                    union(&mut result, collect(&branch.body, shapes, iterators));
                } else if iterators.is_empty()
                    && let Some(else_body) = &statement.else_body
                {
                    // A conditional inside a loop may select different arms
                    // per iterator binding. Intersecting their already ranged
                    // images could falsely cover, e.g. a[i,j] vs a[j,i].
                    // Refuse that unresolved binding correlation.
                    let mut definite = collect(else_body, shapes, iterators);
                    for branch in &statement.branches {
                        definite = intersection(definite, collect(&branch.body, shapes, iterators));
                    }
                    union(&mut result, definite);
                }
            }
            Statement::For(loop_) => {
                let range = constant(&loop_.start, shapes)
                    .zip(constant(&loop_.stop, shapes))
                    .zip(
                        loop_
                            .step
                            .as_ref()
                            .map_or(Some(1), |step| constant(step, shapes)),
                    );
                if let (Some(iterator), Some(((first, last), step))) = (&loop_.iterator, range)
                    && ((step == 1 && first <= last) || (step == -1 && first >= last))
                {
                    iterators.push((key(iterator), (first.min(last), first.max(last))));
                    union(&mut result, collect(&loop_.body, shapes, iterators));
                    iterators.pop();
                }
            }
            _ => {}
        }
    }
    result
}

fn write(result: &mut Coverage, target: &Reference, shapes: &Shapes, iterators: &Iterators) {
    let Reference::State(parts) = target else {
        return;
    };
    let [part] = parts.as_slice() else {
        return;
    };
    let name = key(&part.name);
    let Some(shape) = shapes.get(&name) else {
        return;
    };
    let mut used = BTreeSet::new();
    let region = if part.subscripts.is_empty() {
        Some(shape.iter().map(|size| (1, *size)).collect())
    } else if part.subscripts.len() == shape.len() {
        part.subscripts
            .iter()
            .zip(shape)
            .map(|(subscript, size)| {
                let axis = if let Some(index) = constant(subscript, shapes) {
                    (index, index)
                } else if let Expression::Ref(Reference::Local(local)) = subscript {
                    if !local.subscripts.is_empty() {
                        return None;
                    }
                    let position = iterators
                        .iter()
                        .rposition(|(name, _)| name == &key(&local.name))?;
                    // a[i,i] covers a diagonal, not the Cartesian product
                    if !used.insert(position) {
                        return None;
                    }
                    iterators[position].1
                } else {
                    return None;
                };
                (axis.0 >= 1 && axis.1 <= *size).then_some(axis)
            })
            .collect::<Option<Rectangle>>()
    } else {
        None
    };
    if let Some(region) = region {
        result.entry(name).or_default().push(region);
    }
}

fn union(to: &mut Coverage, from: Coverage) {
    for (key, rectangles) in from {
        to.entry(key).or_default().extend(rectangles);
    }
}

fn intersection(a: Coverage, b: Coverage) -> Coverage {
    let mut result = Coverage::new();
    for (name, rectangles) in a {
        if let Some(other) = b.get(&name) {
            for left in rectangles {
                for right in other {
                    if let Some(region) = left
                        .iter()
                        .zip(right)
                        .map(|(a, b)| {
                            let axis = (a.0.max(b.0), a.1.min(b.1));
                            (axis.0 <= axis.1).then_some(axis)
                        })
                        .collect::<Option<Rectangle>>()
                    {
                        result.entry(name.clone()).or_default().push(region);
                    }
                }
            }
        }
    }
    result
}

/// Partition only at interval boundaries. This is symbolic rectangular
/// coverage, independent of the number of tensor elements.
fn covers(shape: &[i64], rectangles: &[Rectangle]) -> bool {
    fn visit(axis: usize, shape: &[i64], regions: &[&Rectangle]) -> bool {
        if regions.is_empty() {
            return false;
        }
        if axis == shape.len() {
            return true;
        }
        if regions.iter().any(|region| {
            region[axis..]
                .iter()
                .zip(&shape[axis..])
                .all(|(extent, size)| *extent == (1, *size))
        }) {
            return true;
        }
        let mut edges = BTreeSet::from([1_i128, i128::from(shape[axis]) + 1]);
        for region in regions {
            edges.insert(i128::from(region[axis].0));
            edges.insert(i128::from(region[axis].1) + 1);
        }
        let edges: Vec<_> = edges.into_iter().collect();
        edges.windows(2).all(|edge| {
            let active = regions
                .iter()
                .copied()
                .filter(|region| {
                    i128::from(region[axis].0) <= edge[0]
                        && i128::from(region[axis].1) >= edge[1] - 1
                })
                .collect::<Vec<_>>();
            visit(axis + 1, shape, &active)
        })
    }
    visit(0, shape, &rectangles.iter().collect::<Vec<_>>())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rectangular_cover_is_compact_and_requires_every_axis() {
        let size = 1_000_000_000;
        let shape = [size, size];
        assert!(covers(&shape, &[vec![(1, size), (1, size)]]));
        assert!(!covers(&shape, &[vec![(1, size), (1, 1)]]));
        assert!(covers(
            &shape,
            &[
                vec![(1, size / 2), (1, size)],
                vec![(size / 2 + 1, size), (1, size)],
            ]
        ));
    }

    #[test]
    fn a_written_matrix_row_is_not_a_whole_state_proof() {
        use crate::ast::{ForLoop, InterfaceVariable, RefPart, ScalarType};

        let mut block = Block::new(Name::ident("G"));
        let mut decl = VariableDeclaration::scalar(ScalarType::Real, Name::ident("y"));
        decl.dimensions = vec![
            Dimension::Expr(Expression::Integer(2)),
            Dimension::Expr(Expression::Integer(2)),
        ];
        block.interface.push(InterfaceVariable {
            kind: InterfaceKind::Output,
            decl,
            start: None,
        });
        assert!(
            StartupInitialization::construct(
                &CheckedAlgorithmBlock::construct(block.clone()).unwrap()
            )
            .is_err()
        );
        let iterator = |name| Expression::Ref(Reference::local(Name::ident(name)));
        let part = |indices| {
            Reference::State(vec![RefPart {
                name: Name::ident("y"),
                subscripts: indices,
                span: Span::DUMMY,
            }])
        };
        let write = |indices| {
            Spanned::dummy(Statement::Assignment {
                target: part(indices),
                value: Expression::Real(0.0),
            })
        };
        let loop_ = |name, body| {
            Spanned::dummy(Statement::for_loop(ForLoop::new(
                Some(Name::ident(name)),
                Expression::Integer(1),
                None,
                Expression::Integer(2),
                body,
            )))
        };
        block.startup.statements =
            vec![loop_("i", vec![write(vec![iterator("i"), iterator("i")])])];
        assert!(
            StartupInitialization::construct(
                &CheckedAlgorithmBlock::construct(block.clone()).unwrap()
            )
            .is_err(),
            "diagonal only"
        );
        block.startup.statements = vec![loop_(
            "i",
            vec![loop_("j", vec![write(vec![iterator("i"), iterator("j")])])],
        )];
        assert!(
            StartupInitialization::construct(
                &CheckedAlgorithmBlock::construct(block.clone()).unwrap()
            )
            .is_ok(),
            "entire Cartesian product"
        );
    }

    #[test]
    fn conditional_intersection_retains_only_common_regions() {
        let a = Coverage::from([("y".into(), vec![vec![(1, 3)]])]);
        let b = Coverage::from([("y".into(), vec![vec![(2, 4)]])]);
        assert_eq!(intersection(a, b)["y"], [vec![(2, 3)]]);
    }
}
