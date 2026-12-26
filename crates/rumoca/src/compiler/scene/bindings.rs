//! Modelica modifiers apply to the declaration of an array, not to a single
//! indexed occurrence. Preserve the array axes when grouping occurrence rows.
use std::collections::BTreeMap;

use minijinja::{Environment, Error, ErrorKind, UndefinedBehavior, context};
use serde::Serialize;

use super::{SceneContract, SceneManifest, SceneParticipant};

#[derive(Default, Serialize)]
struct Member {
    children: BTreeMap<String, Member>,
    rows: Rows,
}

#[derive(Default, Serialize)]
#[serde(untagged)]
enum Rows {
    #[default]
    Empty,
    Index(usize),
    Axis(Vec<Rows>),
}

impl Rows {
    // Modifiers must be rectangular even if a conditional member is absent
    // from only some of the owners.
    fn check_axes(&self, shape: &mut Vec<usize>, axis: usize) -> Result<(), Error> {
        let width = match self {
            Self::Axis(rows) => rows.len(),
            Self::Index(_) => 0,
            Self::Empty => return Err(invalid("empty array member in a modifier")),
        };
        if shape.len() == axis {
            shape.push(width);
        } else if shape[axis] != width {
            return Err(invalid("non-rectangular array in a modifier"));
        }
        if let Self::Axis(rows) = self {
            for row in rows {
                row.check_axes(shape, axis + 1)?;
            }
        }
        Ok(())
    }

    fn insert(&mut self, path: &[i64], row: usize) -> Result<(), Error> {
        let Some((&index, rest)) = path.split_first() else {
            if !matches!(self, Self::Empty) {
                return Err(invalid("duplicate occurrence in a modifier"));
            }
            *self = Self::Index(row);
            return Ok(());
        };
        if matches!(self, Self::Empty) {
            *self = Self::Axis(Vec::new());
        }
        let Self::Axis(values) = self else {
            return Err(invalid("inconsistent occurrence rank in a modifier"));
        };
        let index = usize::try_from(index).map_err(|_| invalid("invalid occurrence index"))?;
        if index == values.len() + 1 {
            values.push(Self::Empty);
        }
        if index == 0 || index != values.len() {
            return Err(invalid("non-contiguous array in a modifier"));
        }
        values[index - 1].insert(rest, row)
    }
}

fn invalid(reason: &str) -> Error {
    Error::new(ErrorKind::InvalidOperation, reason.to_owned())
}

fn members(participants: &[&SceneParticipant]) -> Result<BTreeMap<String, Member>, Error> {
    let mut root = Member::default();
    for (i, participant) in participants.iter().enumerate() {
        let mut member = &mut root;
        let mut indices = Vec::new();
        for (name, subscripts) in &participant.occurrence.parts {
            member = member.children.entry(name.clone()).or_default();
            indices.extend_from_slice(subscripts);
        }
        member.rows.insert(&indices, i + 1)?;
    }
    let mut stack = vec![&root];
    while let Some(member) = stack.pop() {
        if !matches!(member.rows, Rows::Empty) {
            member.rows.check_axes(&mut Vec::new(), 0)?;
        }
        stack.extend(member.children.values());
    }
    Ok(root.children)
}

impl SceneManifest {
    /// Render library-owned assembly source from ordered roles and one-based,
    /// structured occurrence rows. The compiler has no world-specific wiring.
    pub fn render_template(&self, contract: &SceneContract, source: &str) -> Result<String, Error> {
        let mut groups = BTreeMap::<_, Vec<_>>::new();
        for name in contract.roles.keys() {
            groups.insert(name, Vec::new());
        }
        for participant in &self.participants {
            for role in &participant.roles {
                groups.entry(role).or_default().push(participant);
            }
        }
        let mut bindings = BTreeMap::new();
        for name in &contract.bindings {
            let group = groups
                .get(name)
                .ok_or_else(|| invalid("unknown binding role"))?;
            bindings.insert(name, members(group)?);
        }
        let mut env = Environment::new();
        env.set_undefined_behavior(UndefinedBehavior::Strict);
        env.set_trim_blocks(true);
        env.set_lstrip_blocks(true);
        env.add_function("reject", |message: String| -> Result<(), Error> {
            Err(invalid(&message))
        });
        env.render_str(
            source,
            context! { scene => self, groups => groups, bindings => bindings },
        )
    }
}
