//! What a function's variables hold while it runs (MLS 3.7 §12.4.4).
//!
//! A scalar output or local declared without a binding has no value until
//! something assigns it, and MLS 3.7 §12.4.4 makes only a *use* of such a
//! value an error. So "no value" is held the way a value is: an assignment,
//! a declaration equation, an argument, an output or a record field hands it
//! on unchanged, and only computing with it is refused, by the name of the
//! variable nothing assigned, through [`Held::present`]. It never leaves the
//! interpreter: what a call gives back to the model passes the same gate,
//! after any selection of one field.

use std::borrow::Cow;

use super::*;

/// What one variable of a running function holds, or what a copy hands on.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Held {
    /// A value.
    Value(Value),
    /// No value: nothing assigned the variable of this name on this path.
    Absent(String),
    /// A record at least one of whose fields has no value.
    Record(IndexMap<String, Held>),
    /// The outputs of a call with several, at least one of them without a
    /// value.
    Outputs(Vec<Held>),
}

impl From<Value> for Held {
    fn from(value: Value) -> Self {
        Self::Value(value)
    }
}

impl Held {
    /// The record of `fields`; a plain record value when every field has one.
    pub(crate) fn record(fields: IndexMap<String, Held>) -> Self {
        if !fields.values().all(Self::is_value) {
            return Self::Record(fields);
        }
        let values = fields
            .into_iter()
            .filter_map(|(name, field)| field.into_value().map(|value| (name, value)))
            .collect();
        Self::Value(Value::Record(values))
    }

    /// The outputs of a call with several; a plain array of their values
    /// when every output has one, as before.
    pub(crate) fn outputs(outputs: Vec<Held>) -> Self {
        if !outputs.iter().all(Self::is_value) {
            return Self::Outputs(outputs);
        }
        let values = outputs.into_iter().filter_map(Self::into_value).collect();
        Self::Value(Value::Array(values))
    }

    fn is_value(&self) -> bool {
        matches!(self, Self::Value(_))
    }

    fn into_value(self) -> Option<Value> {
        match self {
            Self::Value(value) => Some(value),
            _ => None,
        }
    }

    /// The value to compute with. This is the one place a missing value is
    /// refused: by the name of the variable nothing assigned, also when it
    /// is a field of a record or one output of several.
    pub(crate) fn present(self, span: Span) -> Result<Value, EvalError> {
        match self {
            Self::Value(value) => Ok(value),
            Self::Absent(name) => Err(EvalError::Absent { name, span }),
            Self::Record(fields) => fields
                .into_iter()
                .map(|(name, field)| field.present(span).map(|value| (name, value)))
                .collect::<Result<_, _>>()
                .map(Value::Record),
            Self::Outputs(outputs) => outputs
                .into_iter()
                .map(|output| output.present(span))
                .collect::<Result<_, _>>()
                .map(Value::Array),
        }
    }

    /// The field `field` of a record, handed on unchanged; `None` when this
    /// is no record or has no such field.
    pub(crate) fn field(&self, field: &str) -> Option<Held> {
        match self {
            Self::Value(Value::Record(fields)) => fields.get(field).cloned().map(Self::Value),
            Self::Record(fields) => fields.get(field).cloned(),
            _ => None,
        }
    }

    /// The fields of a record, to write one of them; `None` when this is no
    /// record. Call [`Held::settle`] once the write is done. Only needed
    /// where a field gets or loses its value: a value written into a record
    /// of values goes straight in.
    pub(crate) fn fields_mut(&mut self) -> Option<&mut IndexMap<String, Held>> {
        if let Self::Value(Value::Record(fields)) = self {
            let fields = std::mem::take(fields)
                .into_iter()
                .map(|(name, value)| (name, Self::Value(value)))
                .collect();
            *self = Self::Record(fields);
        }
        match self {
            Self::Record(fields) => Some(fields),
            _ => None,
        }
    }

    /// Back to a plain record value after a field write, if every field has
    /// a value now.
    pub(crate) fn settle(&mut self) {
        if let Self::Record(fields) = self {
            *self = Self::record(std::mem::take(fields));
        }
    }

    /// The value, when this holds one.
    pub(crate) fn as_value(&self) -> Option<&Value> {
        match self {
            Self::Value(value) => Some(value),
            _ => None,
        }
    }

    /// The kind of thing held, for a message.
    pub(crate) fn type_name(&self) -> &'static str {
        match self {
            Self::Value(value) => value.type_name(),
            Self::Absent(_) => "absent value",
            Self::Record(_) => "Record",
            Self::Outputs(_) => "Array",
        }
    }
}

/// The slot of one variable of a running function.
///
/// A slot is the size of a [`Value`]: the two other cases fit into the
/// value's unused tags, so a function whose variables all hold values
/// stores and reads them as plain values. The cases are read only through
/// [`Slot::value`] and [`Slot::held`], which name a variable nothing
/// assigned; no value stands in for a missing one.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Slot {
    /// A value.
    Value(Value),
    /// A scalar declared without a binding that nothing has assigned yet.
    /// Its name is only made when it is read, so a local assigned before
    /// any read allocates none.
    Unset,
    /// What a copy handed on that is not one value: none, a record with a
    /// field without one, or several outputs.
    Held(Box<Held>),
}

impl From<Value> for Slot {
    fn from(value: Value) -> Self {
        Self::Value(value)
    }
}

impl From<Held> for Slot {
    fn from(held: Held) -> Self {
        match held {
            Held::Value(value) => Self::Value(value),
            other => Self::Held(Box::new(other)),
        }
    }
}

impl Slot {
    /// What the slot of the variable `name` hands on when it is copied.
    pub(crate) fn held(&self, name: &str) -> Held {
        match self {
            Self::Value(value) => Held::Value(value.clone()),
            Self::Unset => Held::Absent(name.to_string()),
            Self::Held(held) => (**held).clone(),
        }
    }

    /// What the slot of the variable `name` hands on, taken out of it.
    pub(crate) fn into_held(self, name: &str) -> Held {
        match self {
            Self::Value(value) => Held::Value(value),
            Self::Unset => Held::Absent(name.to_string()),
            Self::Held(held) => *held,
        }
    }

    /// The value of the variable `name`, taken out of the slot; a missing one
    /// is refused by [`Held::present`].
    pub(crate) fn into_value(self, name: &str, span: Span) -> Result<Value, EvalError> {
        match self {
            Self::Value(value) => Ok(value),
            other => other.into_held(name).present(span),
        }
    }

    /// The value of the variable `name` to compute with, borrowed when the
    /// slot holds one; a missing one is refused by [`Held::present`].
    #[inline]
    pub(crate) fn value(&self, name: &str, span: Span) -> Result<Cow<'_, Value>, EvalError> {
        match self {
            Self::Value(value) => Ok(Cow::Borrowed(value)),
            other => other.held(name).present(span).map(Cow::Owned),
        }
    }

    /// The value, to write an element of it in place; `None` when the slot
    /// holds no value.
    pub(crate) fn value_mut(&mut self) -> Option<&mut Value> {
        match self {
            Self::Value(value) => Some(value),
            _ => None,
        }
    }

    /// The kind of thing held, for a message.
    pub(crate) fn type_name(&self) -> &'static str {
        match self {
            Self::Value(value) => value.type_name(),
            Self::Unset => "absent value",
            Self::Held(held) => held.type_name(),
        }
    }
}
