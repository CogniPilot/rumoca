//! Record outputs and locals assigned field by field (MLS 3.6 §11.2.1,
//! §12.4.4), against the field layout of the record's constructor.

use super::*;

/// One declared field of a record, from its record constructor's input
/// (MLS 3.6 §12.6).
#[derive(Debug, Clone)]
pub(super) struct RecordField {
    name: String,
    /// The field's predefined scalar type, the target of a write's
    /// conversion; `None` for a field of another type.
    declared: Option<DeclaredScalar>,
    /// The field declares a default, which this interpreter does not evaluate.
    defaulted: bool,
    /// The field is itself a record.
    record: bool,
}

impl RecordField {
    /// Why this field, never written, has no value.
    fn missing_value(&self) -> &'static str {
        if self.defaulted {
            "has only its declared default, which is not evaluated here"
        } else {
            "has no value"
        }
    }
}

impl FunctionEnv {
    /// Write `value` into the field `fields` of the record output or local
    /// `root`, converted to the field's declared type, or no value when it
    /// hands on none (MLS 3.7 §12.4.4); `Ok(false)` when
    /// `root` has no declared field layout, the field is not declared, or the
    /// target is a field of a nested record.
    pub(super) fn set_field(
        &mut self,
        root: &str,
        fields: &[ComponentRefPart],
        value: Held,
        span: Span,
    ) -> Result<bool, EvalError> {
        let [field] = fields else {
            return Ok(false);
        };
        let Some(Some(layout)) = self.record_layouts.get(root) else {
            return Ok(false);
        };
        let Some(declared) = layout
            .iter()
            .find(|declared| declared.name == field.ident && !declared.record)
        else {
            return Ok(false);
        };
        let value = match (declared.declared, value) {
            (Some(declared), Held::Value(value)) => Held::Value(declared.convert(value, span)?),
            (_, value) => value,
        };
        let slot = match self.outputs.get_mut(root) {
            Some(slot) => slot,
            None => match self.locals.get_mut(root) {
                Some(slot) => slot,
                None => return Ok(false),
            },
        };
        let value = match (&mut *slot, value) {
            // A value written into a record of values: one insert.
            (Slot::Value(Value::Record(record)), Held::Value(value)) => {
                record.insert(field.ident.clone(), value);
                return Ok(true);
            }
            (_, value) => value,
        };
        // A field gets or loses its value: the record goes through `Held`.
        let mut held = match std::mem::replace(slot, Slot::Unset) {
            Slot::Value(record) => Held::Value(record),
            Slot::Held(held) => *held,
            Slot::Unset => return Ok(false),
        };
        let Some(record) = held.fields_mut() else {
            *slot = Slot::from(held);
            return Ok(false);
        };
        record.insert(field.ident.clone(), value);
        held.settle();
        *slot = Slot::from(held);
        Ok(true)
    }

    /// The record `name` once every declared field has been written, in
    /// declaration order (MLS 3.6 §12.4.4), a field written with no value
    /// handed on as none; what the slot holds for a name with no tracked record
    /// layout.
    pub(super) fn complete_record(
        &self,
        name: &str,
        slot: &Slot,
        span: Span,
    ) -> Result<Held, EvalError> {
        let unproven = |reason: String| EvalError::UnsupportedExpression {
            kind: format!("record `{name}`: {reason}"),
            span,
        };
        let layout = match self.record_layouts.get(name) {
            None => return Ok(slot.held(name)),
            Some(None) => {
                return match slot {
                    Slot::Value(Value::Record(fields)) if fields.is_empty() => {
                        Err(unproven("no declared field layout is in scope".to_string()))
                    }
                    _ => Ok(slot.held(name)),
                };
            }
            Some(Some(layout)) => layout,
        };
        let missing = |field: &RecordField| {
            unproven(format!("field `{}` {}", field.name, field.missing_value()))
        };
        // The usual case, every field with a value, builds one record of
        // values; only a record holding a field without one goes field by
        // field through `Held`.
        if let Slot::Value(Value::Record(record)) = slot {
            let mut complete = IndexMap::with_capacity(layout.len());
            for field in layout {
                let field_value = record.get(&field.name).ok_or_else(|| missing(field))?;
                complete.insert(field.name.clone(), field_value.clone());
            }
            return Ok(Held::Value(Value::Record(complete)));
        }
        let value = match slot {
            Slot::Held(held) if matches!(**held, Held::Record(_)) => held,
            other => return Err(unproven(format!("holds a {}", other.type_name()))),
        };
        let mut complete = IndexMap::with_capacity(layout.len());
        for field in layout {
            let field_value = value.field(&field.name).ok_or_else(|| missing(field))?;
            complete.insert(field.name.clone(), field_value);
        }
        Ok(Held::record(complete))
    }
}

/// The declared field layout of the scalar record `param`, from its record
/// constructor in scope (MLS 3.6 §12.6).
pub(super) fn record_layout(
    param: &rumoca_core::FunctionParam,
    eval: &EvalState<'_>,
) -> Option<Vec<RecordField>> {
    let constructor = eval
        .ctx
        .get_function(&param.type_name)
        .filter(|function| function.is_constructor)?;
    let predefined = eval.ctx.predefined_types();
    Some(
        constructor
            .inputs
            .iter()
            .map(|field| RecordField {
                name: field.name.clone(),
                declared: predefined
                    .and_then(|predefined| DeclaredScalar::of(&field.effective_type, &predefined)),
                defaulted: field.default.is_some(),
                record: field.type_class == Some(rumoca_core::ClassType::Record),
            })
            .collect(),
    )
}
