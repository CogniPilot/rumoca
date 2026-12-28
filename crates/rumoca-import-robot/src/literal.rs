// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Numeric Modelica literals. Check ranks, finiteness and identifiers before emission.
use anyhow::{Result, ensure};
use std::fmt::Write;

pub trait Literal {
    const TYPE: &'static str;
    fn dimensions(&self) -> Vec<usize>;
    fn write_to(&self, text: &mut String) -> Result<()>;
    fn literal(&self) -> Result<String> {
        let mut text = String::new();
        self.write_to(&mut text)?;
        Ok(text)
    }
}

impl Literal for f64 {
    const TYPE: &'static str = "Real";
    fn dimensions(&self) -> Vec<usize> {
        Vec::new()
    }
    fn write_to(&self, text: &mut String) -> Result<()> {
        ensure!(
            self.is_finite(),
            "Modelica requires finite numeric literals"
        );
        write!(text, "{self:?}")?;
        Ok(())
    }
}

macro_rules! integer {
    ($ty:ty) => {
        impl Literal for $ty {
            const TYPE: &'static str = "Integer";
            fn dimensions(&self) -> Vec<usize> {
                Vec::new()
            }
            fn write_to(&self, text: &mut String) -> Result<()> {
                write!(text, "{self}")?;
                Ok(())
            }
        }
    };
}
integer!(i32);
integer!(usize);

impl<T: Literal> Literal for [T] {
    const TYPE: &'static str = T::TYPE;
    fn dimensions(&self) -> Vec<usize> {
        let mut shape = vec![self.len()];
        if let Some(value) = self.first() {
            shape.extend(value.dimensions());
        }
        shape
    }
    fn write_to(&self, text: &mut String) -> Result<()> {
        ensure!(
            !self.is_empty(),
            "cannot infer type of an empty Modelica array"
        );
        let tail = self[0].dimensions();
        let mut line = text.len();
        text.push('{');
        for (i, v) in self.iter().enumerate() {
            ensure!(v.dimensions() == tail, "ragged Modelica array");
            if i > 0 {
                text.push(',');
            }
            if i > 0 && (text.len() - line > 90 || tail.len() > 1) {
                text.push_str("\n    ");
                line = text.len();
            }
            v.write_to(text)?;
        }
        text.push('}');
        Ok(())
    }
}

impl<T: Literal, const N: usize> Literal for [T; N] {
    const TYPE: &'static str = T::TYPE;
    fn dimensions(&self) -> Vec<usize> {
        self.as_slice().dimensions()
    }
    fn write_to(&self, text: &mut String) -> Result<()> {
        self.as_slice().write_to(text)
    }
}

impl<T: Literal> Literal for Vec<T> {
    const TYPE: &'static str = T::TYPE;
    fn dimensions(&self) -> Vec<usize> {
        self.as_slice().dimensions()
    }
    fn write_to(&self, text: &mut String) -> Result<()> {
        self.as_slice().write_to(text)
    }
}

pub fn constant<T: Literal + ?Sized>(text: &mut String, name: &str, data: &T) -> Result<()> {
    ensure!(
        rumoca_core::is_plain_identifier(name),
        "invalid constant name {name}"
    );
    write!(text, "  constant {} {name}", T::TYPE)?;
    let dims = data.dimensions();
    if !dims.is_empty() {
        let names: Vec<_> = dims.iter().map(usize::to_string).collect();
        write!(text, "[{}]", names.join(","))?;
    }
    text.push_str(" = ");
    data.write_to(text)?;
    text.push_str(";\n");
    Ok(())
}
