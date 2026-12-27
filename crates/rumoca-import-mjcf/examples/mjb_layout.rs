// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Maintainer tool. Translate the pinned field list into a portable wire layout.
//! The importer uses the checked-in layout and needs no headers or C toolchain.
use anyhow::{Context, Result, bail, ensure};
use sha2::{Digest, Sha256};
use std::{env, fs};

const HEADER: &str = "f5bde770caf11a082b4d9fdb3aeb6bf230172daf96e73ae4a87fde0ceb2f8588";

fn rows<'a>(text: &'a str, name: &str) -> Result<Vec<&'a str>> {
    let mut it = text
        .lines()
        .skip_while(|l| l.split_whitespace().take(2).ne(["#define", name]));
    it.next().with_context(|| format!("missing {name}"))?;
    let mut out = Vec::new();
    for line in it {
        let entry = line.trim_end_matches('\\').trim();
        if entry.starts_with("MJMODEL_POINTERS_") {
            out.extend(rows(text, entry)?);
        } else {
            let fields = entry.split_once('(').and_then(|(_, s)| s.strip_suffix(')'));
            out.push(
                fields
                    .with_context(|| format!("invalid entry {entry}"))?
                    .trim(),
            );
        }
        if !line.ends_with('\\') {
            break;
        }
    }
    Ok(out)
}

fn width(spec: &str) -> String {
    // Fixed parameter widths from mjmodel.h and mjtTextureRole in mjtype.h.
    match spec {
        "mjNBIAS" | "mjNDYN" | "mjNGAIN" | "mjNTEXROLE" => "10".into(),
        "mjNEQDATA" | "mjNFLUID" => "12".into(),
        "mjNIMP" => "5".into(),
        "mjNREF" | "mjNPOLY" => "2".into(),
        "mjNSENS" => "3".into(),
        other => other.replace("MJ_M(", "").replace(')', ""),
    }
}

fn main() -> Result<()> {
    let text = fs::read_to_string(env::args_os().nth(1).context("pass mjxmacro.h")?)?;
    ensure!(
        format!("{:x}", Sha256::digest(&text)) == HEADER,
        "expected MuJoCo 3.17.0 mjxmacro.h"
    );
    let sizes = rows(&text, "MJMODEL_SIZES")?;
    let entries = rows(&text, "MJMODEL_POINTERS")?;
    ensure!(
        sizes.len() == 98 && entries.len() == 485,
        "incomplete field list"
    );
    println!("# SPDX-License-Identifier: Apache-2.0");
    println!("# Copyright 2021 DeepMind Technologies Limited");
    println!("# Adapted by CogniPilot Foundation from MuJoCo 3.17.0 include/mujoco/mjxmacro.h");
    println!("# Converted into a Rust reader layout by examples/mjb_layout.rs");
    println!("{}", sizes.join(" "));
    for entry in entries {
        let fields = entry.split(',').map(str::trim).collect::<Vec<_>>();
        let [kind, name, count, columns] = fields.as_slice() else {
            bail!("bad field {entry}");
        };
        let ty = match *kind {
            "mjtBool" | "mjtByte" | "char" => "u8",
            "int" => "i32",
            "float" => "f32",
            "mjtNum" => "f64",
            "mjtSize" => "i64",
            _ => bail!("unknown type {kind}"),
        };
        println!("{name} {ty} {count} {}", width(columns));
    }
    Ok(())
}
