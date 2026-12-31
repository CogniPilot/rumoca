//! Compile the Modelica sample outside the source tree.
use std::{env, fs, path::PathBuf};

// Each group compiles its classes and adds one entry per class to the list that
// `src/rules.rs` expands.
macro_rules! terrain_models {
    ($group:ident; $($name:ident: $class:ident $(.$sub:ident)? ($($input:ident),*) -> ($($output:ident),*);)*) => {
        pub(crate) fn $group(rules: &mut String)->Result<(), Box<dyn std::error::Error>> {
            $(
                crate::compile(stringify!($class),concat!("" $(,".",stringify!($sub))?),concat!(stringify!($name),".rs"))?;
                rules.push_str(stringify!(terrain_rule! { $name($($input),*) -> ($($output),*) }));
                rules.push('\n');
            )*
            Ok(())
        }
    };
}
mod bindings;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    println!("cargo:rerun-if-changed=bindings.rs");
    println!("cargo:rustc-check-cfg=cfg(terrain_survey)");
    compile("RoofProfile", ".Sample", "kernel.rs")?;
    compile("RoofProfile", ".Predict", "predict.rs")?;
    let mut rules = String::new();
    bindings::city(&mut rules)?;
    if cfg!(feature = "survey") && env::var("CARGO_CFG_TARGET_ARCH")? != "wasm32" {
        println!("cargo:rustc-cfg=terrain_survey");
        compile("ParkedVehicle", ".Sample", "vehicle_net.rs")?;
        compile("ParkedVehicle", ".Probability", "vehicle_probability.rs")?;
        bindings::survey(&mut rules)?;
    }
    fs::write(PathBuf::from(env::var("OUT_DIR")?).join("rules.rs"), rules)?;
    Ok(())
}

fn compile(
    package: &str,
    suffix: &str,
    destination: &str,
) -> Result<(), Box<dyn std::error::Error>> {
    let model = PathBuf::from(format!("../../modelica/Rumoca/Rendering/{package}.mo"));
    let class = format!("Rumoca.Rendering.{package}{suffix}");
    println!("cargo:rerun-if-changed={}", model.display());
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    #[cfg(feature = "native-runtime")]
    let code = rumoca_lab_codegen::rust_ode(&model, &class)?;
    #[cfg(not(feature = "native-runtime"))]
    let code = compile_external(&model, &class, &out)?;
    let kernel = code
        .trim_start()
        .strip_prefix("#![allow(dead_code, non_snake_case)]")
        .unwrap_or(&code);
    fs::write(out.join(destination), kernel)?;
    Ok(())
}

#[cfg(not(feature = "native-runtime"))]
fn compile_external(
    model: &std::path::Path,
    class: &str,
    out: &std::path::Path,
) -> Result<String, Box<dyn std::error::Error>> {
    println!("cargo:rerun-if-env-changed=RUMOCA");
    let compiler = env::var_os("RUMOCA").unwrap_or_else(|| "rumoca".into());
    if std::path::Path::new(&compiler).is_absolute() {
        println!("cargo:rerun-if-changed={}", compiler.to_string_lossy());
    }
    // Isolate the standalone class from unrelated package siblings.
    let work = out.join(class.replace('.', "_"));
    fs::create_dir_all(&work)?;
    let source = work.join(model.file_name().ok_or("Missing Modelica file name")?);
    fs::copy(model, &source)?;
    let output = work.join(format!("{}_ode.rs", class.replace('.', "_")));
    if output.exists() {
        fs::remove_file(&output)?;
    }
    let result = std::process::Command::new(compiler)
        .env("RAYON_NUM_THREADS", "1")
        .args([
            "compile",
            source.to_str().ok_or("Invalid source path")?,
            "-m",
            class,
            "--target",
            "rust-ode",
            "-o",
        ])
        .arg(&work)
        .output()
        .expect("set RUMOCA to the built rumoca executable");
    if !result.status.success() {
        return Err(format!(
            "Rumoca compilation failed: {}",
            String::from_utf8_lossy(&result.stderr)
        )
        .into());
    }
    Ok(fs::read_to_string(output)?)
}
