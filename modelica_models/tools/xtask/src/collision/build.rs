use std::env;
use std::ffi::{OsStr, OsString};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use anyhow::{Context, Result, bail, ensure};
use roxmltree::Document;
use tempfile::tempdir;

use super::BUILD_TIMEOUT;
use crate::process;

pub struct Tools<'a> {
    pub root: &'a Path,
    pub source: PathBuf,
}

impl<'a> Tools<'a> {
    pub fn new(root: &'a Path) -> Self {
        Self {
            root,
            source: root.join("tools/collision_bench"),
        }
    }

    pub fn omc(&self) -> Command {
        command("MODELICA_MODELS_OMC", "OMC", "omc")
    }

    pub fn msl(&self) -> Result<Option<PathBuf>> {
        directory_override("MODELICA_MODELS_MSL")
    }

    pub fn modelica_distance(&self, output: &Path) -> Result<()> {
        let work = tempdir()?;
        let source = self.source.join("modelica");
        for name in ["generate.mos", "query.c", "kernel.h", "adapter.mk"] {
            fs::copy(source.join(name), work.path().join(name))?;
        }
        fs::copy(
            source.join("BenchKernels.mo.in"),
            work.path().join("BenchKernels.mo"),
        )?;
        let mut omc = self.omc();
        omc.current_dir(work.path())
            .env(
                "COLLISION_BENCH_PACKAGE",
                self.root.join("Collision/package.mo"),
            )
            .arg("generate.mos");
        if let Some(msl) = self.msl()? {
            omc.env("MODELICA_MODELS_MSL", msl);
        }
        run(&mut omc)?;
        run(
            Command::new(env::var_os("MAKE").unwrap_or_else(|| "make".into()))
                .current_dir(work.path())
                .args(["-j2", "-f", "adapter.mk", "modelica-collision-bench"])
                .arg(flag(
                    "CC=",
                    &env::var_os("CC").unwrap_or_else(|| "cc".into()),
                )),
        )?;
        fs::copy(work.path().join("modelica-collision-bench"), output)?;
        Ok(())
    }

    pub fn rumoca_distance(&self, output: &Path, lto: bool) -> Result<()> {
        let msl = self
            .msl()?
            .context("set MODELICA_MODELS_MSL to the MSL release directory")?;
        let headers = directory_override("FMI3_INCLUDE")?
            .context("set FMI3_INCLUDE to the FMI 3 C headers")?;
        let work = tempdir()?;
        let source = self.source.join("rumoca");
        let kernels = work.path().join("BenchKernels.mo");
        let model = work.path().join("CollisionQuery.mo");
        let query = work.path().join("query.c");
        fs::copy(self.source.join("modelica/BenchKernels.mo.in"), &kernels)?;
        fs::copy(source.join("CollisionQuery.mo.in"), &model)?;
        fs::copy(self.source.join("modelica/query.c"), &query)?;
        fs::copy(source.join("kernel.h"), work.path().join("kernel.h"))?;
        run(command("MODELICA_MODELS_RUMOCA", "RUMOCA", "rumoca")
            .current_dir(work.path())
            .arg("compile")
            .arg(&model)
            .args(["--model", "CollisionQuery", "--source-root"])
            .arg(&kernels)
            .arg("--source-root")
            .arg(self.root.join("Collision/package.mo"))
            .arg("--source-root")
            .arg(msl)
            .args(["--target", "fmi3", "--output", "export"]))?;
        let exported = work.path().join("export/CollisionQuery");
        let xml = fs::read_to_string(exported.join("modelDescription.xml"))?;
        fs::write(work.path().join("query_refs.h"), fmi_references(&xml)?)?;
        let sources = exported.join("sources");
        let mut inputs = fs::read_dir(&sources)?
            .collect::<std::io::Result<Vec<_>>>()?
            .into_iter()
            .map(|entry| entry.path())
            .filter(|path| path.extension() == Some(OsStr::new("c")))
            .collect::<Vec<_>>();
        inputs.sort();
        let mut compiler = cc();
        compiler.args([
            "-O3",
            "-ffp-contract=off",
            "-std=c11",
            "-DFMI3_OVERRIDE_FUNCTION_PREFIX=1",
        ]);
        if lto {
            compiler.arg("-flto");
        }
        run(compiler
            .arg("-I")
            .arg(&headers)
            .arg("-I")
            .arg(work.path())
            .arg("-I")
            .arg(&sources)
            .arg(query)
            .args(inputs)
            .args(["-lm", "-o"])
            .arg(output))?;
        Ok(())
    }

    pub fn mujoco(&self, source: &str, output: &Path) -> Result<()> {
        let sdk =
            directory_override("MUJOCO_DIR")?.context("set MUJOCO_DIR to the MuJoCo 4.0.1 SDK")?;
        let lib = ["lib/libmujoco.so.4.0.1", "libmujoco.so.4.0.1"]
            .map(|name| sdk.join(name))
            .into_iter()
            .find(|path| path.is_file())
            .context("MuJoCo SDK lacks libmujoco.so.4.0.1")?;
        run(cc()
            .args(["-O3", "-std=c11", "-Wall", "-Wextra", "-Werror", "-I"])
            .arg(sdk.join("include"))
            .arg(self.source.join(source))
            .arg(&lib)
            .arg(flag("-Wl,-rpath,", lib.parent().unwrap().as_os_str()))
            .args(["-lm", "-o"])
            .arg(output))?;
        Ok(())
    }

    pub fn bullet(&self, source: &str, output: &Path) -> Result<bool> {
        let mut double = env::var("BULLET_DOUBLE_PRECISION").as_deref() == Ok("1");
        let mut compiler = cxx();
        compiler.args([
            "-O3",
            "-std=c++17",
            "-ffp-contract=off",
            "-Wall",
            "-Wextra",
            "-Werror",
        ]);
        if double {
            compiler.arg("-DBT_USE_DOUBLE_PRECISION");
        }
        compiler.arg(self.source.join(source));
        if let Some(sdk) = directory_override("BULLET_DIR")? {
            compiler.arg("-isystem").arg(sdk.join("include/bullet"));
            link_directory(&mut compiler, &sdk.join("lib"));
            if source.starts_with("recovery/") {
                compiler.arg("-lBulletDynamics");
            }
            compiler.args(["-lBulletCollision", "-lLinearMath"]);
        } else {
            let library = native_library("bullet")?;
            double |= library.defines.contains_key("BT_USE_DOUBLE_PRECISION");
            link_native_library(&mut compiler, library, true);
        }
        run(compiler.arg("-o").arg(output))?;
        Ok(double)
    }

    pub fn coal(&self, output: &Path) -> Result<()> {
        let mut compiler = cxx();
        compiler
            .args(["-std=c++17", "-O3", "-DNDEBUG"])
            .arg(self.source.join("coal/main.cpp"));
        if let Some(sdk) = directory_override("COAL_DIR")? {
            compiler
                .arg("-I")
                .arg(sdk.join("include"))
                .arg("-I")
                .arg(sdk.join("include/eigen3"));
            link_directory(&mut compiler, &sdk.join("lib"));
            link_directory(&mut compiler, &sdk.join("lib64"));
            compiler
                .arg(flag("-Wl,-rpath-link,", sdk.join("lib64").as_os_str()))
                .args(["-Wl,--no-as-needed", "-lcoal", "-lz"]);
        } else {
            link_native_library(&mut compiler, native_library("coal")?, false);
            let eigen = native_library("eigen3")?;
            for path in eigen.include_paths {
                compiler.arg("-I").arg(path);
            }
        }
        run(compiler.arg("-o").arg(output))?;
        Ok(())
    }

    pub fn rust(&self, package: &str, output: &Path) -> Result<()> {
        let target = env::var_os("CARGO_TARGET_DIR")
            .map(PathBuf::from)
            .unwrap_or_else(|| self.root.join("target"));
        let target = if target.is_absolute() {
            target
        } else {
            env::current_dir()?.join(target)
        };
        run(
            Command::new(env::var_os("CARGO").unwrap_or_else(|| "cargo".into()))
                .current_dir(self.root)
                .args([
                    "build",
                    "--locked",
                    "--release",
                    "--package",
                    package,
                    "--target-dir",
                ])
                .arg(&target),
        )?;
        fs::copy(target.join("release").join(package), output)?;
        Ok(())
    }
}

pub fn run(command: &mut Command) -> Result<Output> {
    process::run(command, b"", BUILD_TIMEOUT)
}

fn directory_override(name: &str) -> Result<Option<PathBuf>> {
    env::var_os(name)
        .filter(|p| !p.is_empty())
        .map(|p| {
            PathBuf::from(p)
                .canonicalize()
                .with_context(|| format!("read {name}"))
        })
        .transpose()
}

fn command(primary: &str, secondary: &str, default: &str) -> Command {
    Command::new(
        env::var_os(primary)
            .or_else(|| env::var_os(secondary))
            .unwrap_or_else(|| default.into()),
    )
}

fn cc() -> Command {
    Command::new(env::var_os("CC").unwrap_or_else(|| "cc".into()))
}

fn cxx() -> Command {
    Command::new(env::var_os("CXX").unwrap_or_else(|| "c++".into()))
}

fn flag(prefix: &str, value: &OsStr) -> OsString {
    let mut flag = OsString::from(prefix);
    flag.push(value);
    flag
}

fn link_directory(command: &mut Command, directory: &Path) {
    command
        .arg("-L")
        .arg(directory)
        .arg(flag("-Wl,-rpath,", directory.as_os_str()));
}

fn native_library(package: &str) -> Result<pkg_config::Library> {
    pkg_config::Config::new()
        .cargo_metadata(false)
        .env_metadata(false)
        .probe(package)
        .with_context(|| format!("find native {package} with pkg-config"))
}

fn link_native_library(command: &mut Command, library: pkg_config::Library, system_headers: bool) {
    for include in library.include_paths {
        command
            .arg(if system_headers { "-isystem" } else { "-I" })
            .arg(include);
    }
    for (name, value) in library.defines {
        command.arg(match value {
            Some(value) => format!("-D{name}={value}"),
            None => format!("-D{name}"),
        });
    }
    for path in library.link_paths {
        link_directory(command, &path);
    }
    for lib in library.libs {
        command.arg(format!("-l{lib}"));
    }
}

fn fmi_references(xml: &str) -> Result<String> {
    let document = Document::parse(xml)?;
    let root = document.root_element();
    let variables = root
        .children()
        .find(|n| n.has_tag_name("ModelVariables"))
        .context("missing FMI ModelVariables")?;
    let lookup = |name| {
        variables
            .children()
            .find(|n| n.has_tag_name("Float64") && n.attribute("name") == Some(name))
    };
    let data = lookup("data").context("missing Float64 data")?;
    let gap = lookup("gap").context("missing Float64 gap")?;
    ensure!(
        data.children()
            .filter(|n| n.has_tag_name("Dimension"))
            .map(|n| n.attribute("start"))
            .collect::<Vec<_>>()
            == [Some("11")],
        "expected data[11]"
    );
    ensure!(
        data.attribute("causality") == Some("input")
            && gap.attribute("causality") == Some("output")
            && !gap.children().any(|n| n.has_tag_name("Dimension")),
        "unexpected FMI collision ports"
    );
    let token = root
        .attribute("instantiationToken")
        .context("missing FMI instantiation token")?;
    if !token
        .bytes()
        .all(|b| b.is_ascii_alphanumeric() || b"-_".contains(&b))
    {
        bail!("unexpected characters in FMI instantiation token");
    }
    let reference = |node: roxmltree::Node<'_, '_>| -> Result<u32> {
        Ok(node
            .attribute("valueReference")
            .context("missing FMI value reference")?
            .parse()?)
    };
    Ok(format!(
        "static const char query_token[] = \"{token}\";\nstatic const fmi3ValueReference input_ref = {};\nstatic const fmi3ValueReference output_ref = {};\n",
        reference(data)?,
        reference(gap)?
    ))
}
