//! Install in a private package manager home. A second configuration may
//! request an incompatible version of the very same library.
use super::*;
use std::collections::BTreeMap;
use std::process::Command;

#[derive(Deserialize, Serialize, PartialEq, Eq)]
pub(super) struct Package {
    pub(super) version: String,
    pub(super) sha: String,
}

#[derive(Deserialize, Serialize)]
pub(super) struct Inputs {
    pub(super) task: usize,
    pub(super) roster_sha256: String,
    pub(super) index_sha256: String,
    pub(super) packages: BTreeMap<String, Package>,
    #[serde(default)]
    pub(super) rumoca_services: Option<Package>,
}

pub(super) fn install_script(lib: &Library, roster: &Roster) -> Result<String> {
    // Never execute the upstream suite's setup commands or script fragments.
    let mut script = String::new();
    let root = (&lib.package, &roster.version);
    for (package, version) in std::iter::once(root).chain(lib.extras.iter().map(|(p, v)| (p, v))) {
        ensure!(
            identifier(package) && version_token(version),
            "invalid OMC package request"
        );
        let exact = package == &lib.package;
        let version = if version == "default" {
            ""
        } else {
            version.as_str()
        };
        script.push_str(&format!(
            "if not installPackage({package}, \"{version}\", exactMatch={exact}) then\n  print(getErrorString());\n  exit(1);\nend if;\n"
        ));
    }
    script.push_str("print(getErrorString());\n");
    Ok(script)
}

fn installed(root: &Path) -> Result<BTreeMap<String, Package>> {
    let mut packages = BTreeMap::new();
    for entry in fs::read_dir(root)? {
        let path = entry?.path();
        if !path.is_dir() {
            continue;
        }
        let folder = path
            .file_name()
            .and_then(|v| v.to_str())
            .context("non-UTF8 package directory")?;
        let (name, _) = folder
            .split_once(' ')
            .context("unversioned package directory")?;
        let metadata = read(&path.join("openmodelica.metadata.json"))?;
        let pkg: Package = serde_json::from_slice(&metadata)?;
        ensure!(
            identifier(name)
                && path.join("package.mo").is_file()
                && revision(&pkg.sha)
                && version_token(&pkg.version),
            "invalid package manager installation for {name}"
        );
        ensure!(
            packages.insert(name.to_owned(), pkg).is_none(),
            "conflicting installed versions of {name}"
        );
    }
    Ok(packages)
}

fn install(
    out: &Path,
    folder: &str,
    index: &[u8],
    script: &str,
    tools: &SurveyTools,
) -> Result<PathBuf> {
    let home = out.join(folder);
    fs::create_dir(&home).context("a fresh library survey output directory is required")?;
    let root = home.join(".openmodelica/libraries");
    fs::create_dir_all(&root)?;
    fs::write(root.join("index.json"), index)?;
    fs::write(home.join("install.mos"), script)?;
    let status = Command::new(&tools.omc)
        .current_dir(&home)
        .env("HOME", &home)
        .env("OPENMODELICALIBRARY", &root)
        .arg("install.mos")
        .status()
        .context("run OpenModelica package manager")?;
    ensure!(status.success(), "OMC package installation failed");
    Ok(root)
}

// ModelicaServices implements the tool interface. OpenModelica's copy
// calls OpenModelica.Internal functions. Use the matching Modelica Association
// implementation in Rumoca and share every other source file.
fn compiler_sources(
    out: &Path,
    root: &Path,
    packages: &BTreeMap<String, Package>,
    index: &serde_json::Value,
    tools: &SurveyTools,
) -> Result<Option<Package>> {
    let dest = out.join("rumoca");
    fs::create_dir(&dest)?;
    let version = packages
        .get("ModelicaServices")
        .and_then(|pkg| pkg.version.strip_suffix("+maint.om"))
        .map(|base| format!("{base}+default.modelica.association"));
    let mut replacement = None;
    for entry in fs::read_dir(root)? {
        let path = entry?.path();
        if !path.is_dir() {
            continue;
        }
        if path
            .file_name()
            .and_then(|s| s.to_str())
            .is_some_and(|n| n.starts_with("ModelicaServices "))
            && let Some(version) = &version
        {
            let sha = index["libs"]["ModelicaServices"]["versions"][version]["sha"]
                .as_str()
                .context("no matching Modelica Association services")?;
            let script = format!(
                "installPackage(ModelicaServices, \"{version}\", exactMatch=true);\ngetErrorString();\n"
            );
            let other = install(
                out,
                "services",
                &read(&root.join("index.json"))?,
                &script,
                tools,
            )?;
            let pkg = installed(&other)?
                .remove("ModelicaServices")
                .context("missing Modelica Association services")?;
            ensure!(
                pkg.version == *version && pkg.sha == sha,
                "wrong Modelica Association services revision"
            );
            link_tree(&other.join(format!("ModelicaServices {version}")), &dest)?;
            replacement = Some(pkg);
        } else {
            link_tree(&path, &dest)?;
        }
    }
    Ok(replacement)
}

fn link_tree(path: &Path, dest: &Path) -> Result<()> {
    let parent = path.parent().context("missing package directory")?;
    for entry in walkdir::WalkDir::new(path) {
        let entry = entry?;
        let target = dest.join(entry.path().strip_prefix(parent)?);
        if entry.file_type().is_dir() {
            fs::create_dir(&target)?;
        } else {
            ensure!(
                entry.file_type().is_file(),
                "unexpected package entry {}",
                entry.path().display()
            );
            fs::hard_link(entry.path(), target)?;
        }
    }
    Ok(())
}

pub(super) fn prepare(dir: &Path, id: usize, out: &Path, tools: &SurveyTools) -> Result<()> {
    let plan = load(dir)?;
    let task = plan.tasks.get(id).context("unknown library survey task")?;
    let lib = &plan.libraries[task.library];
    let roster = lib.roster.as_ref().context("missing OMC roster")?;
    let index = read(&dir.join("index.json"))?;
    let packages: serde_json::Value = serde_json::from_slice(&index)?;
    let indexed = &packages["libs"][&lib.package]["versions"][&roster.version]["sha"];
    ensure!(
        indexed.as_str() == Some(&roster.sha),
        "{} {} moved since OMC tested it at {}",
        lib.package,
        roster.version,
        roster.sha
    );
    fs::create_dir_all(out)?;
    let out = out.canonicalize()?;
    let root = install(&out, "home", &index, &install_script(lib, roster)?, tools)?;
    let index = packages;
    let packages = installed(&root)?;
    for (name, pkg) in &packages {
        ensure!(
            index["libs"][name]["versions"][&pkg.version]["sha"] == pkg.sha,
            "dependency {name} differs from the planned package index"
        );
    }
    let rumoca_services = compiler_sources(&out, &root, &packages, &index, tools)?;
    let package = packages
        .get(&lib.package)
        .context("target package was not installed")?;
    ensure!(
        package.sha == roster.sha && package.version == roster.version,
        "installed source differs from OMC's tested revision"
    );
    for (name, _) in &lib.extras {
        ensure!(
            packages.contains_key(name),
            "missing extra dependency {name}"
        );
    }
    let inputs = Inputs {
        task: id,
        roster_sha256: roster.digest.clone(),
        index_sha256: plan.index_sha256,
        packages,
        rumoca_services,
    };
    write(&out.join("inputs.json"), &inputs)?;
    write(
        &out.join("targets.json"),
        &roster.models[task.start..task.end].to_vec(),
    )
}
