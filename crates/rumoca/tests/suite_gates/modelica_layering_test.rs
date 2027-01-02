//! The layering rules of the Developer Guide's Modelica library conventions: what `modelica/` holds, and
//! which package may name which. Class references are read from code only:
//! comments and string literals (documentation, `modelica://` links) are
//! blanked first.

use std::fs;
use std::path::{Path, PathBuf};

fn modelica_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .expect("workspace root")
        .join("modelica/Rumoca")
}

fn modelica_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).expect("readable modelica directory") {
        let path = entry.expect("directory entry").path();
        if path.is_dir() {
            modelica_files(&path, out);
        } else if path.extension().is_some_and(|ext| ext == "mo") {
            out.push(path);
        }
    }
}

/// `text` with every character but a newline replaced by a space.
fn blanked(text: &str) -> String {
    text.chars()
        .map(|c| if c == '\n' { '\n' } else { ' ' })
        .collect()
}

/// The byte just past the string literal that opens at `start`.
fn string_end(bytes: &[u8], start: usize) -> usize {
    let mut at = start + 1;
    while at < bytes.len() && bytes[at] != b'"' {
        at += if bytes[at] == b'\\' { 2 } else { 1 };
    }
    (at + 1).min(bytes.len())
}

/// The source with comments and string literals replaced by spaces, so that
/// only code is searched.
fn code_only(source: &str) -> String {
    let bytes = source.as_bytes();
    let mut out = String::with_capacity(source.len());
    let mut i = 0;
    while i < bytes.len() {
        let rest = &source[i..];
        let end = if rest.starts_with("//") {
            rest.find('\n').map_or(source.len(), |n| i + n)
        } else if rest.starts_with("/*") {
            rest.find("*/").map_or(source.len(), |n| i + n + 2)
        } else if bytes[i] == b'"' {
            string_end(bytes, i)
        } else {
            let c = rest.chars().next().expect("non-empty rest");
            out.push(c);
            i += c.len_utf8();
            continue;
        };
        out.push_str(&blanked(&source[i..end]));
        i = end;
    }
    out
}

/// The packages of the numerics set: the run-time numerical methods. The
/// compiler embeds the packages of this list.
const NUMERICS: &str = include_str!("../../../rumoca-compile/numerics/packages.txt");

fn is_numerics(package: &str) -> bool {
    NUMERICS.lines().any(|name| name == package)
}

/// The packages of `modelica/`, from the directory: one per subdirectory.
fn packages() -> Vec<String> {
    let mut names = fs::read_dir(modelica_root())
        .expect("modelica/ exists")
        .map(|entry| entry.expect("directory entry").path())
        .filter(|path| path.is_dir())
        .map(|path| {
            path.file_name()
                .expect("named")
                .to_string_lossy()
                .into_owned()
        })
        .collect::<Vec<_>>();
    names.sort();
    names
}

/// The first identifier of a qualified name, when it has more than one.
fn qualifier(name: &str) -> Option<&str> {
    let name = name.strip_prefix("Rumoca.").unwrap_or(name);
    name.find('.').map(|end| &name[..end])
}

/// Each package of `modelica/` that `code` names as `P...`.
fn packages_named(code: &str) -> Vec<String> {
    let packages = packages();
    let mut named = Vec::new();
    let mut words = code.char_indices().peekable();
    while let Some((start, c)) = words.next() {
        if !(c.is_alphabetic() || c == '_') {
            continue;
        }
        let mut end = start + c.len_utf8();
        while let Some(&(at, next)) = words.peek() {
            if !(next.is_alphanumeric() || next == '_' || next == '.') {
                break;
            }
            end = at + next.len_utf8();
            words.next();
        }
        if code[..start].ends_with('.') {
            continue;
        }
        if let Some(package) = qualifier(&code[start..end])
            && packages.iter().any(|name| name == package)
        {
            named.push(package.to_string());
        }
    }
    named
}

/// The packages, other than itself, that the code of `package` names, sorted.
fn foreign_packages(package: &str) -> Vec<String> {
    let mut files = Vec::new();
    modelica_files(&modelica_root().join(package), &mut files);
    let mut named = files
        .iter()
        .flat_map(|path| {
            packages_named(&code_only(
                &fs::read_to_string(path).expect("readable source"),
            ))
        })
        .filter(|named| named != package)
        .collect::<Vec<_>>();
    named.sort();
    named.dedup();
    named
}

/// The description string of `package`, from its `package.mo`.
fn description(package: &str) -> String {
    let path = modelica_root().join(package).join("package.mo");
    let source = fs::read_to_string(&path).expect("a package.mo");
    let declaration = format!("package {package}");
    let after = source
        .find(&declaration)
        .map(|at| source[at + declaration.len()..].trim_start())
        .expect("package.mo declares its package");
    assert!(
        after.starts_with('"'),
        "{package} has no description string"
    );
    after[1..string_end(after.as_bytes(), 0) - 1].to_string()
}

/// What `modelica/` may hold: the Rumoca library, the packs beside it, and
/// their README.
const MODELICA_ENTRIES: [&str; 3] = ["README.md", "Rumoca", "packs"];

/// The entries of `modelica/` it may not hold, sorted.
fn foreign_modelica_entries(entries: &[String]) -> Vec<String> {
    let mut foreign = entries
        .iter()
        .filter(|entry| !MODELICA_ENTRIES.contains(&entry.as_str()))
        .cloned()
        .collect::<Vec<_>>();
    foreign.sort();
    foreign
}

#[test]
fn foreign_modelica_entries_refuses_anything_but_the_library_packs_and_readme() {
    let entries = [
        "packs",
        "Rumoca",
        "README.md",
        "Extra",
        "Packs",
        "notes.txt",
    ]
    .map(String::from);
    assert_eq!(
        foreign_modelica_entries(&entries),
        ["Extra", "Packs", "notes.txt"]
    );
}

#[test]
fn modelica_holds_only_packages_and_its_readme() {
    let library = modelica_root();
    let roots: Vec<String> = fs::read_dir(library.parent().unwrap())
        .unwrap()
        .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
        .collect();
    assert_eq!(
        foreign_modelica_entries(&roots),
        Vec::<String>::new(),
        "modelica/ holds only {MODELICA_ENTRIES:?}"
    );
    for entry in MODELICA_ENTRIES {
        assert!(
            roots.iter().any(|root| root == entry),
            "modelica/{entry} is missing"
        );
    }
    let order = fs::read_to_string(library.join("package.order")).unwrap();
    let mut children: Vec<_> = order.lines().collect();
    children.sort_unstable();
    assert_eq!(children, packages());
    let mut files = fs::read_dir(modelica_root())
        .expect("modelica/ exists")
        .map(|entry| entry.expect("directory entry").path())
        .filter(|path| path.is_file())
        .map(|path| {
            path.file_name()
                .expect("named")
                .to_string_lossy()
                .into_owned()
        })
        .collect::<Vec<_>>();
    files.sort();
    assert_eq!(
        files,
        ["README.md", "package.mo", "package.order"],
        "modelica/ holds packages only (Developer Guide, Modelica Library Conventions)"
    );
    for package in packages() {
        assert!(
            modelica_root().join(&package).join("package.mo").is_file(),
            "modelica/{package} is not a Modelica package"
        );
    }
}

/// The README has one row per package, in its words, and no other.
#[test]
fn the_readme_describes_every_package() {
    let readme = fs::read_to_string(modelica_root().join("README.md")).expect("a README");
    let mut rows = readme
        .lines()
        .filter(|line| line.starts_with("| `"))
        .map(str::to_string)
        .collect::<Vec<_>>();
    rows.sort();
    let mut expected = packages()
        .iter()
        .map(|package| format!("| `{package}` | {} |", description(package)))
        .collect::<Vec<_>>();
    expected.sort();
    assert_eq!(rows, expected, "modelica/README.md");
}

#[test]
fn the_numerics_set_names_nothing_outside_itself() {
    for package in NUMERICS.lines() {
        let foreign = foreign_packages(package)
            .into_iter()
            .filter(|named| !is_numerics(named))
            .collect::<Vec<_>>();
        assert!(foreign.is_empty(), "{package} names {foreign:?}");
    }
}

#[test]
fn the_geometry_packages_name_only_numerics_and_themselves() {
    for package in ["Geodesy", "LieGroups"] {
        let foreign = foreign_packages(package)
            .into_iter()
            .filter(|named| !is_numerics(named))
            .collect::<Vec<_>>();
        assert!(foreign.is_empty(), "{package} names {foreign:?}");
    }
}

#[test]
fn library_code_never_names_the_tests() {
    let offenders = packages()
        .into_iter()
        .filter(|package| package != "Tests")
        .filter(|package| {
            foreign_packages(package)
                .iter()
                .any(|named| named == "Tests")
        })
        .collect::<Vec<_>>();
    assert!(offenders.is_empty(), "{offenders:?} name Tests");
}

#[test]
fn code_only_blanks_comments_and_strings() {
    let code = code_only("a // Tests.x\n\"Tests.x\" /* Tests.X */ Other.Y.z");
    assert_eq!(packages_named(&code), Vec::<String>::new());
    let code = code_only("Estimation.f(x) + Vision.g(y) + a.Tests.z + Vision");
    assert_eq!(packages_named(&code), ["Estimation", "Vision"]);
}

/// The imports between packages form no cycle.
/// Tests may name every package; no package names Tests (checked above).
#[test]
fn package_imports_form_no_cycle() {
    let edges = packages()
        .into_iter()
        .filter(|package| package != "Tests")
        .map(|package| {
            let named = foreign_packages(&package);
            (package, named)
        })
        .collect::<std::collections::BTreeMap<_, _>>();

    // Depth-first search; a package met again while still on the path closes a cycle.
    fn visit(
        package: &str,
        edges: &std::collections::BTreeMap<String, Vec<String>>,
        path: &mut Vec<String>,
        done: &mut std::collections::BTreeSet<String>,
    ) -> Option<Vec<String>> {
        if let Some(at) = path.iter().position(|seen| seen == package) {
            let mut cycle = path[at..].to_vec();
            cycle.push(package.to_string());
            return Some(cycle);
        }
        if done.contains(package) {
            return None;
        }
        path.push(package.to_string());
        for next in edges.get(package).into_iter().flatten() {
            if let Some(cycle) = visit(next, edges, path, done) {
                return Some(cycle);
            }
        }
        path.pop();
        done.insert(package.to_string());
        None
    }

    let mut done = std::collections::BTreeSet::new();
    for package in edges.keys() {
        let cycle = visit(package, &edges, &mut Vec::new(), &mut done);
        assert!(cycle.is_none(), "package imports form a cycle: {cycle:?}");
    }
}

/// The classes declared in `code`, by name.
fn declared_classes(code: &str) -> Vec<String> {
    const KINDS: [&str; 8] = [
        "model",
        "record",
        "connector",
        "package",
        "function",
        "block",
        "type",
        "class",
    ];
    let words = code.split_whitespace().collect::<Vec<_>>();
    words
        .windows(2)
        .filter(|pair| KINDS.contains(&pair[0]))
        .map(|pair| pair[1].trim_end_matches(';').to_string())
        .collect()
}

/// The identifiers of `code`, each with its dotted tail (`a.b.c`), in order.
fn qualified_identifiers(code: &str) -> Vec<&str> {
    let mut names = Vec::new();
    let mut chars = code.char_indices().peekable();
    while let Some((start, c)) = chars.next() {
        if !(c.is_alphabetic() || c == '_') {
            continue;
        }
        let mut end = start + c.len_utf8();
        while let Some(&(at, next)) = chars.peek() {
            if !(next.is_alphanumeric() || next == '_' || next == '.') {
                break;
            }
            end = at + next.len_utf8();
            chars.next();
        }
        // A member after `a[i].` belongs to the component before it, not a class name.
        if !code[..start].ends_with('.') {
            names.push(code[start..end].trim_end_matches('.'));
        }
    }
    names
}

/// The byte just past the `)` that closes the first `(` of `text`, or the end
/// of `text` when the group is not closed.
fn group_end(text: &str) -> usize {
    let mut depth = 0usize;
    for (offset, c) in text.char_indices() {
        depth = match c {
            '(' => depth + 1,
            ')' => depth.saturating_sub(1),
            _ => depth,
        };
        if c == ')' && depth == 0 {
            return offset + 1;
        }
    }
    text.len()
}

/// `code` with every `annotation(...)` clause blanked: its keys (`Documentation`,
/// `Icon`, ...) are annotation names, not class references.
fn without_annotations(code: &str) -> String {
    let mut out = code.to_string();
    let mut from = 0;
    while let Some(found) = out[from..].find("annotation") {
        let start = from + found;
        let after = start + "annotation".len();
        let open = out[after..].trim_start();
        let boundary =
            !out[..start].ends_with(|c: char| c.is_alphanumeric() || c == '_' || c == '.');
        if !boundary || !open.starts_with('(') {
            from = after;
            continue;
        }
        let end = after + group_end(&out[after..]);
        let blank = blanked(&out[start..end]);
        out.replace_range(start..end, &blank);
        from = end;
    }
    out
}

/// The segments of a dotted class name as written in Modelica source (`A.B.C`).
/// These gates read library source text, not an AST, so this is their one
/// boundary parser for a written name; nothing else here splits on the dot.
fn written_name_segments(name: &str) -> std::str::Split<'_, fn(char) -> bool> {
    fn is_name_separator(c: char) -> bool {
        c == '.'
    }
    name.split(is_name_separator as fn(char) -> bool)
}

/// What `Simulation.Core`'s code names that a domain-neutral core must not: a class
/// outside Core and the Modelica Standard Library, or a word of the robotics layer or
/// of an Earth world (its packages, its frame, its fields).
fn core_offences(code: &str) -> Vec<String> {
    const EARTHLY: [&str; 12] = [
        "Robotics",
        "EarthWorld",
        "Earth",
        "Body",
        "ENU",
        "FLU",
        "air",
        "water",
        "surface",
        "terrain",
        "gravity",
        "g",
    ];
    // The `within` clause names the enclosing package, which is where Core lives.
    let code = match code.trim_start().strip_prefix("within") {
        Some(rest) => rest.split_once(';').map_or("", |(_, after)| after),
        None => code,
    };
    // The predefined types (MLS 4.9), which every class may name unqualified.
    const PREDEFINED: [&str; 8] = [
        "Real",
        "Integer",
        "Boolean",
        "String",
        "Clock",
        "StateSelect",
        "AssertionLevel",
        "ExternalObject",
    ];
    let code = &without_annotations(code);
    let own = declared_classes(code);
    let mut offences = Vec::new();
    for name in qualified_identifiers(code) {
        let mut segments = written_name_segments(name);
        let first = segments.next().unwrap_or_default();
        // An unqualified class name counts too: Core's enclosing scope would resolve it
        // (MLS 5.3), so `extends PartialSystem;` reaches whatever Simulation holds by that name.
        let outside = first.starts_with(char::is_uppercase)
            && first != "Modelica"
            && !name.starts_with("Rumoca.Simulation.Core.")
            && !(segments.next().is_none() && PREDEFINED.contains(&first))
            && !own.iter().any(|class| class == first);
        let earthly = written_name_segments(name).any(|segment| EARTHLY.contains(&segment));
        if outside || earthly {
            offences.push(name.to_string());
        }
    }
    offences.sort();
    offences.dedup();
    offences
}

#[test]
fn the_simulation_core_names_nothing_of_robotics_or_earth() {
    let mut files = Vec::new();
    modelica_files(&modelica_root().join("Simulation/Core"), &mut files);
    assert!(!files.is_empty(), "Simulation.Core has no source");
    for path in files {
        let code = code_only(&fs::read_to_string(&path).expect("readable source"));
        let offences = core_offences(&code);
        assert!(
            offences.is_empty(),
            "{} is domain-neutral but names {offences:?}",
            path.display()
        );
    }
}

#[test]
fn core_offences_finds_what_a_neutral_core_must_not_name() {
    let neutral = code_only(
        "within Rumoca.Simulation; package Core \"a frame, ENU for Earth\" model Entity RenderedPort rendered; end Entity;\n\
         connector RenderedPort Real r[3]; Integer n = rows[1].nLinks; end RenderedPort; Rumoca.Simulation.Core.Entity e;\n\
         extends Modelica.Icons.Package; annotation(Documentation(info=\"x\"), Icon(graphics={Text()})); end Core;",
    );
    assert_eq!(core_offences(&neutral), Vec::<String>::new());
    let earthly = code_only(
        "package Core model E extends Rumoca.Simulation.Robotics.Body; extends PartialSystem; outer EarthWorld world;\n\
         Real h = world.terrain(r, t, d); Real v[3] = Rumoca.LieGroups.SO3.Quat.rotate(q, x); end E; end Core;",
    );
    assert_eq!(
        core_offences(&earthly),
        [
            "EarthWorld",
            "PartialSystem",
            "Rumoca.LieGroups.SO3.Quat.rotate",
            "Rumoca.Simulation.Robotics.Body",
            "world.terrain",
        ]
    );
}

/// The last segment of a dotted class name.
fn last_segment(name: &str) -> &str {
    written_name_segments(name).next_back().unwrap_or(name)
}

/// Each class `code` declares, by name, with the classes it extends (last segments)
/// and the classes of the components it declares (last segments), each in order.
fn class_outlines(code: &str) -> Vec<(String, Vec<String>, Vec<String>)> {
    const KINDS: [&str; 4] = ["model", "block", "class", "record"];
    const PREFIXES: [&str; 14] = [
        "inner",
        "outer",
        "replaceable",
        "final",
        "redeclare",
        "flow",
        "stream",
        "input",
        "output",
        "parameter",
        "discrete",
        "constant",
        "protected",
        "public",
    ];
    let mut outlines: Vec<(String, Vec<String>, Vec<String>)> = Vec::new();
    let mut open: Vec<usize> = Vec::new();
    for statement in without_annotations(code).split(';') {
        let mut words: Vec<&str> = statement.split_whitespace().collect();
        if let ["end", name] = words.as_slice() {
            if open.last().is_some_and(|&at| outlines[at].0 == *name) {
                open.pop();
            }
            continue;
        }
        if let Some(at) = words.iter().position(|w| KINDS.contains(w)) {
            let name = words.get(at + 1).unwrap_or(&"").to_string();
            outlines.push((name, Vec::new(), Vec::new()));
            open.push(outlines.len() - 1);
            words.drain(..(at + 2).min(words.len()));
        }
        let Some(&current) = open.last() else {
            continue;
        };
        words.retain(|w| !PREFIXES.contains(w));
        match words.as_slice() {
            ["extends", base, ..] => {
                let base = base.split('(').next().unwrap_or(base);
                outlines[current].1.push(last_segment(base).to_string());
            }
            [class, name, ..]
                if class.starts_with(char::is_uppercase)
                    && name.starts_with(char::is_lowercase) =>
            {
                let class = class.split('(').next().unwrap_or(class);
                outlines[current].2.push(last_segment(class).to_string());
            }
            _ => {}
        }
    }
    outlines
}

/// Every class name that reaches one of `roots` through `extends`, the roots included.
fn descendants(
    outlines: &[(String, Vec<String>, Vec<String>)],
    roots: &[&str],
) -> std::collections::BTreeSet<String> {
    let mut found: std::collections::BTreeSet<String> =
        roots.iter().map(|r| r.to_string()).collect();
    loop {
        let before = found.len();
        for (name, bases, _) in outlines {
            if bases.iter().any(|base| found.contains(base)) {
                found.insert(name.clone());
            }
        }
        if found.len() == before {
            return found;
        }
    }
}

/// The worlds of `outlines` that declare an entity or extend one: a world holds fields,
/// never a vehicle (the Ocean worlds once hard-wired their player's boat).
fn world_offences(outlines: &[(String, Vec<String>, Vec<String>)]) -> Vec<String> {
    let entities = descendants(
        outlines,
        &["Entity", "Body", "MountedEntity", "PartialSystem"],
    );
    let worlds = descendants(outlines, &["World", "EarthWorld"]);
    let mut offences = Vec::new();
    for (name, bases, components) in outlines.iter().filter(|(name, ..)| worlds.contains(name)) {
        let held = components.iter().filter(|class| entities.contains(*class));
        offences.extend(held.map(|class| format!("{name} declares the entity {class}")));
        let became = bases.iter().filter(|base| entities.contains(*base));
        offences.extend(became.map(|base| format!("{name} extends the entity {base}")));
    }
    offences
}

#[test]
fn no_world_declares_or_extends_an_entity() {
    let mut files = Vec::new();
    modelica_files(&modelica_root(), &mut files);
    let mut outlines = Vec::new();
    for path in &files {
        outlines.extend(class_outlines(&code_only(
            &fs::read_to_string(path).expect("readable source"),
        )));
    }
    let offences = world_offences(&outlines);
    assert!(
        offences.is_empty(),
        "a world holds fields, never an entity: {offences:?}"
    );
}

#[test]
fn world_offences_finds_an_entity_in_a_world_and_a_world_that_is_one() {
    let clean = class_outlines(&code_only(
        "model World end World; model Sea extends World; Rumoca.Marine.Wind wind(x = 1); end Sea;\n\
         model Boat extends Rumoca.Simulation.Robotics.Body; end Boat; model Run inner Sea world; Boat boat; end Run;",
    ));
    assert_eq!(world_offences(&clean), Vec::<String>::new());
    let dirty = class_outlines(&code_only(
        "model World end World; model Boat extends Body; end Boat; model Sea extends World; inner Boat boat; end Sea;\n\
         model Ship extends Sea; extends Boat; end Ship;",
    ));
    assert_eq!(
        world_offences(&dirty),
        [
            "Sea declares the entity Boat",
            "Ship extends the entity Boat"
        ]
    );
}

/// A directory package must enumerate every directly stored class/subpackage.
#[test]
fn nested_directory_packages_list_every_child() {
    fn check(dir: &std::path::Path) {
        let entries = fs::read_dir(dir)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .collect::<Vec<_>>();
        let children = entries
            .iter()
            .filter_map(|path| {
                if path.is_dir() && path.join("package.mo").is_file() {
                    path.file_name()
                        .and_then(|name| name.to_str())
                        .map(str::to_string)
                } else if path.extension().is_some_and(|ext| ext == "mo")
                    && path.file_name().is_some_and(|name| name != "package.mo")
                {
                    path.file_stem()
                        .and_then(|name| name.to_str())
                        .map(str::to_string)
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();
        if dir.join("package.mo").is_file() && !children.is_empty() {
            let order = fs::read_to_string(dir.join("package.order"))
                .unwrap_or_else(|error| panic!("{} needs package.order: {error}", dir.display()));
            let names = order
                .lines()
                .map(str::trim)
                .filter(|name| !name.is_empty())
                .collect::<std::collections::HashSet<_>>();
            for child in children {
                assert!(
                    names.contains(child.as_str()),
                    "{} missing {child} in package.order",
                    dir.display()
                );
            }
        }
        for path in entries {
            if path.is_dir() && path.join("package.mo").is_file() {
                check(&path);
            }
        }
    }
    check(&modelica_root());
}
