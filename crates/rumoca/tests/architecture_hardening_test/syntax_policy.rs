//! Syntax-aware guards for public crate ownership and deterministic IR fields.
//! These inspect Rust declarations (including multiline/grouped uses), not
//! comments or string fixtures. A symbol-resolution/compiler check is still
//! needed to prove aliases from expansions or nonstandard module layouts.

use std::collections::{BTreeMap, BTreeSet};
use syn::{Item, Type, UseTree, Visibility, visit::Visit};

#[derive(Debug)]
struct Import {
    path: Vec<String>,
    bound: Option<String>,
}

fn imports(tree: &UseTree, prefix: &[String], out: &mut Vec<Import>) {
    match tree {
        UseTree::Path(path) => {
            let mut prefix = prefix.to_vec();
            prefix.push(path.ident.to_string());
            imports(&path.tree, &prefix, out);
        }
        UseTree::Group(group) => {
            for tree in &group.items {
                imports(tree, prefix, out);
            }
        }
        UseTree::Name(name) => {
            let mut path = prefix.to_vec();
            let name = name.ident.to_string();
            if name != "self" {
                path.push(name);
            }
            let bound = path.last().cloned();
            out.push(Import { path, bound });
        }
        UseTree::Rename(rename) => {
            let mut path = prefix.to_vec();
            if rename.ident != "self" {
                path.push(rename.ident.to_string());
            }
            out.push(Import {
                path,
                bound: Some(rename.rename.to_string()),
            });
        }
        UseTree::Glob(_) => out.push(Import {
            path: prefix.to_vec(),
            bound: None,
        }),
    }
}

fn item_imports(item: &syn::ItemUse) -> Vec<Import> {
    let mut result = Vec::new();
    imports(&item.tree, &[], &mut result);
    result
}

fn public(vis: &Visibility) -> bool {
    matches!(vis, Visibility::Public(_))
}

fn type_path(ty: &Type) -> Option<Vec<String>> {
    let Type::Path(path) = ty else {
        return None;
    };
    (path.qself.is_none()).then(|| {
        path.path
            .segments
            .iter()
            .map(|x| x.ident.to_string())
            .collect()
    })
}

/// A concrete instantiation such as IndexMap<ModelKey, TemplateId> defines
/// an actual cache contract, not a re-export. A passthrough generic alias
/// type X<T> = other::X<T> simply renames its foreign owner.
fn passthrough_alias(item: &syn::ItemType) -> bool {
    let Type::Path(target) = item.ty.as_ref() else {
        return false;
    };
    let Some(last) = target.path.segments.last() else {
        return false;
    };
    match &last.arguments {
        syn::PathArguments::None => true,
        syn::PathArguments::AngleBracketed(args) => {
            args.args.len() == item.generics.params.len()
                && args
                    .args
                    .iter()
                    .zip(&item.generics.params)
                    .all(|(arg, param)| match (arg, param) {
                        (
                            syn::GenericArgument::Type(Type::Path(path)),
                            syn::GenericParam::Type(param),
                        ) => path.qself.is_none() && path.path.is_ident(&param.ident),
                        (
                            syn::GenericArgument::Lifetime(arg),
                            syn::GenericParam::Lifetime(param),
                        ) => arg.ident == param.lifetime.ident,
                        (
                            syn::GenericArgument::Const(syn::Expr::Path(arg)),
                            syn::GenericParam::Const(param),
                        ) => arg.qself.is_none() && arg.path.is_ident(&param.ident),
                        _ => false,
                    })
        }
        syn::PathArguments::Parenthesized(_) => false,
    }
}

/// Cheap conservative prefilter for the full-file AST parse. Match the
/// syntactic visibility then keyword, skipping all legal whitespace and
/// comments (including nested blocks). False positives only cost a parse.
pub(super) fn may_have_public_export(content: &str) -> bool {
    content.match_indices("pub").any(|(offset, _)| {
        let tail = skip_trivia(&content[offset + 3..]);
        tail.starts_with("use") || tail.starts_with("type")
    })
}

fn skip_trivia(mut text: &str) -> &str {
    loop {
        text = text.trim_start();
        if let Some(rest) = text.strip_prefix("//") {
            text = rest.split_once('\n').map_or("", |(_, rest)| rest);
        } else if let Some(rest) = text.strip_prefix("/*") {
            let mut depth = 1usize;
            let bytes = rest.as_bytes();
            let mut index = 0;
            while depth > 0 && index + 1 < bytes.len() {
                match &bytes[index..index + 2] {
                    b"/*" => {
                        depth += 1;
                        index += 2;
                    }
                    b"*/" => {
                        depth -= 1;
                        index += 2;
                    }
                    _ => index += 1,
                }
            }
            if depth != 0 {
                return "";
            }
            text = &rest[index..];
        } else {
            return text;
        }
    }
}

type Name = Vec<String>;

fn qualify(module: &[String], path: &[String]) -> Name {
    let mut base = module.to_vec();
    for (index, part) in path.iter().enumerate() {
        match part.as_str() {
            "self" => {}
            "super" => {
                base.pop();
            }
            "crate" => base.clear(),
            _ => {
                if index == 0 && part.starts_with("rumoca_") {
                    base.clear();
                }
                base.extend_from_slice(&path[index..]);
                break;
            }
        }
    }
    base
}

#[derive(Default)]
struct TypePaths(Vec<Name>);

impl<'ast> Visit<'ast> for TypePaths {
    fn visit_type_path(&mut self, value: &'ast syn::TypePath) {
        self.0.push(
            value
                .path
                .segments
                .iter()
                .map(|p| p.ident.to_string())
                .collect(),
        );
        syn::visit::visit_type_path(self, value);
    }
}

#[derive(Default)]
struct Bindings(BTreeMap<Name, BTreeSet<Name>>);

impl Bindings {
    fn bind(&mut self, module: &[String], name: String, path: &[String]) {
        let mut key = module.to_vec();
        key.push(name);
        self.0.entry(key).or_default().insert(qualify(module, path));
    }

    // Resolve module prefixes as well as final names. Bound expansion by the
    // active bindings, including in mutually recursive cfg alternatives.
    fn reaches(&self, path: &[String], matches: fn(&[String]) -> bool) -> bool {
        self.follow(path, matches, &mut BTreeSet::new())
    }

    fn follow<'a>(
        &'a self,
        path: &[String],
        matches: fn(&[String]) -> bool,
        stack: &mut BTreeSet<&'a Name>,
    ) -> bool {
        if matches(path) {
            return true;
        }
        for end in (1..=path.len()).rev() {
            let Some((key, targets)) = self.0.get_key_value(&path[..end]) else {
                continue;
            };
            if !stack.insert(key) {
                continue;
            }
            for target in targets {
                let mut next = target.clone();
                next.extend_from_slice(&path[end..]);
                if self.follow(&next, matches, stack) {
                    return true;
                }
            }
            stack.remove(key);
        }
        false
    }
}

struct Export {
    file: String,
    module: Name,
    path: Name,
    bound: Option<String>,
    statement: String,
}

struct Field {
    label: String,
    paths: Vec<Name>,
}

#[derive(Default)]
pub(super) struct Inventory {
    owners: Bindings,
    types: Bindings,
    exports: Vec<Export>,
    fields: Vec<Field>,
}

impl Inventory {
    pub(super) fn add(&mut self, file: &str, source: &str) -> syn::Result<()> {
        if !source.contains("struct") && !source.contains("use") && !source.contains("type") {
            return Ok(());
        }
        let mut module = file
            .trim_end_matches(".rs")
            .split('/')
            .map(String::from)
            .collect::<Name>();
        if module.last().is_some_and(|s| s == "mod")
            || (module.len() == 1 && matches!(module[0].as_str(), "lib" | "main"))
        {
            module.pop();
        }
        self.collect(file, &module, &syn::parse_file(source)?.items);
        Ok(())
    }

    fn collect(&mut self, file: &str, module: &[String], items: &[Item]) {
        for item in items {
            match item {
                Item::Mod(item) => {
                    if let Some((_, inner)) = &item.content {
                        let mut child = module.to_vec();
                        child.push(item.ident.to_string());
                        self.collect(file, &child, inner);
                    }
                }
                Item::Use(item) => {
                    for import in item_imports(item) {
                        if let Some(bound) = &import.bound {
                            self.owners.bind(module, bound.clone(), &import.path);
                            self.types.bind(module, bound.clone(), &import.path);
                        }
                        if public(&item.vis) {
                            let statement = format!(
                                "pub use {} as {}",
                                import.path.join("::"),
                                import.bound.as_deref().unwrap_or("*")
                            );
                            self.exports.push(Export {
                                file: file.into(),
                                module: module.into(),
                                path: qualify(module, &import.path),
                                bound: import.bound,
                                statement,
                            });
                        }
                    }
                }
                Item::Type(item) => self.alias(file, module, item),
                Item::Struct(item) => self.structure(file, module, item),
                _ => {}
            }
        }
    }

    fn alias(&mut self, file: &str, module: &[String], item: &syn::ItemType) {
        let mut paths = TypePaths::default();
        paths.visit_type(&item.ty);
        for path in paths.0 {
            self.types.bind(module, item.ident.to_string(), &path);
        }
        if passthrough_alias(item)
            && let Some(path) = type_path(&item.ty)
        {
            self.owners.bind(module, item.ident.to_string(), &path);
            if public(&item.vis) {
                self.exports.push(Export {
                    file: file.into(),
                    module: module.into(),
                    path: qualify(module, &path),
                    bound: Some(item.ident.to_string()),
                    statement: format!("pub type {} = {}", item.ident, path.join("::")),
                });
            }
        }
    }

    fn structure(&mut self, file: &str, module: &[String], item: &syn::ItemStruct) {
        for field in item.fields.iter().filter(|field| public(&field.vis)) {
            let mut paths = TypePaths::default();
            paths.visit_type(&field.ty);
            let name = field
                .ident
                .as_ref()
                .map_or_else(|| "<tuple>".into(), ToString::to_string);
            self.fields.push(Field {
                label: format!("{file}:{}::{name}", item.ident),
                paths: paths.0.iter().map(|p| qualify(module, p)).collect(),
            });
        }
    }

    pub(super) fn foreign(&self) -> Vec<String> {
        self.exports
            .iter()
            .filter(|e| {
                self.owners.reaches(&e.path, |p| {
                    p.first().is_some_and(|s| s.starts_with("rumoca_"))
                })
            })
            .map(|e| format!("{}|{}", e.file, e.statement))
            .collect()
    }

    pub(super) fn unordered(&self) -> Vec<String> {
        self.fields
            .iter()
            .filter(|f| {
                f.paths.iter().any(|p| {
                    self.types.reaches(p, |n| {
                        n.last()
                            .is_some_and(|s| matches!(s.as_str(), "HashMap" | "HashSet"))
                    })
                })
            })
            .map(|field| field.label.clone())
            .collect()
    }
}

pub(super) fn runtime_exports(source: &str) -> Result<BTreeSet<String>, String> {
    let mut inventory = Inventory::default();
    inventory
        .add("lib.rs", source)
        .map_err(|error| error.to_string())?;
    inventory
        .exports
        .into_iter()
        .filter(|e| {
            e.module.is_empty()
                && inventory
                    .owners
                    .reaches(&e.path, |p| p.first().is_some_and(|s| s == "runtime"))
        })
        .map(|e| {
            e.bound
                .ok_or_else(|| format!("enumerate runtime names in {}", e.statement))
        })
        .collect()
}

#[test]
fn runtime_inventory_uses_public_names_and_refuses_unbounded_sets() {
    let src = r#"
        use crate::runtime::inner as r;
        pub use r::Single;
        pub use self::runtime::{X as Y, stuff::{A,B}};
        pub(crate) use runtime::Hidden;
        pub use crate::non_runtime::OK;
        // pub use runtime::Comment;
    "#;
    assert_eq!(
        runtime_exports(src).unwrap(),
        ["Single", "Y", "A", "B"].map(String::from).into()
    );
    assert!(runtime_exports("use runtime as r; pub use r::*;").is_err());
}

#[test]
fn module_and_type_aliases_retain_their_owning_scope() {
    let mut inv = Inventory::default();
    inv.add(
        "lib.rs",
        r#"
        mod types;
        mod ordered { pub type Bag=Vec<u8>; }
        use crate::types as source;
        pub use source::Thing as Public;
        pub struct S { pub data: types::Bag, pub legal:ordered::Bag }
        mod inner {
            use super::source::Bag as Local;
            pub struct T(pub Option<Local>);
        }
    "#,
    )
    .unwrap();
    inv.add(
        "types.rs",
        r#"
        use std::collections as map;
        type Bag=map::HashMap<u8,u8>;
        pub(crate) use rumoca_ir_dae::Dae as Thing;
    "#,
    )
    .unwrap();
    assert_eq!(inv.unordered(), ["lib.rs:S::data", "lib.rs:T::<tuple>"]);
    assert_eq!(inv.foreign(), ["lib.rs|pub use source::Thing as Public"]);
}

#[test]
fn multiline_grouped_qualified_and_imported_alias_exports_are_visible() {
    let source = r#"
use rumoca_core::{Type as Exported};
use ::rumoca_ir_dae as owner;
pub use {
    Exported as Public,
    owner::{Equation, Variable},
};
pub type Renamed = ::rumoca_ir_solve::SolveProblem;
pub type ThroughAlias = owner::Equation;
pub type ThroughLocalAlias = Exported;
pub type Passthrough<T> = owner::Container<T>;
pub type LocalCache = owner::Container<u32>;
pub use crate::local::Own;
const TEXT: &str = "pub use rumoca_core::Hidden";
"#;
    assert!(may_have_public_export(source));
    assert!(may_have_public_export(
        "pub /* nested /* block */ comment */\n use foo::Bar;"
    ));
    assert!(!may_have_public_export("pub(crate) use foo::Bar;"));
    let mut inv = Inventory::default();
    inv.add("lib.rs", source).unwrap();
    assert_eq!(inv.foreign().len(), 7);
}

#[test]
fn nested_and_aliased_unordered_public_fields_are_visible() {
    let source = r#"
use std::collections::{HashMap as Map};
type Alias = Option<Map<u32, u32>>;
pub struct Record {
    pub wrapped:
        Vec<Alias>,
    pub direct: ::std::collections::HashSet<u32>,
    private: Map<u32, u32>,
}
pub struct Fine { pub ordered: indexmap::IndexMap<u32, u32> }
"#;
    let mut inv = Inventory::default();
    inv.add("lib.rs", source).unwrap();
    assert_eq!(
        inv.unordered(),
        ["lib.rs:Record::wrapped", "lib.rs:Record::direct"]
    );
}
