use super::*;

fn token(text: &str) -> Token {
    Token {
        text: Arc::from(text),
        ..Token::default()
    }
}

fn long_class(name: &str, def_id: DefId) -> ClassDef {
    let name = token(name);
    ClassDef {
        def_id: Some(def_id),
        name: name.clone(),
        end_name_token: Some(name),
        ..ClassDef::default()
    }
}

fn short_alias(name: &str, def_id: DefId, base_def_id: Option<DefId>) -> ClassDef {
    ClassDef {
        def_id: Some(def_id),
        name: token(name),
        extends: vec![Extend {
            base_name: Name::from_string("Base"),
            base_def_id,
            ..Extend::default()
        }],
        ..ClassDef::default()
    }
}

fn index(classes: impl IntoIterator<Item = (String, ClassDef)>) -> ClassTree {
    let mut tree = ClassTree::new();
    tree.definitions.classes.extend(classes);
    tree
}

#[test]
fn long_class_extending_a_lexical_descendant_is_nonreplaceable() {
    let modelica_id = DefId::new(91_001);
    let icons_id = DefId::new(91_002);
    let package_id = DefId::new(91_003);
    let package = long_class("Package", package_id);
    let mut icons = long_class("Icons", icons_id);
    icons.classes.insert("Package".to_string(), package);
    let mut modelica = long_class("Modelica", modelica_id);
    modelica.extends.push(Extend {
        base_name: Name::from_string("Modelica.Icons.Package"),
        base_def_id: Some(package_id),
        ..Extend::default()
    });
    modelica.classes.insert("Icons".to_string(), icons);
    let tree = index([("Modelica".to_string(), modelica)]);
    let index = ClassDefIndex::from_tree(&tree);

    assert!(index.proves_transitively_non_replaceable_path([modelica_id]));
    assert!(index.proves_transitively_non_replaceable_path([package_id]));
}

#[test]
fn short_alias_to_a_nonreplaceable_reference_is_nonreplaceable() {
    let base_id = DefId::new(91_011);
    let alias_id = DefId::new(91_012);
    let tree = index([
        ("Base".to_string(), long_class("Base", base_id)),
        (
            "Alias".to_string(),
            short_alias("Alias", alias_id, Some(base_id)),
        ),
    ]);
    let index = ClassDefIndex::from_tree(&tree);

    assert!(index.proves_transitively_non_replaceable_path([alias_id]));
}

#[test]
fn short_alias_to_a_replaceable_reference_is_not_nonreplaceable() {
    let base_id = DefId::new(91_021);
    let alias_id = DefId::new(91_022);
    let mut base = long_class("Base", base_id);
    base.is_replaceable = true;
    let tree = index([
        ("Base".to_string(), base),
        (
            "Alias".to_string(),
            short_alias("Alias", alias_id, Some(base_id)),
        ),
    ]);
    let index = ClassDefIndex::from_tree(&tree);

    assert!(!index.proves_transitively_non_replaceable_path([alias_id]));
}

#[test]
fn unresolved_short_alias_is_not_nonreplaceable() {
    let alias_id = DefId::new(91_031);
    let tree = index([("Alias".to_string(), short_alias("Alias", alias_id, None))]);
    let index = ClassDefIndex::from_tree(&tree);

    assert!(!index.proves_transitively_non_replaceable_path([alias_id]));
}

#[test]
fn short_alias_cycle_is_not_nonreplaceable() {
    let a_id = DefId::new(91_041);
    let b_id = DefId::new(91_042);
    let tree = index([
        ("A".to_string(), short_alias("A", a_id, Some(b_id))),
        ("B".to_string(), short_alias("B", b_id, Some(a_id))),
    ]);
    let index = ClassDefIndex::from_tree(&tree);

    assert!(!index.proves_transitively_non_replaceable_path([a_id]));
    assert!(!index.proves_transitively_non_replaceable_path([b_id]));
}

#[test]
fn replaceable_exposure_parent_is_not_nonreplaceable() {
    let package_id = DefId::new(91_051);
    let function_id = DefId::new(91_052);
    let function = long_class("f", function_id);
    let mut package = long_class("P", package_id);
    package.is_replaceable = true;
    package.classes.insert("f".to_string(), function);
    let tree = index([("P".to_string(), package)]);
    let index = ClassDefIndex::from_tree(&tree);

    assert!(!index.proves_transitively_non_replaceable_path([function_id]));
}

/// `model M  replaceable package Medium = Base; ... Medium.f(..)`: the
/// alias segment is selected at translation when its right-hand side is
/// transitively non-replaceable, and not when that side is replaceable.
fn selected_alias_path(base_replaceable: bool) -> bool {
    let model_id = DefId::new(91_061);
    let alias_id = DefId::new(91_062);
    let base_id = DefId::new(91_063);
    let function_id = DefId::new(91_064);
    let mut function = long_class("f", function_id);
    function.class_type = rumoca_core::ClassType::Function;
    function.is_replaceable = true;
    let mut base = long_class("Base", base_id);
    base.is_replaceable = base_replaceable;
    base.classes.insert("f".to_string(), function);
    let mut alias = short_alias("Medium", alias_id, Some(base_id));
    alias.class_type = rumoca_core::ClassType::Package;
    alias.is_replaceable = true;
    let mut model = long_class("M", model_id);
    model.classes.insert("Medium".to_string(), alias);
    let tree = index([("M".to_string(), model), ("Base".to_string(), base)]);
    let index = ClassDefIndex::from_tree(&tree);
    assert!(!index.proves_transitively_non_replaceable_path([alias_id]));
    index.proves_selected_function_path([alias_id, function_id])
}

#[test]
fn replaceable_package_alias_to_a_fixed_package_selects_its_function() {
    assert!(selected_alias_path(false));
}

#[test]
fn replaceable_package_alias_to_a_replaceable_package_is_not_selected() {
    assert!(!selected_alias_path(true));
}
