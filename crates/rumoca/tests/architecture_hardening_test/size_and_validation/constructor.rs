//! Check the actual call sites and owner declarations, without treating a
//! comment, unrelated function or string literal as construction evidence.
use syn::{Expr, ImplItem, Item, Stmt, Type, TypeParamBound, WherePredicate};

fn called(expr: &Expr, path: &[&str]) -> bool {
    matches!(expr,Expr::Call(call) if matches!(call.func.as_ref(),Expr::Path(p)
        if p.qself.is_none() && p.path.segments.iter().map(|s|s.ident.to_string()).eq(path.iter().copied())))
}

fn uses_owner(file: &syn::File) -> bool {
    let imported = file.items.iter().any(|item| matches!(item,Item::Use(item)
        if matches!(&item.tree,syn::UseTree::Rename(r) if r.ident=="rumoca_ir_dae" && r.rename=="dae")));
    imported
        && file.items.iter().any(|item| {
            let Item::Fn(f) = item else { return false };
            f.sig.ident == "construct_with_evidence"
                && f.block.stmts.iter().any(|stmt| {
                    let Stmt::Local(local) = stmt else {
                        return false;
                    };
                    let Some(init) = &local.init else {
                        return false;
                    };
                    let Expr::Try(result) = init.expr.as_ref() else {
                        return false;
                    };
                    let Expr::MethodCall(mapped) = result.expr.as_ref() else {
                        return false;
                    };
                    matches!(&local.pat,syn::Pat::Ident(id) if id.ident=="dae")
                        && mapped.method == "map_err"
                        && called(&mapped.receiver, &["dae", "Dae", "construct_with_metadata"])
                })
        })
}

fn branded(f: &syn::ImplItemFn) -> bool {
    f.sig.generics.where_clause.iter().flat_map(|c| &c.predicates).any(|predicate| {
        let WherePredicate::Type(t)=predicate else {return false};
        t.bounds.iter().any(|bound| {
            let TypeParamBound::Trait(bound)=bound else {return false};
            let Some(binder)=&bound.lifetimes else {return false};
            let Some(segment)=bound.path.segments.last() else {return false};
            let syn::PathArguments::Parenthesized(args)=&segment.arguments else {return false};
            let Some(Type::Reference(arg))=args.inputs.first() else {return false};
            let Type::Path(path)=arg.elem.as_ref() else {return false};
            let Some(owner)=path.path.segments.last() else {return false};
            let syn::PathArguments::AngleBracketed(params)=&owner.arguments else {return false};
            let Some(syn::GenericArgument::Lifetime(brand))=params.args.first() else {return false};
            segment.ident=="FnOnce" && arg.mutability.is_some() && owner.ident=="DaeConstruction" &&
                binder.lifetimes.iter().any(|l|matches!(l,syn::GenericParam::Lifetime(p) if p.lifetime.ident==brand.ident))
        })
    })
}

fn checked_body(block: &syn::Block) -> bool {
    let metadata=block.stmts.iter().position(|stmt|
        matches!(stmt,Stmt::Expr(Expr::Try(t),_) if called(&t.expr,&["root_metadata","check"])));
    let build = block.stmts.iter().position(|stmt| {
        matches!(stmt,Stmt::Expr(Expr::Block(b),_) if b.block.stmts.iter().any(|s|
            matches!(s,Stmt::Expr(Expr::Try(t),_) if called(&t.expr,&["build"]))))
    });
    let finish=block.stmts.iter().position(|stmt|
        matches!(stmt,Stmt::Local(local) if local.init.as_ref().is_some_and(|init|
            matches!(init.expr.as_ref(),Expr::Try(t) if matches!(t.expr.as_ref(),Expr::MethodCall(call)
                if call.method=="finish_construction" && matches!(call.receiver.as_ref(),Expr::Path(p) if p.path.is_ident("storage")))))));
    matches!((metadata,build,finish),(Some(a),Some(b),Some(c)) if a < b && b < c)
}

fn owner(file: &syn::File) -> bool {
    let mut delegates = false;
    let mut checks = false;
    for item in &file.items {
        let Item::Impl(item) = item else { continue };
        if item.trait_.is_some()
            || !matches!(item.self_ty.as_ref(),Type::Path(p) if p.path.is_ident("Dae"))
        {
            continue;
        }
        for item in &item.items {
            let ImplItem::Fn(f) = item else { continue };
            if !matches!(f.vis, syn::Visibility::Public(_)) || !branded(f) {
                continue;
            }
            if f.sig.ident == "construct" {
                delegates |= matches!(f.block.stmts.last(),Some(Stmt::Expr(expr,None)) if called(expr,&["Self","construct_with_metadata"]));
            }
            if f.sig.ident == "construct_with_metadata" {
                checks |= checked_body(&f.block);
            }
        }
    }
    delegates && checks
}

pub(super) fn canonical(phase: &str, model: &str) -> bool {
    uses_owner(&syn::parse_file(phase).expect("phase syntax"))
        && owner(&syn::parse_file(model).expect("model syntax"))
}

#[test]
fn test_todae_uses_constructor_rejects_decoys_and_missing_checks() {
    let phase = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../rumoca-phase-dae/src/construction.rs"
    ));
    let model = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../rumoca-ir-dae/src/model.rs"
    ));
    assert!(canonical(phase, model));
    let decoy = format!(
        "{}\n// Dae::construct(",
        phase.replace("Dae::construct_with_metadata", "Dae::other")
    );
    assert!(!canonical(&decoy, model));
    for replacement in [
        "root_metadata::check",
        "Self::construct_with_metadata",
        "finish_construction",
        "FnOnce",
    ] {
        assert!(
            !canonical(phase, &model.replace(replacement, "other")),
            "{replacement}"
        );
    }
}
