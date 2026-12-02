use std::collections::HashSet;

use crate::{
    ast::{Span, Type, TypeKind},
    typing::{Error, sub::Sub},
};

#[derive(Debug)]
pub struct CorResult {
    pub generics: Vec<String>,
    pub result: Type,
}

pub fn unify(
    a: &Type,
    b: &Type,
    span: Span,
    unifs: &mut HashSet<usize>,
    sub: &mut Sub,
    fresh: &mut usize,
) -> Result<(), Error> {
    use TypeKind::*;
    if a.kind == b.kind {
        if a.children.len() != b.children.len() {
            return Err(Error::TypeMismatch(a.clone(), b.clone(), span));
        }
        for i in 0..a.children.len() {
            let mut fresh_a = a.children[i].clone();
            let mut fresh_b = b.children[i].clone();
            sub.typ(&mut fresh_a);
            sub.typ(&mut fresh_b);
            unify(&fresh_a, &fresh_b, span, unifs, sub, fresh)?;
        }
    }
    match (&a.kind, &b.kind) {
        (Func(g1), Func(g2)) if g1 != g2 => {
            unify_poly(a, b, span, unifs, sub, fresh)?;
        }
        (Func(..), Func(..)) => {}
        (Any(g1), Any(g2)) if g1 != g2 => {
            unify_poly(a, b, span, unifs, sub, fresh)?;
        }
        (Any(..), Any(..)) => {}
        (Primitive(prim1), Primitive(prim2)) if prim1 == prim2 => {}
        (Named(path1, name1), Named(path2, name2)) if path1 == path2 && name1 == name2 => {}
        (Cor(path1, name1), Cor(path2, name2)) if path1 == path2 && name1 == name2 => {}
        (Generic(name1, id1), Generic(name2, id2)) if name1 == name2 && id1 == id2 => {}
        (Tuple, Tuple) => {}
        (Unif(u), Unif(v)) if u == v => {}
        (Unif(u), _) => {
            bind(*u, b.clone(), span, unifs, sub, fresh)?;
        }
        (_, Unif(u)) => {
            bind(*u, a.clone(), span, unifs, sub, fresh)?;
        }
        _ => return Err(Error::TypeMismatch(a.clone(), b.clone(), span)),
    }
    Ok(())
}

fn occurs(unif: usize, typ: &Type) -> bool {
    if typ.kind == TypeKind::Unif(unif) {
        return true;
    }
    typ.children.iter().any(|child| occurs(unif, child))
}

// Both sides bind the same number of names. Rename each pair onto one
// fresh variable so nested binders cannot capture the substitution.
fn unify_poly(
    a: &Type,
    b: &Type,
    span: Span,
    unifs: &mut HashSet<usize>,
    sub: &mut Sub,
    fresh: &mut usize,
) -> Result<(), Error> {
    use TypeKind::*;
    let (names_a, names_b) = match (&a.kind, &b.kind) {
        (Func(g1), Func(g2)) => (g1.as_slice(), g2.as_slice()),
        (Any(g1), Any(g2)) => (std::slice::from_ref(g1), std::slice::from_ref(g2)),
        _ => unreachable!(),
    };
    if names_a.len() != names_b.len() || a.children.len() != b.children.len() {
        return Err(Error::TypeMismatch(a.clone(), b.clone(), span));
    }
    let mut ren = sub.clone();
    let mut fresh_names = Vec::with_capacity(names_a.len());
    for name in names_a {
        let id = *fresh;
        *fresh += 1;
        fresh_names.push(Type::skolem(name.clone(), id, span));
    }
    for (name, typ) in names_a.iter().zip(&fresh_names) {
        ren.set_generic(name.clone(), typ.clone());
    }
    for (name, typ) in names_b.iter().zip(&fresh_names) {
        ren.set_generic(name.clone(), typ.clone());
    }
    for (a, b) in a.children.iter().zip(&b.children) {
        let mut renamed_a = a.clone();
        let mut renamed_b = b.clone();
        ren.typ(&mut renamed_a);
        ren.typ(&mut renamed_b);
        unify(&renamed_a, &renamed_b, span, unifs, sub, fresh)?;
    }
    Ok(())
}

fn bind(
    unif: usize,
    typ: Type,
    span: Span,
    unifs: &mut HashSet<usize>,
    sub: &mut Sub,
    fresh: &mut usize,
) -> Result<(), Error> {
    let mut typ = typ;
    sub.typ(&mut typ);
    if occurs(unif, &typ) {
        let var = Type {
            kind: TypeKind::Unif(unif),
            span,
            children: Vec::new(),
        };
        return Err(Error::TypeMismatch(var, typ, span));
    }
    unifs.remove(&unif);
    let mut new_sub = Sub::default();
    new_sub.set_unif(unif, typ.clone());
    for existing in sub.unifs.values_mut() {
        new_sub.typ(existing);
    }
    if let Some(old) = sub.get_unif(unif).cloned() {
        unify(&old, &typ, span, unifs, sub, fresh)?;
    } else {
        sub.set_unif(unif, typ);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{IntType, Path};

    fn span() -> Span {
        Span::new(0, 0, 0)
    }

    fn i32() -> Type {
        Type::int(IntType::signed(4), span())
    }

    fn pair(elems: Vec<Type>) -> Type {
        Type::named(Path::new(vec![], span()), "Pair".into(), elems, span())
    }

    fn generic(name: &str) -> Type {
        Type::generic(name.to_owned(), span())
    }

    fn func(gens: &[&str], args: Vec<Type>, result: Type) -> Type {
        Type::func(
            gens.iter().map(|s| (*s).to_owned()).collect(),
            args,
            result,
            span(),
        )
    }

    fn any(name: &str, inner: Type) -> Type {
        Type {
            kind: TypeKind::Any(name.to_owned()),
            span: span(),
            children: vec![inner],
        }
    }

    fn fresh_counter() -> usize {
        100
    }

    #[test]
    fn rejects_infinite_type() {
        let mut unifs = HashSet::from([0]);
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let var = Type {
            kind: TypeKind::Unif(0),
            span: span(),
            children: Vec::new(),
        };
        let sliced = Type::slice(var, span());
        assert!(bind(0, sliced, span(), &mut unifs, &mut sub, &mut fresh).is_err());
    }

    #[test]
    fn rejects_arity_mismatch() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let one = pair(vec![i32()]);
        let two = pair(vec![i32(), i32()]);
        assert!(unify(&one, &two, span(), &mut unifs, &mut sub, &mut fresh).is_err());
    }

    #[test]
    fn bind_uses_existing_sub() {
        let mut unifs = HashSet::from([0, 1]);
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let target = Type {
            kind: TypeKind::Unif(1),
            span: span(),
            children: Vec::new(),
        };
        sub.set_unif(1, i32());
        bind(0, target, span(), &mut unifs, &mut sub, &mut fresh).unwrap();
        let mut got = Type {
            kind: TypeKind::Unif(0),
            span: span(),
            children: Vec::new(),
        };
        sub.typ(&mut got);
        assert_eq!(got, i32());
    }

    #[test]
    fn second_child_sees_first_binding() {
        let mut unifs = HashSet::from([0]);
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let var = Type {
            kind: TypeKind::Unif(0),
            span: span(),
            children: Vec::new(),
        };
        let left = pair(vec![var.clone(), Type::slice(var, span())]);
        let right = pair(vec![i32(), Type::slice(i32(), span())]);
        unify(&left, &right, span(), &mut unifs, &mut sub, &mut fresh).unwrap();
    }

    #[test]
    fn alpha_func_unifies() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let f = func(&["T"], vec![generic("T")], generic("T"));
        let g = func(&["U"], vec![generic("U")], generic("U"));
        unify(&f, &g, span(), &mut unifs, &mut sub, &mut fresh).unwrap();
    }

    #[test]
    fn alpha_func_rejects_mismatch() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let f = func(&["T"], vec![generic("T")], generic("T"));
        let g = func(&["U"], vec![generic("U")], i32());
        assert!(unify(&f, &g, span(), &mut unifs, &mut sub, &mut fresh).is_err());
    }

    #[test]
    fn alpha_func_rejects_binder_count() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let f = func(&["T", "S"], vec![generic("T")], generic("S"));
        let g = func(&["U"], vec![generic("U")], generic("U"));
        assert!(unify(&f, &g, span(), &mut unifs, &mut sub, &mut fresh).is_err());
    }

    #[test]
    fn alpha_nested_shadowing() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let inner_a = func(&["S"], vec![generic("S")], generic("T"));
        let a = func(&["T"], vec![inner_a], generic("T"));
        let inner_b = func(&["T"], vec![generic("T")], generic("U"));
        let b = func(&["U"], vec![inner_b], generic("U"));
        unify(&a, &b, span(), &mut unifs, &mut sub, &mut fresh).unwrap();
    }

    #[test]
    fn alpha_any_unifies() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let a = any("T", generic("T"));
        let b = any("U", generic("U"));
        unify(&a, &b, span(), &mut unifs, &mut sub, &mut fresh).unwrap();
    }

    #[test]
    fn alpha_any_rejects_mismatch() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let mut fresh = fresh_counter();
        let a = any("T", generic("T"));
        let b = any("U", i32());
        assert!(unify(&a, &b, span(), &mut unifs, &mut sub, &mut fresh).is_err());
    }
}
