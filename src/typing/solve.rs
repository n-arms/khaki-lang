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
            unify(&fresh_a, &fresh_b, span, unifs, sub)?;
        }
    }
    match (&a.kind, &b.kind) {
        // TODO: support structural function/any type unification (ie should be able to unify `fn[T](T): T` and `fn[L](L): L`, or `any[T] T` and `any[L] L`)
        (Func(g1), Func(g2)) if g1 == g2 => {}
        (Any(g1), Any(g2)) if g1 == g2 => {}
        (Primitive(prim1), Primitive(prim2)) if prim1 == prim2 => {}
        (Named(path1, name1), Named(path2, name2)) if path1 == path2 && name1 == name2 => {}
        (Cor(path1, name1), Cor(path2, name2)) if path1 == path2 && name1 == name2 => {}
        (Generic(name1, id1), Generic(name2, id2)) if name1 == name2 && id1 == id2 => {}
        (Unif(u), Unif(v)) if u == v => {}
        (Unif(u), _) => {
            bind(*u, b.clone(), span, unifs, sub)?;
        }
        (_, Unif(u)) => {
            bind(*u, a.clone(), span, unifs, sub)?;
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

fn bind(
    unif: usize,
    typ: Type,
    span: Span,
    unifs: &mut HashSet<usize>,
    sub: &mut Sub,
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
        unify(&old, &typ, span, unifs, sub)?;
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

    #[test]
    fn rejects_infinite_type() {
        let mut unifs = HashSet::from([0]);
        let mut sub = Sub::default();
        let var = Type {
            kind: TypeKind::Unif(0),
            span: span(),
            children: Vec::new(),
        };
        let sliced = Type::slice(var, span());
        assert!(bind(0, sliced, span(), &mut unifs, &mut sub).is_err());
    }

    #[test]
    fn rejects_arity_mismatch() {
        let mut unifs = HashSet::new();
        let mut sub = Sub::default();
        let one = pair(vec![i32()]);
        let two = pair(vec![i32(), i32()]);
        assert!(unify(&one, &two, span(), &mut unifs, &mut sub).is_err());
    }

    #[test]
    fn bind_uses_existing_sub() {
        let mut unifs = HashSet::from([0, 1]);
        let mut sub = Sub::default();
        let target = Type {
            kind: TypeKind::Unif(1),
            span: span(),
            children: Vec::new(),
        };
        sub.set_unif(1, i32());
        bind(0, target, span(), &mut unifs, &mut sub).unwrap();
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
        let var = Type {
            kind: TypeKind::Unif(0),
            span: span(),
            children: Vec::new(),
        };
        let left = pair(vec![var.clone(), Type::slice(var, span())]);
        let right = pair(vec![i32(), Type::slice(i32(), span())]);
        unify(&left, &right, span(), &mut unifs, &mut sub).unwrap();
    }
}
