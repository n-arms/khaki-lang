use std::collections::{HashMap, HashSet};

use crate::{
    ast::{Enum, IntType, Path, Prim, Span, Struct, Type, TypeKind},
    typing::{
        Error,
        sig::{FuncDef, ModuleSig},
        solve::{CorResult, unify},
        sub::Sub,
    },
};

#[derive(Debug)]
pub struct Global {
    sigs: HashMap<Vec<String>, ModuleSig>,
}

impl Global {
    pub fn new(sigs: HashMap<Vec<String>, ModuleSig>) -> Self {
        Self { sigs }
    }
    pub fn get_module(&self, path: &Path) -> Result<&ModuleSig, Error> {
        self.sigs
            .get(&path.path)
            .ok_or_else(|| Error::UnknownPath(path.clone()))
    }
    pub fn get_enum(&self, path: &Path, name: &str) -> Result<&Enum, Error> {
        let en = self
            .get_module(path)?
            .enums
            .get(name)
            .ok_or_else(|| Error::UnknownName(name.to_owned(), path.span))?;
        Ok(en)
    }
    pub fn get_struct(&self, path: &Path, name: &str) -> Result<&Struct, Error> {
        let strukt = self
            .get_module(path)?
            .structs
            .get(name)
            .ok_or_else(|| Error::UnknownName(name.to_owned(), path.span))?;
        Ok(strukt)
    }
    pub fn get_func(&self, path: &Path, name: &str) -> Result<&FuncDef, Error> {
        let func = self
            .get_module(path)?
            .func_defs
            .get(name)
            .ok_or_else(|| Error::UnknownName(name.to_owned(), path.span))?;
        Ok(func)
    }
    pub fn get_cor(&self, path: &Path, name: &str) -> Result<&CorResult, Error> {
        self.get_module(path)?
            .cor_defs
            .get(name)
            .ok_or_else(|| Error::UnknownName(name.to_owned(), path.span))
    }
}

pub struct Local {
    next_unif: usize,
    sub: Sub,
    unifs: HashSet<usize>,
    ints: Vec<(Type, Span)>,
    int_or_bools: Vec<(Type, Span)>,
    is_cor: bool,
    return_type: Type,
    block_marks: Vec<usize>,
    opened: Vec<(String, usize)>,
}

impl Local {
    pub fn new(is_cor: bool, return_type: Type) -> Self {
        Self {
            // Id 0 is reserved for generic binders, so open-skolems never collide with them.
            next_unif: 1,
            sub: Sub::default(),
            unifs: HashSet::new(),
            ints: Vec::new(),
            int_or_bools: Vec::new(),
            is_cor,
            return_type,
            block_marks: Vec::new(),
            opened: Vec::new(),
        }
    }

    pub fn fresh(&mut self, span: Span) -> Type {
        let unif = self.next_unif;
        self.unifs.insert(unif);
        self.next_unif += 1;
        Type {
            kind: TypeKind::Unif(unif),
            span,
            children: Vec::new(),
        }
    }

    // Open an existential: mint a skolem and remember it for the escape check.
    pub fn open(&mut self, name: impl Into<String>, span: Span) -> Type {
        let name = name.into();
        let id = self.next_unif;
        self.next_unif += 1;
        self.opened.push((name.clone(), id));
        Type::skolem(name, id, span)
    }

    pub fn enter_block(&mut self) {
        self.block_marks.push(self.next_unif);
    }

    // Reject skolems opened in this block (or below) that reach the
    // result type or an outer unification variable.
    pub fn exit_block(&mut self, result: &Type, span: Span) -> Result<(), Error> {
        let mark = self.block_marks.pop().expect("unbalanced block");
        let mut resolved = result.clone();
        self.apply_type(&mut resolved);
        if let Some(offender) = Self::find_opened(&resolved, &self.opened, mark) {
            return Err(Error::CantUnifyAcrossOpen(offender, span));
        }
        let outer: Vec<Type> = self
            .sub
            .unifs
            .iter()
            .filter(|(unif, _)| **unif < mark)
            .map(|(_, typ)| typ.clone())
            .collect();
        for mut typ in outer {
            self.apply_type(&mut typ);
            if let Some(offender) = Self::find_opened(&typ, &self.opened, mark) {
                return Err(Error::CantUnifyAcrossOpen(offender, span));
            }
        }
        Ok(())
    }

    fn find_opened(typ: &Type, opened: &[(String, usize)], mark: usize) -> Option<Type> {
        if let TypeKind::Generic(name, id) = &typ.kind
            && *id >= mark
            && opened.iter().any(|(n, i)| n == name && i == id)
        {
            return Some(typ.clone());
        }
        typ.children
            .iter()
            .find_map(|child| Self::find_opened(child, opened, mark))
    }

    pub fn unify(&mut self, mut a: Type, mut b: Type, span: Span) -> Result<(), Error> {
        self.apply_type(&mut a);
        self.apply_type(&mut b);
        unify(
            &a,
            &b,
            span,
            &mut self.unifs,
            &mut self.sub,
            &mut self.next_unif,
        )
    }

    pub fn apply_type(&self, typ: &mut Type) {
        self.sub.typ(typ);
    }

    pub fn solve(mut self, span: Span) -> Result<Sub, Error> {
        // Default only int-constrained unifs to isize. Anything else
        // left over is ambiguous, so error instead of guessing.
        let isize_type = Type::int(IntType::isize(), span);
        let ints = std::mem::take(&mut self.ints);
        let int_or_bools = std::mem::take(&mut self.int_or_bools);
        for (typ, _) in ints.iter().chain(int_or_bools.iter()) {
            let mut resolved = typ.clone();
            self.sub.typ(&mut resolved);
            if let TypeKind::Unif(unif) = resolved.kind
                && self.unifs.contains(&unif)
            {
                self.unify(
                    Type {
                        kind: TypeKind::Unif(unif),
                        span,
                        children: vec![],
                    },
                    isize_type.clone(),
                    span,
                )?;
            }
        }
        for (mut typ, span) in ints {
            self.sub.typ(&mut typ);
            if !matches!(typ.kind, TypeKind::Primitive(Prim::Int(..))) {
                return Err(Error::BadInt(typ.clone(), span));
            }
        }
        for (mut typ, span) in int_or_bools {
            self.sub.typ(&mut typ);
            if !matches!(
                typ.kind,
                TypeKind::Primitive(Prim::Int(..)) | TypeKind::Primitive(Prim::Bool)
            ) {
                return Err(Error::BadInt(typ.clone(), span));
            }
        }
        if !self.unifs.is_empty() {
            return Err(Error::UnconstrainedType(span));
        }
        Ok(self.sub)
    }

    pub fn is_cor(&self) -> bool {
        self.is_cor
    }

    pub fn return_type(&self) -> Type {
        self.return_type.clone()
    }

    pub fn unify_int(&mut self, typ: Type, span: Span) {
        self.ints.push((typ, span));
    }

    pub fn unify_int_or_bool(&mut self, typ: Type, span: Span) {
        self.int_or_bools.push((typ, span));
    }
}

#[derive(Clone, Default)]
pub struct Scope {
    vars: HashMap<String, Type>,
}

impl Scope {
    pub fn set_var(&mut self, var: String, typ: Type) {
        self.vars.insert(var, typ);
    }

    pub fn get_var(&self, var: &str, span: Span) -> Result<&Type, Error> {
        self.vars
            .get(var)
            .ok_or_else(|| Error::UnknownName(var.to_string(), span))
    }
}
