use core::{fmt, hash};
use std::{collections::HashMap, hash::Hash};

use crate::ord_map::OrdMap;

pub type ByteIndex = usize;
pub type FileId = usize;

#[derive(Copy, Clone)]
pub struct Span {
    pub start: ByteIndex,
    pub end: ByteIndex,
    pub file_id: FileId,
}

#[derive(Clone)]
pub struct Path {
    pub path: Vec<String>,
    pub span: Span,
}

impl Path {
    pub fn new(path: Vec<String>, span: Span) -> Self {
        Self { path, span }
    }
    pub fn with(&self, name: String, span: Span) -> Self {
        let mut path = self.path.clone();
        path.push(name);
        Self::new(path, span)
    }

    pub fn popped(&self) -> Path {
        let mut path = self.path.clone();
        path.pop();
        Self::new(path, self.span)
    }
}

impl PartialEq for Path {
    fn eq(&self, other: &Self) -> bool {
        self.path == other.path
    }
}

impl Eq for Path {}

impl Hash for Path {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.path.hash(state);
    }
}

#[derive(Clone, Debug)]
pub struct Module {
    pub structs: HashMap<String, Struct>,
    pub enums: HashMap<String, Enum>,
    pub funcs: HashMap<String, Func>,
    // Wired in module resolution PR.
    #[allow(dead_code)]
    pub uses: Vec<Path>,
}

#[derive(Clone, Debug)]
pub struct Struct {
    pub name: String,
    pub generics: Vec<String>,
    pub fields: OrdMap<String, Type>,
    pub span: Span,
    // Wired in module resolution PR.
    #[allow(dead_code)]
    pub is_pub: bool,
}

#[derive(Clone, Debug)]
#[allow(dead_code)]
pub struct Enum {
    pub name: String,
    pub generics: Vec<String>,
    pub variants: Vec<EnumVariant>,
    pub span: Span,
    pub is_pub: bool,
}

#[derive(Clone, Debug)]
#[allow(dead_code)]
pub struct EnumVariant {
    pub name: String,
    pub payload: Vec<Type>,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct Func {
    pub name: String,
    pub generics: Vec<String>,
    pub args: Vec<(String, Type)>,
    pub result: Type,
    pub is_cor: bool,
    // Wired in module resolution PR.
    #[allow(dead_code)]
    pub is_pub: bool,
    #[allow(dead_code)]
    pub is_builtin: bool,
    pub body: Option<Expr>,
}

pub fn constructor_name(strukt: &str) -> String {
    strukt.to_owned()
}

pub fn std_slice_path(span: Span) -> Path {
    Path::new(vec!["std".into(), "slice".into()], span)
}

pub fn std_mem_path(span: Span) -> Path {
    Path::new(vec!["std".into(), "mem".into()], span)
}

#[derive(Clone)]
pub struct Type {
    pub kind: TypeKind,
    pub span: Span,
    pub children: Vec<Type>,
}

impl hash::Hash for Type {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.kind.hash(state);
        self.children.hash(state);
    }
}

impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        self.kind == other.kind && self.children == other.children
    }
}

impl fmt::Debug for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            TypeKind::Func(generics) => {
                let mut name = String::from("FuncType");
                if !generics.is_empty() {
                    name += "[ ";
                    for generic in generics {
                        name += generic;
                        name += " ";
                    }
                    name += "]";
                }
                let mut tuple = f.debug_tuple(&name);
                for child in &self.children {
                    tuple.field(child);
                }
                tuple.finish()
            }
            TypeKind::Any(any) => {
                write!(f, "any[{any}] {:?}", self.children[0])
            }
            TypeKind::Named(path, name) => {
                let mut tuple = f.debug_tuple(&format!("{path:?}{name:?}"));
                for child in &self.children {
                    tuple.field(child);
                }
                tuple.finish()
            }
            TypeKind::Cor(path, name) => {
                let mut tuple = f.debug_tuple(&format!("{path:?}<cor {name:?}>"));
                for child in &self.children {
                    tuple.field(child);
                }
                tuple.finish()
            }
            TypeKind::Primitive(prim) => {
                if self.children.is_empty() {
                    write!(f, "{prim:?}")
                } else {
                    let mut tuple = f.debug_tuple(&format!("{prim:?}"));
                    for child in &self.children {
                        tuple.field(child);
                    }
                    tuple.finish()
                }
            }
            TypeKind::Unif(u) => write!(f, "unif{u}"),
            TypeKind::Generic(name, unif) => {
                if *unif == 0 {
                    write!(f, "{name}")
                } else {
                    write!(f, "{name}#{unif}")
                }
            }
            TypeKind::Array(size) => write!(f, "[{:?} x {size}]", self.children[0]),
            TypeKind::Tuple => write!(f, "tuple{:?}", self.children),
        }
    }
}

impl Eq for Type {}

#[derive(Copy, Clone, PartialEq, Eq, Hash, Debug)]
pub struct IntType {
    width: usize,
    signed: bool,
}

const SIZE_WIDTH: usize = 8;

impl IntType {
    pub fn usize() -> Self {
        Self {
            width: SIZE_WIDTH,
            signed: false,
        }
    }
    pub fn isize() -> Self {
        Self {
            width: SIZE_WIDTH,
            signed: true,
        }
    }
    pub fn signed(width: usize) -> Self {
        Self {
            width,
            signed: true,
        }
    }
    pub fn unsigned(width: usize) -> Self {
        Self {
            width,
            signed: false,
        }
    }
    pub fn is_signed(&self) -> bool {
        self.signed
    }
    pub fn width(&self) -> usize {
        self.width
    }

    pub fn from_type(typ: &Type) -> Option<IntType> {
        match &typ.kind {
            TypeKind::Primitive(Prim::Int(int_type)) => Some(*int_type),
            _ => None,
        }
    }
}

impl Type {
    pub fn bool(span: Span) -> Type {
        Type {
            kind: TypeKind::Primitive(Prim::Bool),
            span,
            children: Vec::new(),
        }
    }

    pub fn named(path: Path, name: String, generics: Vec<Type>, span: Span) -> Self {
        Self {
            kind: TypeKind::Named(path, name),
            span,
            children: generics,
        }
    }

    pub fn cor(path: Path, name: String, generics: Vec<Type>, span: Span) -> Self {
        Self {
            kind: TypeKind::Cor(path, name),
            span,
            children: generics,
        }
    }

    pub fn generic(name: impl Into<String>, span: Span) -> Self {
        Self::skolem(name, 0, span)
    }

    pub fn skolem(name: impl Into<String>, id: usize, span: Span) -> Self {
        Self {
            kind: TypeKind::Generic(name.into(), id),
            span,
            children: Vec::new(),
        }
    }

    pub fn ptr(typ: Type, span: Span) -> Self {
        Self {
            kind: TypeKind::Primitive(Prim::Ptr),
            children: vec![typ],
            span,
        }
    }

    pub fn slice(typ: Type, span: Span) -> Self {
        Self::named(std_slice_path(span), "Slice".into(), vec![typ], span)
    }

    pub fn func(generics: Vec<String>, args: Vec<Type>, result: Type, span: Span) -> Type {
        let mut children = args;
        children.push(result);
        Type {
            kind: TypeKind::Func(generics),
            span,
            children,
        }
    }

    pub fn base(kind: TypeKind, span: Span) -> Self {
        Self {
            kind,
            span,
            children: Vec::new(),
        }
    }

    pub fn unit(span: Span) -> Type {
        Type {
            kind: TypeKind::Primitive(Prim::Unit),
            span,
            children: Vec::new(),
        }
    }

    pub fn never(span: Span) -> Type {
        Type {
            kind: TypeKind::Primitive(Prim::Never),
            span,
            children: Vec::new(),
        }
    }

    pub fn contains_never(&self) -> bool {
        if matches!(&self.kind, TypeKind::Primitive(Prim::Never)) {
            return true;
        }
        self.children.iter().any(Type::contains_never)
    }

    pub fn int(typ: IntType, span: Span) -> Self {
        Self {
            kind: TypeKind::Primitive(Prim::Int(typ)),
            span,
            children: Vec::new(),
        }
    }
}

#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum TypeKind {
    Func(Vec<String>),
    Any(String),
    Named(Path, String),
    // Witness table is gotten by calling path::string at runtime with the generics
    Cor(Path, String),
    Primitive(Prim),
    Unif(usize),
    Generic(String, usize),
    Array(usize),
    Tuple,
}

#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum Prim {
    Int(IntType),
    Bool,
    Unit,
    Never,
    Ptr,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Op {
    Builtin(String),
    Arith(Arith),
    Cmp(Cmp),
    Logic(Logic),
    Await,
    Yield,
    Return,
    Ref,
    Deref,
    If,
    While,
    Constructor(String),
    // (Slice[t], Int) -> t
    SliceIndex,
    Open(Option<(String, usize)>),
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Arith {
    Add,
    Sub,
    Neg,
    Mul,
    Div,
    Urem,
    ShiftLeft,
    ShiftRight,
    BitAnd,
    BitOr,
    BitNot,
    BitXor,
    Max,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Cmp {
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Logic {
    And,
    Or,
    Not,
}

#[derive(Clone, Debug)]
pub enum Expr {
    Var(String, Option<Type>, Span),
    /// all functions are of the form path.func(args)
    Func(Path, String, Option<Type>, Span),
    Literal(Literal, Option<Type>),
    Op(Op, Vec<Expr>, Option<Type>, Span),
    Call(Box<Expr>, Vec<Expr>, Option<(Type, Vec<Type>)>, Span),
    Block(Vec<Stmt>, Option<Box<Expr>>, Span),
    Field(Box<Expr>, String, Option<(Type, usize)>, Span),
    Match(Box<Expr>, Vec<(Pattern, Expr)>, Option<Type>, Span),
    Array(usize, Option<Vec<Expr>>, Option<Type>, Span),
    Tuple(Vec<Expr>, Option<Type>, Span),
    Any(Box<Expr>, Option<AnyMeta>, Span),
}

#[derive(Clone, Debug)]
pub struct AnyMeta {
    pub result: Type,
    pub existential: Type,
}

#[derive(Clone, Debug)]
#[allow(dead_code)]
pub enum Pattern {
    Var(String, Span),
    Tuple(Vec<Pattern>, bool, Span),
    Struct(String, Vec<Pattern>, bool, Span),
    Enum(Path, String, Vec<Pattern>, bool, Span),
}

#[derive(Clone, Debug)]
pub enum Stmt {
    Let(Pattern, Option<Type>, Expr),
    Set(Expr, Expr),
    Expr(Expr),
}

impl Expr {
    pub fn get_type(&self) -> Type {
        match self {
            Expr::Var(_, typ, _)
            | Expr::Literal(_, typ)
            | Expr::Op(_, _, typ, _)
            | Expr::Func(_, _, typ, _) => typ.clone().unwrap(),
            Expr::Call(_, _, meta, _) => meta.clone().unwrap().0,
            Expr::Field(_, _, meta, _) => meta.clone().unwrap().0,
            Expr::Block(_, expr, span) => {
                if let Some(expr) = expr {
                    expr.get_type()
                } else {
                    Type::unit(*span)
                }
            }
            Expr::Array(_, _, elem_type, span) => Type::slice(elem_type.clone().unwrap(), *span),
            Expr::Tuple(_, typ, _) => typ.clone().unwrap(),
            Expr::Match(_, _, typ, _) => typ.clone().unwrap(),
            Expr::Any(_, meta, _) => meta.as_ref().unwrap().result.clone(),
        }
    }

    pub fn span(&self) -> Span {
        match self {
            Expr::Var(_, _, span)
            | Expr::Func(_, _, _, span)
            | Expr::Op(_, _, _, span)
            | Expr::Call(_, _, _, span)
            | Expr::Block(_, _, span)
            | Expr::Field(_, _, _, span)
            | Expr::Array(_, _, _, span)
            | Expr::Tuple(_, _, span)
            | Expr::Match(_, _, _, span)
            | Expr::Any(_, _, span) => *span,
            Expr::Literal(literal, _) => match literal {
                Literal::Bool(_, span) | Literal::Number(_, span) | Literal::Unit(span) => *span,
            },
        }
    }
}

#[derive(Clone, Debug)]
pub enum Literal {
    Bool(bool, Span),
    Number(String, Span),
    Unit(Span),
}

impl Literal {
    pub fn span(&self) -> Span {
        match self {
            Literal::Number(_, span) | Literal::Bool(_, span) | Literal::Unit(span) => *span,
        }
    }
}

impl fmt::Debug for Span {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "[file {}]:{}..{}", self.file_id, self.start, self.end)
    }
}

impl Span {
    pub fn new(file_id: FileId, start: ByteIndex, end: ByteIndex) -> Self {
        Self {
            start,
            end,
            file_id,
        }
    }
}

impl fmt::Debug for Path {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for elem in &self.path {
            write!(f, "{elem}::")?;
        }
        Ok(())
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            TypeKind::Func(items) => {
                let generics = if items.is_empty() {
                    "".to_owned()
                } else {
                    format!("[{}]", items.join(", "))
                };
                let result = self.children.last().unwrap();
                let args: Vec<_> = self
                    .children
                    .iter()
                    .take(self.children.len() - 1)
                    .map(|c| format!("{c}"))
                    .collect();
                write!(f, "func{generics}({}) -> {result}", args.join(", "))
            }
            TypeKind::Any(name) => write!(f, "any[{name}] {}", self.children[0]),
            TypeKind::Named(path, name) => write!(f, "{path:?}{name}"),
            TypeKind::Cor(path, name) => write!(f, "{path:?}<cor {name}>"),
            TypeKind::Primitive(prim) => match prim {
                Prim::Int(int_type) => {
                    if int_type.signed {
                        write!(f, "I{}", int_type.width * 8)
                    } else {
                        write!(f, "U{}", int_type.width * 8)
                    }
                }
                Prim::Bool => write!(f, "Bool"),
                Prim::Unit => write!(f, "Unit"),
                Prim::Never => write!(f, "Never"),
                Prim::Ptr => write!(f, "{}*", self.children[0]),
            },
            TypeKind::Unif(unif) => write!(f, "unif{unif}"),
            TypeKind::Generic(name, _) => write!(f, "{name}"),
            TypeKind::Array(size) => write!(f, "[{size}]{}{{}}", self.children[0]),
            TypeKind::Tuple => {
                let elems: Vec<_> = self.children.iter().map(|c| format!("{c}")).collect();
                write!(f, "({})", elems.join(", "))
            }
        }
    }
}
