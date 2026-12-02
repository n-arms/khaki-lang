use std::ops::Range;

use chumsky::{
    IterParser, ParseResult, Parser,
    error::Rich,
    extra::{Full, ParserExtra},
    input::{Input, MapExtra},
    pratt::{infix, left, postfix, prefix},
    prelude::{choice, just, recursive},
    span::SimpleSpan,
};

use logos::Logos;
use std::collections::HashMap;
use std::sync::LazyLock;

use crate::{
    ast::{
        Arith, Cmp, Enum, EnumVariant, Expr, FileId, Func, IntType, Literal, Logic, Module, Op,
        Path, Pattern, Span, Stmt, Struct, Type, TypeKind, constructor_name,
    },
    parser::token::TokenKind,
};

pub mod token;

#[allow(dead_code)]
#[derive(Debug)]
pub struct BadToken(pub Range<usize>);

pub fn scan_program(text: &str) -> Result<Vec<(TokenKind, SimpleSpan)>, BadToken> {
    let token_iter = TokenKind::lexer(text);
    let mut tokens = Vec::new();
    for (token_kind, span) in token_iter.spanned() {
        tokens.push((
            token_kind.map_err(|_| BadToken(span.clone()))?,
            SimpleSpan::from(span),
        ));
    }
    Ok(tokens)
}

pub fn parse_program<'a>(
    text: &'a str,
    tokens: &'a [(TokenKind, SimpleSpan)],
    file_id: FileId,
) -> ParseResult<Module, Rich<'a, TokenKind>> {
    let eoi = SimpleSpan::from(text.len()..text.len());
    let input = tokens.split_token_span(eoi);

    let parser = program(text, file_id);
    parser.parse(input)
}

type Ctx<'a> = Full<Rich<'a, TokenKind>, (), ()>;

/// Shared Found/expected rendering, so file and package loading report
/// the same parse errors as the single-source test helper.
pub fn parse_diagnostics<'a, 'b>(
    file_id: FileId,
    errors: impl IntoIterator<Item = &'b Rich<'a, TokenKind>>,
) -> Vec<(String, Span)>
where
    'a: 'b,
{
    errors
        .into_iter()
        .map(|e| {
            let span = e.span();
            let mut error_text = String::from("Found ");
            if let Some(found) = e.found() {
                error_text += &found.to_string();
            } else {
                error_text += "EOF"
            }
            error_text += " expected ";
            let expected: Vec<_> = e.expected().map(std::string::ToString::to_string).collect();
            if expected.is_empty() {
                error_text += " nothing.";
            } else if expected.len() == 1 {
                error_text += &expected[0];
            } else {
                error_text += "one of ";
                error_text += &expected.join(", ");
            }
            (error_text, Span::new(file_id, span.start, span.end))
        })
        .collect()
}

fn list<'a, I: Input<'a, Token = TokenKind, Span = SimpleSpan>, T: Clone>(
    elem: impl Parser<'a, I, T, Ctx<'a>> + Clone,
    _file_id: FileId,
) -> impl Parser<'a, I, Vec<T>, Ctx<'a>> + Clone {
    elem.clone()
        .then(
            just(TokenKind::Comma)
                .ignore_then(elem)
                .repeated()
                .collect::<Vec<_>>(),
        )
        .map(|(first, mut rest)| {
            rest.insert(0, first);
            rest
        })
        .or_not()
        .map(std::option::Option::unwrap_or_default)
}

fn get_span<'src, 'b, I: Input<'src, Span = SimpleSpan>, E: ParserExtra<'src, I>>(
    extra: &mut MapExtra<'src, 'b, I, E>,
    file_id: FileId,
) -> Span {
    let span: SimpleSpan = extra.span();
    Span::new(file_id, span.start, span.end)
}

fn program<'a, I: Input<'a, Token = TokenKind, Span = SimpleSpan>>(
    input: &'a str,
    file_id: FileId,
) -> impl Parser<'a, I, Module, Ctx<'a>> {
    module(input, file_id)
}

static INT_TYPES: LazyLock<HashMap<&'static str, IntType>> = LazyLock::new(|| {
    HashMap::from([
        ("U64", IntType::unsigned(8)),
        ("U32", IntType::unsigned(4)),
        ("U16", IntType::unsigned(2)),
        ("U8", IntType::unsigned(1)),
        ("I64", IntType::signed(8)),
        ("I32", IntType::signed(4)),
        ("I16", IntType::signed(2)),
        ("I8", IntType::signed(1)),
        ("Usize", IntType::usize()),
        ("Isize", IntType::isize()),
    ])
});

fn module<'a, I: Input<'a, Token = TokenKind, Span = SimpleSpan>>(
    input: &'a str,
    file_id: FileId,
) -> impl Parser<'a, I, Module, Ctx<'a>> {
    let typ = recursive(move |typ| {
        let path = name(input)
            .then_ignore(just(TokenKind::DoubleColon))
            .repeated()
            .collect()
            .then(upper_name(input));
        let named = path
            .then(
                list(typ.clone(), file_id)
                    .delimited_by(just(TokenKind::LeftSquare), just(TokenKind::RightSquare))
                    .or_not()
                    .map(std::option::Option::unwrap_or_default),
            )
            .map_with(
                move |((path, name), children): ((Vec<String>, String), Vec<Type>), e| {
                    if let Some(int_type) = INT_TYPES.get(name.as_str()) {
                        Type::int(*int_type, get_span(e, file_id))
                    } else if name == "Bool" {
                        Type::bool(get_span(e, file_id))
                    } else if name == "Unit" {
                        Type::unit(get_span(e, file_id))
                    } else if name == "Never" {
                        Type::never(get_span(e, file_id))
                    } else {
                        Type {
                            kind: TypeKind::Named(Path::new(path, get_span(e, file_id)), name),
                            span: get_span(e, file_id),
                            children,
                        }
                    }
                },
            );
        let generic = name(input)
            .map_with(move |name, e| Type::base(TypeKind::Generic(name, 0), get_span(e, file_id)));
        let slice = just(TokenKind::LeftSquare)
            .ignore_then(just(TokenKind::RightSquare))
            .ignore_then(typ.clone())
            .map_with(move |elem, e| Type::slice(elem, get_span(e, file_id)));
        let any = just(TokenKind::Any)
            .ignore_then(
                name(input).delimited_by(just(TokenKind::LeftSquare), just(TokenKind::RightSquare)),
            )
            .then(typ.clone())
            .map_with(move |(var, typ), e| Type {
                kind: TypeKind::Any(var),
                children: vec![typ],
                span: get_span(e, file_id),
            });
        let func = just(TokenKind::Func)
            .ignore_then(
                list(name(input), file_id)
                    .delimited_by(just(TokenKind::LeftSquare), just(TokenKind::RightSquare))
                    .or_not()
                    .map(std::option::Option::unwrap_or_default),
            )
            .then(
                list(typ.clone(), file_id)
                    .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen)),
            )
            .then_ignore(just(TokenKind::Colon))
            .then(typ.clone())
            .map_with(move |((generics, args), result), e| {
                Type::func(generics, args, result, get_span(e, file_id))
            });

        let tuple = typ
            .clone()
            .then(
                just(TokenKind::Comma)
                    .ignore_then(typ.clone())
                    .repeated()
                    .at_least(1)
                    .collect::<Vec<_>>(),
            )
            .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen))
            .map_with(move |(first, mut rest), e| {
                rest.insert(0, first);
                Type {
                    kind: TypeKind::Tuple,
                    span: get_span(e, file_id),
                    children: rest,
                }
            });
        let paren_type = typ
            .clone()
            .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen));
        let base = generic
            .or(named)
            .or(slice)
            .or(func)
            .or(any)
            .or(tuple)
            .or(paren_type);
        base.then(just(TokenKind::Star).repeated().collect::<Vec<_>>())
            .map_with(move |(mut typ, stars), e| {
                for _star in stars {
                    typ = Type::ptr(typ, get_span(e, file_id));
                }
                typ
            })
    });

    let expr = {
        let typ = typ.clone();
        recursive(move |expr| {
            let number =
                num(input).map_with(move |num, e| Literal::Number(num, get_span(e, file_id)));
            let _true = just(TokenKind::True)
                .map_with(move |_, e| Literal::Bool(true, get_span(e, file_id)));
            let _false = just(TokenKind::False)
                .map_with(move |_, e| Literal::Bool(false, get_span(e, file_id)));
            let literal = number
                .or(_true)
                .or(_false)
                .map(|lit| Expr::Literal(lit, None));
            let unqualified_constructor = upper_name(input).map_with(move |name, e| {
                Expr::Func(
                    Path::new(vec![], get_span(e, file_id)),
                    name,
                    None,
                    get_span(e, file_id),
                )
            });
            let pathed_callable = name(input)
                .then(
                    just(TokenKind::DoubleColon)
                        .ignore_then(name(input))
                        .repeated()
                        .collect::<Vec<_>>(),
                )
                .then(
                    just(TokenKind::DoubleColon)
                        .ignore_then(upper_name(input))
                        .or_not(),
                )
                .map_with(move |((prefix, mut path), end), e| {
                    if path.is_empty() && end.is_none() {
                        Expr::Var(prefix, None, get_span(e, file_id))
                    } else {
                        path.insert(0, prefix);
                        if let Some(func_name) = end {
                            let constructor = constructor_name(&func_name);
                            Expr::Func(
                                Path::new(path, get_span(e, file_id)),
                                constructor,
                                None,
                                get_span(e, file_id),
                            )
                        } else {
                            let func_name = path.pop().unwrap();
                            Expr::Func(
                                Path::new(path, get_span(e, file_id)),
                                func_name,
                                None,
                                get_span(e, file_id),
                            )
                        }
                    }
                });

            let path_elem_ctor = name(input).or(upper_name(input));
            // Parse `P1::P2::Enum::Variant` as a full path, then split off the
            // last two UpperNames as enum + variant. Case-check via first char
            // since both Name and UpperName produce Strings.
            let enum_ctor = path_elem_ctor
                .clone()
                .then(
                    just(TokenKind::DoubleColon)
                        .ignore_then(path_elem_ctor.clone())
                        .repeated()
                        .at_least(1)
                        .collect::<Vec<_>>(),
                )
                .try_map_with(move |(first, mut rest), e| {
                    rest.insert(0, first);
                    if rest.len() < 2 {
                        return Err(Rich::custom(e.span(), "expected Enum::Variant".to_string()));
                    }
                    let variant = rest.pop().unwrap();
                    let enum_name = rest.pop().unwrap();
                    let is_upper = |s: &String| s.chars().next().is_some_and(char::is_uppercase);
                    if !is_upper(&enum_name) || !is_upper(&variant) {
                        return Err(Rich::custom(e.span(), "expected Enum::Variant".to_string()));
                    }
                    Ok(Expr::Func(
                        Path::new(
                            {
                                let mut path = rest;
                                path.push(enum_name);
                                path
                            },
                            get_span(e, file_id),
                        ),
                        variant,
                        None,
                        get_span(e, file_id),
                    ))
                });
            let array_literal = just(TokenKind::LeftSquare)
                .ignore_then(num(input).or_not())
                .then_ignore(just(TokenKind::RightSquare))
                .then(typ.clone().or_not())
                .then(
                    list(expr.clone(), file_id)
                        .delimited_by(just(TokenKind::LeftBrace), just(TokenKind::RightBrace)),
                )
                .map_with(move |((size, typ), elems), e| {
                    if let Some(size) = size {
                        let elems = if elems.is_empty() { None } else { Some(elems) };
                        Expr::Array(size.parse().unwrap(), elems, typ, get_span(e, file_id))
                    } else {
                        Expr::Array(elems.len(), Some(elems), typ, get_span(e, file_id))
                    }
                });

            let pattern = recursive(|pat| {
                let var = name(input).map_with(move |n, e| Pattern::Var(n, get_span(e, file_id)));
                let tuple_body = choice((
                    just(TokenKind::DoubleDot).to((Vec::new(), true)),
                    pat.clone()
                        .then(
                            just(TokenKind::Comma)
                                .ignore_then(pat.clone())
                                .repeated()
                                .collect::<Vec<_>>(),
                        )
                        .then(
                            just(TokenKind::Comma)
                                .ignore_then(just(TokenKind::DoubleDot))
                                .or_not(),
                        )
                        .map(|((first, mut rest), dotdot)| {
                            rest.insert(0, first);
                            (rest, dotdot.is_some())
                        }),
                ));
                let tuple = tuple_body
                    .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen))
                    .map_with(move |(elems, rest), e| {
                        let span = get_span(e, file_id);
                        if elems.len() == 1 && !rest {
                            elems.into_iter().next().unwrap()
                        } else {
                            Pattern::Tuple(elems, rest, span)
                        }
                    });
                let struct_args = choice((
                    just(TokenKind::DoubleDot).to((Vec::new(), true)),
                    pat.clone()
                        .then(
                            just(TokenKind::Comma)
                                .ignore_then(pat.clone())
                                .repeated()
                                .collect::<Vec<_>>(),
                        )
                        .then(
                            just(TokenKind::Comma)
                                .ignore_then(just(TokenKind::DoubleDot))
                                .or_not(),
                        )
                        .map(|((first, mut rest), dotdot)| {
                            rest.insert(0, first);
                            (rest, dotdot.is_some())
                        }),
                ))
                .or_not()
                .map(|o| o.unwrap_or((Vec::new(), false)))
                .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen));
                let strukt = upper_name(input).then(struct_args.clone()).map_with(
                    move |(name, (elems, rest)), e| {
                        Pattern::Struct(name, elems, rest, get_span(e, file_id))
                    },
                );
                let path_elem_pat = name(input).or(upper_name(input));
                let qualified_enum = path_elem_pat
                    .then_ignore(just(TokenKind::DoubleColon))
                    .repeated()
                    .at_least(1)
                    .collect::<Vec<_>>()
                    .then(upper_name(input))
                    .then(
                        struct_args
                            .clone()
                            .or_not()
                            .map(|o| o.unwrap_or((Vec::new(), false))),
                    )
                    .map_with(move |((mut prefix, variant), (elems, rest)), e| {
                        let span = get_span(e, file_id);
                        let enum_name = prefix.pop().unwrap();
                        let mut path = prefix;
                        path.push(enum_name);
                        Pattern::Enum(Path::new(path, span), variant, elems, rest, span)
                    });
                choice((qualified_enum, strukt, tuple, var))
            });
            let let_stmt = just(TokenKind::Let)
                .ignore_then(pattern.clone())
                .then(just(TokenKind::Colon).ignore_then(typ.clone()).or_not())
                .then_ignore(just(TokenKind::Equals))
                .then(expr.clone())
                .map(|((var, annot), val)| Stmt::Let(var, annot, val));
            let set_stmt = just(TokenKind::Set)
                .ignore_then(expr.clone())
                .then_ignore(just(TokenKind::Equals))
                .then(expr.clone())
                .map(|(lval, val)| Stmt::Set(lval, val));
            let expr_stmt = expr.clone().map(Stmt::Expr);
            let stmt = let_stmt.or(set_stmt).or(expr_stmt);
            let block = just(TokenKind::LeftBrace)
                .ignore_then(
                    stmt.clone()
                        .then_ignore(just(TokenKind::Semicolon))
                        .repeated()
                        .collect::<Vec<_>>(),
                )
                .then(stmt.or_not())
                .then_ignore(just(TokenKind::RightBrace))
                .map_with(move |(mut stmts, last_stmt), e| {
                    let span = get_span(e, file_id);
                    if let Some(stmt) = last_stmt {
                        if let Stmt::Expr(expr) = stmt {
                            Expr::Block(stmts, Some(Box::new(expr)), span)
                        } else {
                            stmts.push(stmt);
                            Expr::Block(stmts, None, span)
                        }
                    } else {
                        Expr::Block(stmts, None, span)
                    }
                });
            let _if = just(TokenKind::If)
                .ignore_then(expr.clone())
                .then(
                    just(TokenKind::Then)
                        .ignore_then(expr.clone())
                        .then(just(TokenKind::Else).ignore_then(expr.clone()).or_not())
                        .or(block
                            .clone()
                            .then(just(TokenKind::Else).ignore_then(expr.clone()).or_not())),
                )
                .map_with(move |(cond, (if_true, if_false)), e| {
                    let span = get_span(e, file_id);
                    let if_false = if_false.unwrap_or(Expr::Block(Vec::new(), None, span));
                    Expr::Op(Op::If, vec![cond, if_true, if_false], None, span)
                });
            let _while = just(TokenKind::While)
                .ignore_then(expr.clone())
                .then(block.clone())
                .map_with(move |(cond, body), e| {
                    Expr::Op(Op::While, vec![cond, body], None, get_span(e, file_id))
                });
            let match_arm = pattern
                .clone()
                .then_ignore(just(TokenKind::FatArrow))
                .then(expr.clone());
            let match_arms = match_arm
                .then_ignore(just(TokenKind::Comma).or_not())
                .repeated()
                .collect::<Vec<_>>()
                .delimited_by(just(TokenKind::LeftBrace), just(TokenKind::RightBrace));
            let _match = just(TokenKind::Match)
                .ignore_then(expr.clone())
                .then(match_arms)
                .map_with(move |(scrut, arms), e| {
                    Expr::Match(Box::new(scrut), arms, None, get_span(e, file_id))
                });
            let parens = expr
                .clone()
                .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen));
            let tuple_lit = expr
                .clone()
                .then(
                    just(TokenKind::Comma)
                        .ignore_then(expr.clone())
                        .repeated()
                        .at_least(1)
                        .collect::<Vec<_>>(),
                )
                .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen))
                .map_with(move |(first, mut rest), e| {
                    rest.insert(0, first);
                    Expr::Tuple(rest, None, get_span(e, file_id))
                });
            let _yield = just(TokenKind::Yield)
                .map_with(move |_, e| Expr::Op(Op::Yield, vec![], None, get_span(e, file_id)));
            let base = literal
                .or(enum_ctor)
                .or(unqualified_constructor)
                .or(pathed_callable)
                .or(block)
                .or(_if)
                .or(_while)
                .or(_match)
                .or(_yield)
                .or(array_literal)
                .or(tuple_lit)
                .or(parens);

            let call_args = list(expr.clone(), file_id)
                .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen));
            let index = expr
                .clone()
                .delimited_by(just(TokenKind::LeftSquare), just(TokenKind::RightSquare));
            let atom_start = choice((
                just(TokenKind::True),
                just(TokenKind::False),
                just(TokenKind::Yield),
                just(TokenKind::Name),
                just(TokenKind::UpperName),
                just(TokenKind::Return),
                just(TokenKind::LeftParen),
                just(TokenKind::LeftBrace),
                just(TokenKind::If),
                just(TokenKind::Match),
                just(TokenKind::While),
                just(TokenKind::LeftSquare),
                just(TokenKind::Number),
            ));
            let deref_op =
                just(TokenKind::Star).and_is(just(TokenKind::Star).then(atom_start.clone().not()));
            let ref_op = just(TokenKind::Ampersand)
                .and_is(just(TokenKind::Ampersand).then(atom_start.clone().not()));
            let bit_and_op = just(TokenKind::Ampersand)
                .and_is(just(TokenKind::Ampersand).then(atom_start.clone()));
            base.pratt((
                prefix(101, just(TokenKind::Open), move |_, inner, e| {
                    Expr::Op(Op::Open(None), vec![inner], None, get_span(e, file_id))
                }),
                prefix(5, just(TokenKind::Return), move |_, inner, e| {
                    Expr::Op(Op::Return, vec![inner], None, get_span(e, file_id))
                }),
                prefix(
                    94,
                    choice((
                        just(TokenKind::Bang),
                        just(TokenKind::BitNot),
                        just(TokenKind::Dash),
                    )),
                    move |op, inner, e| {
                        let op = match op {
                            TokenKind::Bang => Op::Logic(Logic::Not),
                            TokenKind::BitNot => Op::Arith(Arith::BitNot),
                            TokenKind::Dash => Op::Arith(Arith::Neg),
                            _ => unreachable!(),
                        };
                        Expr::Op(op, vec![inner], None, get_span(e, file_id))
                    },
                ),
                postfix(
                    100,
                    just(TokenKind::Dot).ignore_then(name(input).or(num(input))),
                    move |lhs, name, e| {
                        Expr::Field(Box::new(lhs), name, None, get_span(e, file_id))
                    },
                ),
                postfix(99, call_args.clone(), move |lhs, args, e| {
                    Expr::Call(Box::new(lhs), args, None, get_span(e, file_id))
                }),
                postfix(98, just(TokenKind::Bang), move |lhs, _, e| {
                    Expr::Op(Op::Await, vec![lhs], None, get_span(e, file_id))
                }),
                postfix(97, deref_op, move |lhs, _, e| {
                    Expr::Op(Op::Deref, vec![lhs], None, get_span(e, file_id))
                }),
                postfix(96, ref_op, move |lhs, _, e| {
                    Expr::Op(Op::Ref, vec![lhs], None, get_span(e, file_id))
                }),
                postfix(95, index, move |lhs, index, e| {
                    Expr::Op(Op::SliceIndex, vec![lhs, index], None, get_span(e, file_id))
                }),
                infix(
                    left(94),
                    choice((
                        just(TokenKind::Star)
                            .and_is(just(TokenKind::Star).then(atom_start.clone())),
                        just(TokenKind::Slash),
                        just(TokenKind::Percent),
                    )),
                    move |lhs, op, rhs, e| {
                        let arith = match op {
                            TokenKind::Star => Arith::Mul,
                            TokenKind::Slash => Arith::Div,
                            TokenKind::Percent => Arith::Urem,
                            _ => unreachable!(),
                        };
                        Expr::Op(Op::Arith(arith), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(left(93), just(TokenKind::Plus), move |lhs, _, rhs, e| {
                    Expr::Op(
                        Op::Arith(Arith::Add),
                        vec![lhs, rhs],
                        None,
                        get_span(e, file_id),
                    )
                }),
                infix(left(93), just(TokenKind::Dash), move |lhs, _, rhs, e| {
                    Expr::Op(
                        Op::Arith(Arith::Sub),
                        vec![lhs, rhs],
                        None,
                        get_span(e, file_id),
                    )
                }),
                infix(
                    left(92),
                    just(TokenKind::ShiftLeft),
                    move |lhs, _, rhs, e| {
                        Expr::Op(
                            Op::Arith(Arith::ShiftLeft),
                            vec![lhs, rhs],
                            None,
                            get_span(e, file_id),
                        )
                    },
                ),
                infix(
                    left(92),
                    just(TokenKind::ShiftRight),
                    move |lhs, _, rhs, e| {
                        Expr::Op(
                            Op::Arith(Arith::ShiftRight),
                            vec![lhs, rhs],
                            None,
                            get_span(e, file_id),
                        )
                    },
                ),
                infix(
                    left(91),
                    just(TokenKind::GreaterThan),
                    move |lhs, _, rhs, e| {
                        Expr::Op(Op::Cmp(Cmp::Gt), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(
                    left(91),
                    just(TokenKind::GreaterEqual),
                    move |lhs, _, rhs, e| {
                        Expr::Op(Op::Cmp(Cmp::Ge), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(
                    left(91),
                    just(TokenKind::LessThan),
                    move |lhs, _, rhs, e| {
                        Expr::Op(Op::Cmp(Cmp::Lt), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(
                    left(91),
                    just(TokenKind::LessEqual),
                    move |lhs, _, rhs, e| {
                        Expr::Op(Op::Cmp(Cmp::Le), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(
                    left(90),
                    just(TokenKind::DoubleEquals),
                    move |lhs, _, rhs, e| {
                        Expr::Op(Op::Cmp(Cmp::Eq), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(
                    left(90),
                    just(TokenKind::NotEquals),
                    move |lhs, _, rhs, e| {
                        Expr::Op(Op::Cmp(Cmp::Ne), vec![lhs, rhs], None, get_span(e, file_id))
                    },
                ),
                infix(left(85), bit_and_op, move |lhs, _, rhs, e| {
                    Expr::Op(
                        Op::Arith(Arith::BitAnd),
                        vec![lhs, rhs],
                        None,
                        get_span(e, file_id),
                    )
                }),
                infix(left(80), just(TokenKind::BitXor), move |lhs, _, rhs, e| {
                    Expr::Op(
                        Op::Arith(Arith::BitXor),
                        vec![lhs, rhs],
                        None,
                        get_span(e, file_id),
                    )
                }),
                infix(left(75), just(TokenKind::BitOr), move |lhs, _, rhs, e| {
                    Expr::Op(
                        Op::Arith(Arith::BitOr),
                        vec![lhs, rhs],
                        None,
                        get_span(e, file_id),
                    )
                }),
                infix(
                    left(70),
                    just(TokenKind::LogicAnd),
                    move |lhs, _, rhs, e| {
                        Expr::Op(
                            Op::Logic(Logic::And),
                            vec![lhs, rhs],
                            None,
                            get_span(e, file_id),
                        )
                    },
                ),
                infix(left(65), just(TokenKind::LogicOr), move |lhs, _, rhs, e| {
                    Expr::Op(
                        Op::Logic(Logic::Or),
                        vec![lhs, rhs],
                        None,
                        get_span(e, file_id),
                    )
                }),
            ))
        })
    };

    let generics = list(name(input), file_id)
        .delimited_by(just(TokenKind::LeftSquare), just(TokenKind::RightSquare))
        .or_not()
        .map(std::option::Option::unwrap_or_default);
    let field = name(input)
        .then_ignore(just(TokenKind::Colon))
        .then(typ.clone());
    let arg = name(input)
        .then_ignore(just(TokenKind::Colon))
        .then(typ.clone());
    let is_pub = just(TokenKind::Pub).or_not().map(|o| o.is_some());
    let is_builtin = just(TokenKind::Builtin).or_not().map(|o| o.is_some());
    let func = is_pub
        .clone()
        .then(is_builtin)
        .then(
            just(TokenKind::Func)
                .to(false)
                .or(just(TokenKind::Cor).to(true)),
        )
        .then(name(input))
        .then(generics.clone())
        .then(
            list(arg, file_id)
                .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen)),
        )
        .then_ignore(just(TokenKind::Colon))
        .then(typ.clone())
        .then(just(TokenKind::Equals).ignore_then(expr).or_not())
        .map(
            |(((((((is_pub, is_builtin), is_cor), name), generics), args), result), body)| Func {
                name,
                generics,
                args,
                result,
                body,
                is_cor,
                is_pub,
                is_builtin,
            },
        );
    let strukt = is_pub
        .clone()
        .then_ignore(just(TokenKind::Struct))
        .then(upper_name(input))
        .then(generics.clone())
        .then_ignore(just(TokenKind::LeftBrace))
        .then(field.repeated().collect::<Vec<_>>())
        .then_ignore(just(TokenKind::RightBrace))
        .map_with(move |(((is_pub, name), generics), fields), e| Struct {
            name,
            generics,
            fields: fields.into_iter().collect(),
            span: get_span(e, file_id),
            is_pub,
        });
    let variant_payload = list(typ.clone(), file_id)
        .delimited_by(just(TokenKind::LeftParen), just(TokenKind::RightParen))
        .or_not()
        .map(std::option::Option::unwrap_or_default);
    let variant = upper_name(input)
        .then(variant_payload)
        .map_with(move |(name, payload), e| EnumVariant {
            name,
            payload,
            span: get_span(e, file_id),
        });
    let enum_decl = is_pub
        .then_ignore(just(TokenKind::Enum))
        .then(upper_name(input))
        .then(generics)
        .then_ignore(just(TokenKind::LeftBrace))
        .then(
            variant
                .then_ignore(just(TokenKind::Comma).or_not())
                .repeated()
                .collect::<Vec<_>>(),
        )
        .then_ignore(just(TokenKind::RightBrace))
        .map_with(move |(((is_pub, name), generics), variants), e| Enum {
            name,
            generics,
            variants,
            span: get_span(e, file_id),
            is_pub,
        });
    let path_elem = name(input).or(upper_name(input));
    let use_path = path_elem
        .clone()
        .then(
            just(TokenKind::DoubleColon)
                .ignore_then(path_elem.clone())
                .repeated()
                .collect::<Vec<_>>(),
        )
        .map_with(move |(first, mut rest), e| {
            rest.insert(0, first);
            Path::new(rest, get_span(e, file_id))
        });
    let use_decl = just(TokenKind::Use)
        .ignore_then(use_path)
        .then_ignore(just(TokenKind::Semicolon).or_not());
    use_decl
        .repeated()
        .collect::<Vec<_>>()
        .then(strukt.repeated().collect::<Vec<_>>())
        .then(enum_decl.repeated().collect::<Vec<_>>())
        .then(func.repeated().collect::<Vec<_>>())
        .map(|(((uses, structs), enums), funcs)| Module {
            structs: structs.into_iter().map(|s| (s.name.clone(), s)).collect(),
            enums: enums.into_iter().map(|e| (e.name.clone(), e)).collect(),
            funcs: funcs.into_iter().map(|f| (f.name.clone(), f)).collect(),
            uses,
        })
}

fn name<'a, I: Input<'a, Token = TokenKind, Span = SimpleSpan>>(
    input: &'a str,
) -> impl Parser<'a, I, String, Ctx<'a>> + Clone {
    just(TokenKind::Name).map_with(|_, e| {
        let span: SimpleSpan = e.span();
        input[span.into_range()].to_string()
    })
}

fn upper_name<'a, I: Input<'a, Token = TokenKind, Span = SimpleSpan>>(
    input: &'a str,
) -> impl Parser<'a, I, String, Ctx<'a>> + Clone {
    just(TokenKind::UpperName).map_with(|_, e| {
        let span: SimpleSpan = e.span();
        input[span.into_range()].to_string()
    })
}

fn num<'a, I: Input<'a, Token = TokenKind, Span = SimpleSpan>>(
    input: &'a str,
) -> impl Parser<'a, I, String, Ctx<'a>> + Clone {
    just(TokenKind::Number).map_with(|_, e| {
        let span: SimpleSpan = e.span();
        input[span.into_range()].to_string()
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn test_parse(text: &str) {
        let tokens = scan_program(text).unwrap();
        let file_id = 0;
        let _ = parse_program(text, &tokens, file_id).unwrap();
    }

    #[test]
    fn empty_generic_struct() {
        let source = r#"
            struct Cat[t] {
            
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn struct_with_field() {
        let source = r#"
            struct Cat[t] {
                inner: t
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn weird_types() {
        let source = r#"
            struct Zoo[x, y] {
                zookeeper: x
                lion: Ptr[Cat[y]]
                escaped_animals: Int
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn struct_with_func() {
        let source = "func main(): Int = 3";
        test_parse(source);
    }

    #[test]
    fn feed_cats() {
        let source = r#"
            struct Cat[t] {
                inner: t
            }

            func main(c: Cat[t]): Unit = cats::feed(c, 3)
        "#;
        test_parse(source);
    }

    #[test]
    fn cors() {
        let source = r#"
            cor foo(y: Int): Int = {
                yield;
                let x = y;
                yield;
                x
            }

            cor bar(x: Int): Int = {
                yield;
                let q = foo(int::add(x, 1))!;
                q
            }

            func poll_twice(sm: Ptr[Main_bar], result: Ptr[Int]): Unit = {
                bar::poll(sm, result);
                bar::poll(sm, result);
            }

            func main(): Int = {
                let sm = bar(3);
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn blocks_loops_ifs() {
        let source = r#"
            func main(): Int = {
                let total = 0;
                let i = 0;
                while int::less_than(i, 10) {
                    if int::less_than(i, 5) {
                        set total = int::add(total, i);
                    } else {};
                    set i = int::add(i, 1);
                };
                total
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn getters_ref() {
        let source = r#"
            struct Pair[x, y] {
                a: x
                b: y
            }
            func first(p: Pair[x, y]): x = p.a

            func f(p: Pair[Int, Int]): Int = {
                let x = p.a;
                ptr::store(x&, 7);
                x
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn constructor() {
        let source = r#"
            struct Box[t] {
                inner: t
            }

            func main(): Unit = {
                let x = Box(3);
                let y = box::Box(3);
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn not() {
        // prefix `!` is boolean not; postfix `!` is await — both use Bang
        let source = r#"
            func main(): Int = {
                let a = 1;
                let b = 0;
                let not_a = !int::equals(a, 0);
                let not_b = !b;
                let combined = !int::equals(a, b) ^ True;
                let postfix_still_awaits = foo()!;
                not_a + not_b + combined
            }

            cor foo(): Int = 0
        "#;
        test_parse(source);
    }

    #[test]
    fn any_open() {
        let source = r#"
            struct Task[t] {
                state: t*
                op: func(t): Unit
            }

            func run_task(task: any[t] Task[t]): Unit = {
                let inner = open task;
                (inner.op)(inner.state*)
            }
        "#;
        test_parse(source);
    }

    #[test]
    fn use_decl() {
        let source = r#"
            use std::slice::Slice;
            use foo::bar;
            func main(): I32 = 0
        "#;
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        assert_eq!(module.uses.len(), 2);
        assert_eq!(module.uses[0].path, vec!["std", "slice", "Slice"]);
        assert_eq!(module.uses[1].path, vec!["foo", "bar"]);
    }

    #[test]
    fn pub_items() {
        let source = r#"
            pub struct Box[t] {
                inner: t
            }
            pub func make(x: I32): I32 = x
            pub cor gen(): I32 = 0
        "#;
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        assert!(module.structs["Box"].is_pub);
        assert!(module.funcs["make"].is_pub);
        assert!(module.funcs["gen"].is_pub);
        assert!(!module.funcs["gen"].is_builtin);
    }

    #[test]
    fn builtin_func() {
        let source = r#"
            builtin func transmute[t, u](x: t): u
            pub builtin func witness_of[t](x: t): Witness
            func main(): I32 = 0
        "#;
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        assert!(module.funcs["transmute"].is_builtin);
        assert!(module.funcs["transmute"].body.is_none());
        assert!(module.funcs["witness_of"].is_builtin);
        assert!(module.funcs["witness_of"].is_pub);
    }

    #[test]
    fn tuple_type() {
        let source = "func f(p: (I32, Bool)): I32 = 0";
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        let (_, typ) = &module.funcs["f"].args[0];
        assert!(matches!(typ.kind, crate::ast::TypeKind::Tuple));
        assert_eq!(typ.children.len(), 2);
    }

    #[test]
    fn tuple_value() {
        let source = "func main(): I32 = { let p = (1, True); 0 }";
        test_parse(source);
    }

    #[test]
    fn nested_tuple() {
        let source = "func f(p: (I32, (Bool, I32))): I32 = 0";
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        let (_, typ) = &module.funcs["f"].args[0];
        assert!(matches!(typ.kind, crate::ast::TypeKind::Tuple));
        assert!(matches!(typ.children[1].kind, crate::ast::TypeKind::Tuple));
    }

    #[test]
    fn enum_decl() {
        let source = "enum Opt[t] { None, Some(t) } func main(): I32 = 0";
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        let en = &module.enums["Opt"];
        assert_eq!(en.variants.len(), 2);
        assert!(en.variants[0].payload.is_empty());
        assert_eq!(en.variants[1].payload.len(), 1);
    }

    #[test]
    fn enum_multi_payload() {
        let source = "enum E { A, B(I32, Bool) } func main(): I32 = 0";
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        assert_eq!(module.enums["E"].variants[1].payload.len(), 2);
    }

    #[test]
    fn match_expr() {
        test_parse(
            "func main(): I32 = match x { CorResult::Returned(v) => v, CorResult::Suspended => 0 }",
        );
    }

    #[test]
    fn qualified_ctor() {
        test_parse("func main(): I32 = { let x = CorResult::Returned(3); 0 }");
    }

    #[test]
    fn bare_variant_ctors() {
        let source =
            "enum Opt[t] { None, Some(t) } func main(): I32 = { let x = None; let y = Some(3); 0 }";
        let tokens = scan_program(source).unwrap();
        let module = parse_program(source, &tokens, 0).unwrap();
        let Some(Expr::Block(stmts, _, _)) = &module.funcs["main"].body else {
            panic!("expected main body block");
        };
        let [Stmt::Let(_, _, none), Stmt::Let(_, _, some)] = &stmts[..] else {
            panic!("expected two let statements, got {stmts:?}");
        };
        assert!(
            matches!(none, Expr::Func(path, name, _, _) if path.path.is_empty() && name == "None")
        );
        let Expr::Call(func, args, _, _) = some else {
            panic!("expected Some(3) to parse as a call, got {some:?}");
        };
        assert!(
            matches!(func.as_ref(), Expr::Func(path, name, _, _) if path.path.is_empty() && name == "Some")
        );
        assert_eq!(args.len(), 1);
    }

    #[test]
    fn let_enum_pattern() {
        test_parse("func main(): I32 = { let CorResult::Returned(v) = x; v }");
    }

    #[test]
    fn tuple_field_access() {
        test_parse("func main(): I32 = { let p = (1, True); p.0 }");
    }

    #[test]
    fn paren_is_not_tuple() {
        test_parse("func main(): I32 = (1 + 2)");
        for bad in ["func main(): I32 = ()", "func main(): I32 = (1,)"] {
            let tokens = scan_program(bad).unwrap();
            assert!(parse_program(bad, &tokens, 0).has_errors());
        }
    }
}
