use core::fmt;

use logos::Logos;

#[derive(Logos, Clone, Debug, PartialEq)]
#[logos(skip r"[ \t\r\n\f]+")]
#[logos(skip(r"//[^\n]*", allow_greedy = true))]
pub enum TokenKind {
    #[token("(")]
    LeftParen,
    #[token(")")]
    RightParen,
    #[token("{")]
    LeftBrace,
    #[token("}")]
    RightBrace,
    #[token("[")]
    LeftSquare,
    #[token("]")]
    RightSquare,
    #[token("=")]
    Equals,
    #[token(",")]
    Comma,
    #[token(";")]
    Semicolon,
    #[token(":")]
    Colon,
    #[token("::")]
    DoubleColon,
    #[token("..")]
    DoubleDot,
    #[token(".")]
    Dot,
    #[regex("[_a-z][A-Za-z0-9_]*")]
    Name,
    #[regex("[A-Z][A-Za-z0-9_]*")]
    UpperName,
    #[regex("[0-9]+")]
    Number,
    #[token("func")]
    Func,
    #[token("cor")]
    Cor,
    #[token("let")]
    Let,
    #[token("set")]
    Set,
    #[token("if")]
    If,
    #[token("then")]
    Then,
    #[token("else")]
    Else,
    #[token("while")]
    While,
    #[token("struct")]
    Struct,
    #[token("enum")]
    Enum,
    #[token("match")]
    Match,
    #[token("True")]
    True,
    #[token("False")]
    False,
    #[token("!")]
    Bang,
    #[token("yield")]
    Yield,
    #[token("return")]
    Return,
    #[token("any")]
    Any,
    #[token("open")]
    Open,
    #[token("use")]
    Use,
    #[token("pub")]
    Pub,
    #[token("builtin")]
    Builtin,
    #[token("&")]
    Ampersand,
    #[token("*")]
    Star,
    #[token("+")]
    Plus,
    #[token("-")]
    Dash,
    #[token("/")]
    Slash,
    #[token("%")]
    Percent,
    #[token("<<")]
    ShiftLeft,
    #[token(">>")]
    ShiftRight,
    #[token("|")]
    BitOr,
    #[token("~")]
    BitNot,
    #[token("^")]
    BitXor,
    #[token(">")]
    GreaterThan,
    #[token(">=")]
    GreaterEqual,
    #[token("<")]
    LessThan,
    #[token("<=")]
    LessEqual,
    #[token("=>")]
    FatArrow,
    #[token("==")]
    DoubleEquals,
    #[token("!=")]
    NotEquals,
    #[token("&&")]
    LogicAnd,
    #[token("||")]
    LogicOr,
}

impl fmt::Display for TokenKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TokenKind::LeftParen => write!(f, "("),
            TokenKind::RightParen => write!(f, ")"),
            TokenKind::LeftBrace => write!(f, "{{"),
            TokenKind::RightBrace => write!(f, "}}"),
            TokenKind::LeftSquare => write!(f, "["),
            TokenKind::RightSquare => write!(f, "]"),
            TokenKind::Equals => write!(f, "="),
            TokenKind::Comma => write!(f, ","),
            TokenKind::Semicolon => write!(f, ";"),
            TokenKind::Colon => write!(f, ":"),
            TokenKind::DoubleColon => write!(f, "::"),
            TokenKind::DoubleDot => write!(f, ".."),
            TokenKind::Dot => write!(f, "."),
            TokenKind::Name => write!(f, "<name>"),
            TokenKind::UpperName => write!(f, "<TypeName>"),
            TokenKind::Number => write!(f, "<integer>"),
            TokenKind::Func => write!(f, "func"),
            TokenKind::Cor => write!(f, "cor"),
            TokenKind::Let => write!(f, "let"),
            TokenKind::Set => write!(f, "set"),
            TokenKind::If => write!(f, "if"),
            TokenKind::Then => write!(f, "then"),
            TokenKind::Else => write!(f, "else"),
            TokenKind::While => write!(f, "while"),
            TokenKind::Struct => write!(f, "struct"),
            TokenKind::Enum => write!(f, "enum"),
            TokenKind::Match => write!(f, "match"),
            TokenKind::FatArrow => write!(f, "=>"),
            TokenKind::True => write!(f, "True"),
            TokenKind::False => write!(f, "False"),
            TokenKind::Bang => write!(f, "!"),
            TokenKind::Yield => write!(f, "yield"),
            TokenKind::Return => write!(f, "return"),
            TokenKind::Any => write!(f, "any"),
            TokenKind::Open => write!(f, "open"),
            TokenKind::Use => write!(f, "use"),
            TokenKind::Pub => write!(f, "pub"),
            TokenKind::Builtin => write!(f, "builtin"),
            TokenKind::Ampersand => write!(f, "&"),
            TokenKind::Star => write!(f, "*"),
            TokenKind::Plus => write!(f, "+"),
            TokenKind::Dash => write!(f, "-"),
            TokenKind::Slash => write!(f, "/"),
            TokenKind::Percent => write!(f, "%"),
            TokenKind::ShiftLeft => write!(f, "<<"),
            TokenKind::ShiftRight => write!(f, ">>"),
            TokenKind::BitOr => write!(f, "|"),
            TokenKind::BitNot => write!(f, "~"),
            TokenKind::BitXor => write!(f, "^"),
            TokenKind::GreaterThan => write!(f, ">"),
            TokenKind::GreaterEqual => write!(f, ">="),
            TokenKind::LessThan => write!(f, "<"),
            TokenKind::LessEqual => write!(f, "<="),
            TokenKind::DoubleEquals => write!(f, "=="),
            TokenKind::NotEquals => write!(f, "!="),
            TokenKind::LogicAnd => write!(f, "&&"),
            TokenKind::LogicOr => write!(f, "||"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::scan_program;

    #[test]
    fn line_comments_are_skipped() {
        let source = "func main(): I32 = 0 // trailing\n// full line\nfunc other(): I32 = 1";
        let tokens = scan_program(source).unwrap();
        let kinds: Vec<TokenKind> = tokens.into_iter().map(|(kind, _)| kind).collect();
        let plain = scan_program("func main(): I32 = 0 func other(): I32 = 1").unwrap();
        let plain_kinds: Vec<TokenKind> = plain.into_iter().map(|(kind, _)| kind).collect();
        assert_eq!(kinds, plain_kinds);
    }

    #[test]
    fn comment_does_not_shift_spans() {
        let source = "func // comment\nmain";
        let tokens = scan_program(source).unwrap();
        assert_eq!(tokens.len(), 2);
        assert_eq!(tokens[0].0, TokenKind::Func);
        assert_eq!(tokens[1].0, TokenKind::Name);
        assert_eq!(tokens[0].1.start, 0);
        assert_eq!(tokens[1].1.start, source.find("main").unwrap());
    }
}
