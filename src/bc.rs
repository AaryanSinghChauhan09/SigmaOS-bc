//! bc language interpreter: lexer, recursive-descent parser, tree-walking
//! VM over [`Dec`]. Supports variables, single/multi-dim arrays, user
//! functions, if/while/for, break/continue, print/printf-less `print`,
//! string statements, `length`/`scale`/`sqrt`, special vars
//! `scale`/`ibase`/`obase`, and the `-l` math functions
//! e/l/s/c/a/j. Comments `/* ... */`; statements separated by newline or
//! `;`. `quit`/`halt` end execution.

use crate::{math_atan, math_cos, math_exp, math_j, math_ln, math_sin, Dec};
use std::cmp::Ordering;
use std::collections::HashMap;
use std::fmt;

#[derive(Debug)]
pub enum BcError {
    Parse(String),
    Runtime(String),
}

impl fmt::Display for BcError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            BcError::Parse(m) | BcError::Runtime(m) => write!(f, "{m}"),
        }
    }
}
impl std::error::Error for BcError {}

// ---------------- lexer ----------------

#[derive(Debug, Clone, PartialEq)]
enum Tok {
    Num(String),
    Str(String),
    Ident(String),
    Op(&'static str),
    LParen,
    RParen,
    LBracket,
    RBracket,
    LBrace,
    RBrace,
    Comma,
    Semi,
    Newline,
    Eof,
}

fn is_name_start(c: u8) -> bool {
    c.is_ascii_lowercase() || c == b'_'
}
fn is_name_char(c: u8) -> bool {
    c.is_ascii_alphanumeric() || c == b'_'
}

fn lex(src: &str) -> Result<Vec<Tok>, BcError> {
    let b = src.as_bytes();
    let mut i = 0;
    let mut out = Vec::new();
    while i < b.len() {
        let c = b[i];
        match c {
            b' ' | b'\t' | b'\r' => i += 1,
            b'\n' => {
                out.push(Tok::Newline);
                i += 1;
            }
            b'#' => {
                // GNU bc: `#` is not a comment; treat rest of line as
                // ignored only for `#!` shebang-style first line.
                if i == 0 || out.last() == Some(&Tok::Newline) {
                    while i < b.len() && b[i] != b'\n' {
                        i += 1;
                    }
                } else {
                    return Err(BcError::Parse("unexpected '#'".into()));
                }
            }
            b'/' if i + 1 < b.len() && b[i + 1] == b'*' => {
                i += 2;
                while i + 1 < b.len() && !(b[i] == b'*' && b[i + 1] == b'/') {
                    i += 1;
                }
                if i + 1 >= b.len() {
                    return Err(BcError::Parse("unterminated comment".into()));
                }
                i += 2;
            }
            b'"' => {
                i += 1;
                let mut s = String::new();
                loop {
                    if i >= b.len() {
                        return Err(BcError::Parse("unterminated string".into()));
                    }
                    match b[i] {
                        b'"' => {
                            i += 1;
                            break;
                        }
                        b'\\' if i + 1 < b.len() => {
                            i += 1;
                            let e = b[i];
                            i += 1;
                            s.push(match e {
                                b'n' => '\n',
                                b't' => '\t',
                                b'r' => '\r',
                                b'0' => '\0',
                                b'\\' => '\\',
                                b'"' => '"',
                                other => other as char,
                            });
                        }
                        ch => {
                            s.push(ch as char);
                            i += 1;
                        }
                    }
                }
                out.push(Tok::Str(s));
            }
            b'0'..=b'9' | b'.' | b'A'..=b'F' => {
                let start = i;
                // first char is always consumed (digit, '.', or A-F)
                i += 1;
                let mut seen_dot = b[start] == b'.';
                while i < b.len() {
                    let ch = b[i];
                    if ch.is_ascii_digit() {
                        i += 1;
                    } else if ch == b'.' && !seen_dot {
                        seen_dot = true;
                        i += 1;
                    } else if ch.is_ascii_alphabetic() && i > start {
                        // possible ibase>10 digit letter (A-F); keep it
                        // attached so "FF" lexes as one number token.
                        i += 1;
                    } else {
                        break;
                    }
                }
                out.push(Tok::Num(src[start..i].to_string()));
            }
            _ if is_name_start(c) => {
                let start = i;
                while i < b.len() && is_name_char(b[i]) {
                    i += 1;
                }
                out.push(Tok::Ident(src[start..i].to_string()));
            }
            _ => {
                let two = if i + 1 < b.len() { &src[i..i + 2] } else { "" };
                let matched: Option<&'static str> = match two {
                    "++" => Some("++"),
                    "--" => Some("--"),
                    "+=" => Some("+="),
                    "-=" => Some("-="),
                    "*=" => Some("*="),
                    "/=" => Some("/="),
                    "%=" => Some("%="),
                    "^=" => Some("^="),
                    "==" => Some("=="),
                    "!=" => Some("!="),
                    "<=" => Some("<="),
                    ">=" => Some(">="),
                    "&&" => Some("&&"),
                    "||" => Some("||"),
                    _ => None,
                };
                if let Some(o) = matched {
                    out.push(Tok::Op(o));
                    i += 2;
                    continue;
                }
                let single = match c {
                    b'+' => Some("+"),
                    b'-' => Some("-"),
                    b'*' => Some("*"),
                    b'/' => Some("/"),
                    b'%' => Some("%"),
                    b'^' => Some("^"),
                    b'=' => Some("="),
                    b'!' => Some("!"),
                    b'<' => Some("<"),
                    b'>' => Some(">"),
                    b'?' => Some("?"),
                    b':' => Some(":"),
                    _ => None,
                };
                if let Some(o) = single {
                    out.push(Tok::Op(o));
                    i += 1;
                    continue;
                }
                let p = match c {
                    b'(' => Tok::LParen,
                    b')' => Tok::RParen,
                    b'[' => Tok::LBracket,
                    b']' => Tok::RBracket,
                    b'{' => Tok::LBrace,
                    b'}' => Tok::RBrace,
                    b',' => Tok::Comma,
                    b';' => Tok::Semi,
                    _ => {
                        return Err(BcError::Parse(format!(
                            "unexpected character '{}'",
                            c as char
                        )));
                    }
                };
                out.push(p);
                i += 1;
            }
        }
    }
    out.push(Tok::Eof);
    Ok(out)
}

// ---------------- AST ----------------

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Pow,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AsnOp {
    Assign,
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Pow,
}

#[derive(Debug, Clone)]
enum LValue {
    Var(String),
    Array(String, Box<Expr>),
}

#[derive(Debug, Clone)]
enum Expr {
    Num(String),
    Str,
    Var(String),
    ArrayElem(String, Box<Expr>),
    Call(String, Vec<Expr>),
    Unary(&'static str, Box<Expr>),
    Binary(Box<Expr>, BinOp, Box<Expr>),
    Assign(LValue, AsnOp, Box<Expr>),
    Ternary(Box<Expr>, Box<Expr>, Box<Expr>),
}

#[derive(Debug, Clone)]
enum Stmt {
    Expr(Expr),
    Str(String),
    Print(Vec<PrintItem>),
    If(Expr, Box<Stmt>, Option<Box<Stmt>>),
    While(Expr, Box<Stmt>),
    For(
        Option<Box<Stmt>>,
        Option<Expr>,
        Option<Box<Stmt>>,
        Box<Stmt>,
    ),
    Break,
    Continue,
    Quit,
    Return(Option<Expr>),
    Block(Vec<Stmt>),
    Define {
        name: String,
        params: Vec<String>,
        auto: Vec<String>,
        body: Vec<Stmt>,
    },
}

#[derive(Debug, Clone)]
enum PrintItem {
    Expr(Expr),
    Str(String),
}

// ---------------- parser ----------------

struct Parser {
    toks: Vec<Tok>,
    pos: usize,
}

impl Parser {
    fn peek(&self) -> &Tok {
        &self.toks[self.pos.min(self.toks.len() - 1)]
    }
    fn next(&mut self) -> Tok {
        let t = self.toks[self.pos.min(self.toks.len() - 1)].clone();
        if self.pos < self.toks.len() {
            self.pos += 1;
        }
        t
    }
    fn skip_nl(&mut self) {
        while matches!(self.peek(), Tok::Newline | Tok::Semi) {
            self.next();
        }
    }
    fn at_stmt_end(&self) -> bool {
        matches!(
            self.peek(),
            Tok::Newline | Tok::Semi | Tok::RBrace | Tok::Eof
        )
    }

    fn parse_program(&mut self) -> Result<Vec<Stmt>, BcError> {
        let mut stmts = Vec::new();
        self.skip_nl();
        while !matches!(self.peek(), Tok::Eof) {
            if let Tok::Ident(n) = self.peek().clone() {
                if n == "define" {
                    stmts.push(self.parse_define()?);
                    self.skip_nl();
                    continue;
                }
            }
            stmts.push(self.parse_stmt()?);
            self.skip_nl();
        }
        Ok(stmts)
    }

    fn parse_define(&mut self) -> Result<Stmt, BcError> {
        self.next(); // define
        let name = match self.next() {
            Tok::Ident(n) => n,
            t => return Err(BcError::Parse(format!("expected function name, got {t:?}"))),
        };
        self.expect(&Tok::LParen)?;
        let mut params = Vec::new();
        self.skip_nl();
        if !matches!(self.peek(), Tok::RParen) {
            loop {
                match self.next() {
                    Tok::Ident(n) => params.push(n),
                    t => return Err(BcError::Parse(format!("expected param name, got {t:?}"))),
                }
                self.skip_nl();
                match self.next() {
                    Tok::Comma => {
                        self.skip_nl();
                        continue;
                    }
                    Tok::RParen => break,
                    t => {
                        return Err(BcError::Parse(format!(
                            "expected ',' or ')' in params, got {t:?}"
                        )))
                    }
                }
            }
        } else {
            self.next();
        }
        self.skip_nl();
        self.expect(&Tok::LBrace)?;
        self.skip_nl();
        let mut auto = Vec::new();
        // optional `auto` declarations
        while let Tok::Ident(n) = self.peek().clone() {
            if n == "auto" {
                self.next();
                self.skip_nl();
                loop {
                    match self.next() {
                        Tok::Ident(v) => auto.push(v),
                        Tok::Newline | Tok::Semi => break,
                        t => return Err(BcError::Parse(format!("expected auto var, got {t:?}"))),
                    }
                    if matches!(self.peek(), Tok::Comma) {
                        self.next();
                    } else {
                        break;
                    }
                }
                self.skip_nl();
            } else {
                break;
            }
        }
        let mut body = Vec::new();
        while !matches!(self.peek(), Tok::RBrace | Tok::Eof) {
            body.push(self.parse_stmt()?);
            self.skip_nl();
        }
        self.expect(&Tok::RBrace)?;
        Ok(Stmt::Define {
            name,
            params,
            auto,
            body,
        })
    }

    fn expect(&mut self, t: &Tok) -> Result<(), BcError> {
        if self.peek() == t {
            self.next();
            Ok(())
        } else {
            Err(BcError::Parse(format!(
                "expected {t:?}, got {:?}",
                self.peek()
            )))
        }
    }

    /// Parse a brace-or-single body (if/while/for bodies).
    fn parse_body(&mut self) -> Result<Stmt, BcError> {
        self.skip_nl();
        if matches!(self.peek(), Tok::LBrace) {
            self.next();
            let mut stmts = Vec::new();
            self.skip_nl();
            while !matches!(self.peek(), Tok::RBrace | Tok::Eof) {
                stmts.push(self.parse_stmt()?);
                self.skip_nl();
            }
            self.expect(&Tok::RBrace)?;
            Ok(Stmt::Block(stmts))
        } else {
            Ok(self.parse_stmt()?)
        }
    }

    fn parse_stmt(&mut self) -> Result<Stmt, BcError> {
        self.skip_nl();
        match self.peek().clone() {
            Tok::LBrace => {
                self.next();
                let mut stmts = Vec::new();
                self.skip_nl();
                while !matches!(self.peek(), Tok::RBrace | Tok::Eof) {
                    stmts.push(self.parse_stmt()?);
                    self.skip_nl();
                }
                self.expect(&Tok::RBrace)?;
                Ok(Stmt::Block(stmts))
            }
            Tok::Str(s) => {
                self.next();
                Ok(Stmt::Str(s))
            }
            Tok::Ident(n) => match n.as_str() {
                "if" => {
                    self.next();
                    self.skip_nl();
                    let cond = if matches!(self.peek(), Tok::LParen) {
                        self.next();
                        self.skip_nl();
                        let e = self.parse_expr()?;
                        self.skip_nl();
                        self.expect(&Tok::RParen)?;
                        e
                    } else {
                        self.parse_expr()?
                    };
                    let then = Box::new(self.parse_body()?);
                    self.skip_nl();
                    let els = if let Tok::Ident(e) = self.peek().clone() {
                        if e == "else" {
                            self.next();
                            Some(Box::new(self.parse_body()?))
                        } else {
                            None
                        }
                    } else {
                        None
                    };
                    Ok(Stmt::If(cond, then, els))
                }
                "while" => {
                    self.next();
                    self.skip_nl();
                    let cond = if matches!(self.peek(), Tok::LParen) {
                        self.next();
                        self.skip_nl();
                        let e = self.parse_expr()?;
                        self.skip_nl();
                        self.expect(&Tok::RParen)?;
                        e
                    } else {
                        self.parse_expr()?
                    };
                    let body = Box::new(self.parse_body()?);
                    Ok(Stmt::While(cond, body))
                }
                "for" => {
                    self.next();
                    self.expect(&Tok::LParen)?;
                    self.skip_nl();
                    let init = if matches!(self.peek(), Tok::Semi) {
                        self.next();
                        None
                    } else {
                        let s = self.parse_stmt()?;
                        self.expect(&Tok::Semi)?;
                        Some(Box::new(s))
                    };
                    self.skip_nl();
                    let cond = if matches!(self.peek(), Tok::Semi) {
                        None
                    } else {
                        Some(self.parse_expr()?)
                    };
                    self.expect(&Tok::Semi)?;
                    self.skip_nl();
                    let post = if matches!(self.peek(), Tok::RParen) {
                        None
                    } else {
                        let s = self.parse_stmt()?;
                        Some(Box::new(s))
                    };
                    self.expect(&Tok::RParen)?;
                    let body = Box::new(self.parse_body()?);
                    Ok(Stmt::For(init, cond, post, body))
                }
                "break" => {
                    self.next();
                    Ok(Stmt::Break)
                }
                "continue" => {
                    self.next();
                    Ok(Stmt::Continue)
                }
                "quit" | "halt" => {
                    self.next();
                    Ok(Stmt::Quit)
                }
                "return" => {
                    self.next();
                    self.skip_nl();
                    if self.at_stmt_end() {
                        Ok(Stmt::Return(None))
                    } else {
                        Ok(Stmt::Return(Some(self.parse_expr()?)))
                    }
                }
                "print" => {
                    self.next();
                    let mut items = Vec::new();
                    loop {
                        match self.peek().clone() {
                            Tok::Str(s) => {
                                self.next();
                                items.push(PrintItem::Str(s));
                            }
                            Tok::Comma => {
                                self.next();
                                self.skip_nl();
                            }
                            Tok::Newline | Tok::Semi | Tok::RBrace | Tok::Eof => break,
                            _ => {
                                items.push(PrintItem::Expr(self.parse_expr()?));
                                // the list continues only via commas;
                                // a newline/;/} ends the statement
                                if matches!(self.peek(), Tok::Comma) {
                                    self.next();
                                    self.skip_nl();
                                } else {
                                    break;
                                }
                            }
                        }
                    }
                    Ok(Stmt::Print(items))
                }
                "warranty" => {
                    self.next();
                    Ok(Stmt::Str(
                        "SigmaOS bc — GPL-3.0-or-later. Warranty: none beyond the license terms."
                            .into(),
                    ))
                }
                "limits" => {
                    self.next();
                    Ok(Stmt::Str(
                        "SigmaOS bc limits: ibase 2-16, obase 2-36, scale 0-100, recursion depth 200.".into(),
                    ))
                }
                "stream" => {
                    self.next();
                    Ok(Stmt::Block(Vec::new()))
                }
                _ => {
                    let e = self.parse_expr()?;
                    Ok(Stmt::Expr(e))
                }
            },
            Tok::Num(_) | Tok::Op(_) | Tok::LParen => {
                let e = self.parse_expr()?;
                Ok(Stmt::Expr(e))
            }
            t => Err(BcError::Parse(format!("unexpected token {t:?}"))),
        }
    }

    fn lvalue_from(&self, e: Expr) -> Result<LValue, BcError> {
        match e {
            Expr::Var(n) => Ok(LValue::Var(n)),
            Expr::ArrayElem(n, i) => Ok(LValue::Array(n, i)),
            _ => Err(BcError::Parse("not an assignable expression".into())),
        }
    }

    fn parse_expr(&mut self) -> Result<Expr, BcError> {
        self.parse_assign()
    }

    fn parse_assign(&mut self) -> Result<Expr, BcError> {
        let lhs = self.parse_ternary()?;
        let op = match self.peek() {
            Tok::Op("=") => AsnOp::Assign,
            Tok::Op("+=") => AsnOp::Add,
            Tok::Op("-=") => AsnOp::Sub,
            Tok::Op("*=") => AsnOp::Mul,
            Tok::Op("/=") => AsnOp::Div,
            Tok::Op("%=") => AsnOp::Mod,
            Tok::Op("^=") => AsnOp::Pow,
            _ => return Ok(lhs),
        };
        self.next();
        self.skip_nl();
        let rhs = self.parse_assign()?;
        let lv = self.lvalue_from(lhs)?;
        Ok(Expr::Assign(lv, op, Box::new(rhs)))
    }

    fn parse_ternary(&mut self) -> Result<Expr, BcError> {
        let c = self.parse_or()?;
        if matches!(self.peek(), Tok::Op("?")) {
            self.next();
            self.skip_nl();
            let t = self.parse_expr()?;
            self.expect(&Tok::Op(":"))?;
            self.skip_nl();
            let f = self.parse_ternary()?;
            return Ok(Expr::Ternary(Box::new(c), Box::new(t), Box::new(f)));
        }
        Ok(c)
    }

    fn bin_level(
        &mut self,
        sub: fn(&mut Self) -> Result<Expr, BcError>,
        ops: &[(&'static str, BinOp)],
    ) -> Result<Expr, BcError> {
        let mut lhs = sub(self)?;
        loop {
            let op = match self.peek() {
                Tok::Op(o) => ops.iter().find(|(s, _)| s == o).map(|(_, b)| *b),
                _ => None,
            };
            match op {
                Some(o) => {
                    self.next();
                    let rhs = sub(self)?;
                    lhs = Expr::Binary(Box::new(lhs), o, Box::new(rhs));
                }
                None => return Ok(lhs),
            }
        }
    }

    fn parse_or(&mut self) -> Result<Expr, BcError> {
        self.bin_level(Self::parse_and, &[("||", BinOp::Or)])
    }
    fn parse_and(&mut self) -> Result<Expr, BcError> {
        self.bin_level(Self::parse_not, &[("&&", BinOp::And)])
    }
    fn parse_not(&mut self) -> Result<Expr, BcError> {
        if matches!(self.peek(), Tok::Op("!")) {
            self.next();
            let e = self.parse_not()?;
            return Ok(Expr::Unary("!", Box::new(e)));
        }
        self.parse_rel()
    }
    fn parse_rel(&mut self) -> Result<Expr, BcError> {
        self.bin_level(
            Self::parse_add,
            &[
                ("==", BinOp::Eq),
                ("!=", BinOp::Ne),
                ("<=", BinOp::Le),
                (">=", BinOp::Ge),
                ("<", BinOp::Lt),
                (">", BinOp::Gt),
            ],
        )
    }
    fn parse_add(&mut self) -> Result<Expr, BcError> {
        self.bin_level(Self::parse_mul, &[("+", BinOp::Add), ("-", BinOp::Sub)])
    }
    fn parse_mul(&mut self) -> Result<Expr, BcError> {
        self.bin_level(
            Self::parse_pow,
            &[("*", BinOp::Mul), ("/", BinOp::Div), ("%", BinOp::Mod)],
        )
    }
    fn parse_unary(&mut self) -> Result<Expr, BcError> {
        match self.peek() {
            Tok::Op("-") => {
                self.next();
                Ok(Expr::Unary("-", Box::new(self.parse_unary()?)))
            }
            Tok::Op("+") => {
                self.next();
                Ok(self.parse_unary()?)
            }
            Tok::Op("++") | Tok::Op("--") => {
                let op = if self.peek() == &Tok::Op("++") {
                    "++"
                } else {
                    "--"
                };
                self.next();
                Ok(Expr::Unary(op, Box::new(self.parse_unary()?)))
            }
            _ => self.parse_postfix(),
        }
    }
    /// ^ is right-associative; unary +/- bind tighter than ^ on the left
    /// (GNU bc: -2^2 = (-2)^2 = 4) but the exponent may itself be signed.
    fn parse_pow(&mut self) -> Result<Expr, BcError> {
        let base = self.parse_unary()?;
        if matches!(self.peek(), Tok::Op("^")) {
            self.next();
            self.skip_nl();
            let exp = self.parse_pow()?;
            return Ok(Expr::Binary(Box::new(base), BinOp::Pow, Box::new(exp)));
        }
        Ok(base)
    }
    fn parse_postfix(&mut self) -> Result<Expr, BcError> {
        let mut e = self.parse_primary()?;
        loop {
            match self.peek() {
                Tok::Op("++") | Tok::Op("--") => {
                    let op = if self.peek() == &Tok::Op("++") {
                        "post++"
                    } else {
                        "post--"
                    };
                    self.next();
                    e = Expr::Unary(op, Box::new(e));
                }
                _ => return Ok(e),
            }
        }
    }
    fn parse_primary(&mut self) -> Result<Expr, BcError> {
        match self.next() {
            Tok::Num(n) => Ok(Expr::Num(n)),
            Tok::Str(_) => Ok(Expr::Str),
            Tok::LParen => {
                self.skip_nl();
                let e = self.parse_expr()?;
                self.skip_nl();
                self.expect(&Tok::RParen)?;
                Ok(e)
            }
            Tok::Ident(n) => match self.peek() {
                Tok::LBracket => {
                    self.next();
                    self.skip_nl();
                    let idx = self.parse_expr()?;
                    self.skip_nl();
                    self.expect(&Tok::RBracket)?;
                    Ok(Expr::ArrayElem(n, Box::new(idx)))
                }
                Tok::LParen => {
                    self.next();
                    self.skip_nl();
                    let mut args = Vec::new();
                    if !matches!(self.peek(), Tok::RParen) {
                        loop {
                            args.push(self.parse_expr()?);
                            self.skip_nl();
                            match self.next() {
                                Tok::Comma => {
                                    self.skip_nl();
                                    continue;
                                }
                                Tok::RParen => break,
                                t => {
                                    return Err(BcError::Parse(format!(
                                        "expected ',' or ')' in call, got {t:?}"
                                    )))
                                }
                            }
                        }
                    } else {
                        self.next();
                    }
                    Ok(Expr::Call(n, args))
                }
                _ => Ok(Expr::Var(n)),
            },
            t => Err(BcError::Parse(format!("expected expression, got {t:?}"))),
        }
    }
}

// ---------------- VM ----------------

enum Flow {
    Normal,
    Break,
    Continue,
    Return(Dec),
    Quit,
}

/// (params, autos, body) for a user-defined bc function.
type FuncDef = (Vec<String>, Vec<String>, Vec<Stmt>);

pub struct Vm {
    pub out: Vec<String>,
    vars: HashMap<String, Dec>,
    arrays: HashMap<String, HashMap<u64, Dec>>,
    funcs: HashMap<String, FuncDef>,
    scale_var: u32,
    ibase: u32,
    obase: u32,
    math_lib: bool,
    depth: u32,
    quit: bool,
}

const MAX_DEPTH: u32 = 200;

impl Vm {
    pub fn new(math_lib: bool) -> Self {
        let mut vm = Vm {
            out: Vec::new(),
            vars: HashMap::new(),
            arrays: HashMap::new(),
            funcs: HashMap::new(),
            scale_var: 0,
            ibase: 10,
            obase: 10,
            math_lib,
            depth: 0,
            quit: false,
        };
        if math_lib {
            vm.scale_var = 20;
        }
        vm
    }

    pub fn run(&mut self, src: &str) -> Result<(), BcError> {
        let toks = lex(src)?;
        let mut p = Parser { toks, pos: 0 };
        let prog = p.parse_program()?;
        // collect function definitions first so forward refs work
        for st in &prog {
            if let Stmt::Define {
                name,
                params,
                auto,
                body,
            } = st
            {
                self.funcs
                    .insert(name.clone(), (params.clone(), auto.clone(), body.clone()));
            }
        }
        for st in &prog {
            if matches!(st, Stmt::Define { .. }) {
                continue;
            }
            match self.exec_stmt(st) {
                Ok(Flow::Quit | Flow::Return(_)) => break,
                Ok(_) => {}
                // GNU bc reports runtime errors and continues with the
                // next statement; parse errors abort the whole run.
                Err(BcError::Runtime(m)) => {
                    eprintln!("sigmaos-bc: {m}");
                }
                Err(e) => return Err(e),
            }
        }
        Ok(())
    }

    // ----- vars -----

    fn get_var(&self, name: &str) -> Dec {
        match name {
            "scale" => return Dec::from_i64(self.scale_var as i64),
            "ibase" => return Dec::from_i64(self.ibase as i64),
            "obase" => return Dec::from_i64(self.obase as i64),
            _ => {}
        }
        self.vars.get(name).cloned().unwrap_or_else(Dec::zero)
    }

    fn set_var(&mut self, name: &str, v: Dec) -> Result<(), BcError> {
        match name {
            "scale" => {
                let n = dec_to_i64(&v).map_err(BcError::Runtime)?;
                self.scale_var = n.clamp(0, 100) as u32;
                return Ok(());
            }
            "ibase" => {
                let n = dec_to_i64(&v).map_err(BcError::Runtime)?;
                self.ibase = n.clamp(2, 16) as u32;
                return Ok(());
            }
            "obase" => {
                let n = dec_to_i64(&v).map_err(BcError::Runtime)?;
                self.obase = n.clamp(2, 36) as u32;
                return Ok(());
            }
            _ => {}
        }
        if self.funcs.contains_key(name) {
            return Err(BcError::Runtime(format!("'{name}' is a function")));
        }
        self.vars.insert(name.to_string(), v);
        Ok(())
    }

    fn arr_key(&mut self, e: &Expr) -> Result<u64, BcError> {
        let v = self.eval(e)?;
        dec_to_index(&v).map_err(BcError::Runtime)
    }

    fn get_elem(&self, name: &str, idx: u64) -> Dec {
        self.arrays
            .get(name)
            .and_then(|m| m.get(&idx))
            .cloned()
            .unwrap_or_else(Dec::zero)
    }

    fn set_elem(&mut self, name: &str, idx: u64, v: Dec) {
        self.arrays
            .entry(name.to_string())
            .or_default()
            .insert(idx, v);
    }

    // ----- statements -----

    fn exec_stmt(&mut self, st: &Stmt) -> Result<Flow, BcError> {
        if self.quit {
            return Ok(Flow::Quit);
        }
        match st {
            Stmt::Expr(e) => {
                let v = self.eval(e)?;
                // bc does not echo bare assignment statements
                // (x=5, x+=2, a[i]=7 print nothing); every other
                // expression statement prints its value + newline.
                if !matches!(e, Expr::Assign(..)) {
                    self.out.push(format!("{}\n", self.fmt_num(&v)));
                }
                Ok(Flow::Normal)
            }
            Stmt::Str(s) => {
                // string statements print raw — no added newline
                self.out.push(s.clone());
                Ok(Flow::Normal)
            }
            Stmt::Print(items) => {
                let mut line = String::new();
                for it in items {
                    match it {
                        PrintItem::Str(s) => line.push_str(s),
                        PrintItem::Expr(e) => {
                            let v = self.eval(e)?;
                            line.push_str(&self.fmt_num(&v));
                        }
                    }
                }
                self.out.push(line);
                Ok(Flow::Normal)
            }
            Stmt::If(c, t, e) => {
                if truthy(&self.eval(c)?) {
                    self.exec_stmt(t)
                } else if let Some(el) = e {
                    self.exec_stmt(el)
                } else {
                    Ok(Flow::Normal)
                }
            }
            Stmt::While(c, body) => {
                let mut guard = 0u64;
                while truthy(&self.eval(c)?) {
                    guard += 1;
                    if guard > 10_000_000 {
                        return Err(BcError::Runtime("loop limit exceeded".into()));
                    }
                    match self.exec_stmt(body)? {
                        Flow::Break => break,
                        Flow::Continue | Flow::Normal => {}
                        f @ (Flow::Return(_) | Flow::Quit) => return Ok(f),
                    }
                }
                Ok(Flow::Normal)
            }
            Stmt::For(init, cond, post, body) => {
                if let Some(i) = init {
                    self.exec_for_expr(i)?;
                }
                let mut guard = 0u64;
                loop {
                    if let Some(c) = cond {
                        if !truthy(&self.eval(c)?) {
                            break;
                        }
                    }
                    guard += 1;
                    if guard > 10_000_000 {
                        return Err(BcError::Runtime("loop limit exceeded".into()));
                    }
                    match self.exec_stmt(body)? {
                        Flow::Break => break,
                        Flow::Continue | Flow::Normal => {}
                        f @ (Flow::Return(_) | Flow::Quit) => return Ok(f),
                    }
                    if let Some(p) = post {
                        self.exec_for_expr(p)?;
                    }
                }
                Ok(Flow::Normal)
            }
            Stmt::Break => Ok(Flow::Break),
            Stmt::Continue => Ok(Flow::Continue),
            Stmt::Quit => {
                self.quit = true;
                Ok(Flow::Quit)
            }
            Stmt::Return(e) => {
                let v = match e {
                    Some(x) => self.eval(x)?,
                    None => Dec::zero(),
                };
                Ok(Flow::Return(v))
            }
            Stmt::Block(ss) => self.exec_stmts(ss),
            Stmt::Define { .. } => Ok(Flow::Normal),
        }
    }

    /// Evaluate a for-init/post statement for effect only (no echo).
    fn exec_for_expr(&mut self, st: &Stmt) -> Result<(), BcError> {
        match st {
            Stmt::Expr(e) => {
                self.eval(e)?;
            }
            Stmt::Block(b) => {
                self.exec_stmts(b)?;
            }
            other => {
                self.exec_stmt(other)?;
            }
        }
        Ok(())
    }

    fn exec_stmts(&mut self, ss: &[Stmt]) -> Result<Flow, BcError> {
        let mut last = Flow::Normal;
        for s in ss {
            last = self.exec_stmt(s)?;
            match last {
                Flow::Normal => {}
                _ => return Ok(last),
            }
        }
        Ok(last)
    }

    // ----- expressions -----

    fn fmt_num(&self, v: &Dec) -> String {
        let s = if self.obase == 10 {
            v.to_bc_string()
        } else {
            fmt_base(v, self.obase)
        };
        // GNU bc omits the leading zero on fractions: ".5" not "0.5"
        if let Some(r) = s.strip_prefix("0.") {
            format!(".{r}")
        } else if let Some(r) = s.strip_prefix("-0.") {
            format!("-.{r}")
        } else {
            s
        }
    }

    fn eval(&mut self, e: &Expr) -> Result<Dec, BcError> {
        match e {
            Expr::Num(raw) => self.parse_num(raw),
            Expr::Str => Err(BcError::Runtime(
                "string literal only valid in print/string statement".into(),
            )),
            Expr::Var(n) => Ok(self.get_var(n)),
            Expr::ArrayElem(n, i) => {
                let idx = self.arr_key(i)?;
                Ok(self.get_elem(n, idx))
            }
            Expr::Call(n, args) => self.call(n, args),
            Expr::Unary(op, x) => self.eval_unary(op, x),
            Expr::Binary(l, op, r) => self.eval_binary(l, *op, r),
            Expr::Assign(lv, op, rhs) => self.eval_assign(lv, *op, rhs),
            Expr::Ternary(c, t, f) => {
                if truthy(&self.eval(c)?) {
                    self.eval(t)
                } else {
                    self.eval(f)
                }
            }
        }
    }

    fn eval_unary(&mut self, op: &str, x: &Expr) -> Result<Dec, BcError> {
        match op {
            "++" | "--" | "post++" | "post--" => {
                let delta = if op == "++" || op == "post++" {
                    Dec::one()
                } else {
                    Dec::one().neg()
                };
                let (name, idx) = match x {
                    Expr::Var(n) => (n.clone(), None),
                    Expr::ArrayElem(n, i) => (n.clone(), Some((**i).clone())),
                    _ => {
                        let v = self.eval(x)?;
                        return Ok(if op == "++" || op == "post++" {
                            v.add(&Dec::one())
                        } else {
                            v.sub(&Dec::one())
                        });
                    }
                };
                let cur = match &idx {
                    Some(i) => {
                        let k = self.arr_key(i)?;
                        self.get_elem(&name, k)
                    }
                    None => self.get_var(&name),
                };
                let new = cur.add(&delta);
                match &idx {
                    Some(i) => {
                        let k = self.arr_key(i)?;
                        self.set_elem(&name, k, new.clone());
                    }
                    None => self.set_var(&name, new.clone())?,
                }
                Ok(if op == "post++" || op == "post--" {
                    cur
                } else {
                    new
                })
            }
            "-" => Ok(self.eval(x)?.neg()),
            "+" => self.eval(x),
            "!" => {
                let v = self.eval(x)?;
                Ok(if truthy(&v) { Dec::zero() } else { Dec::one() })
            }
            _ => Err(BcError::Runtime(format!("bad unary op {op}"))),
        }
    }

    fn eval_binary(&mut self, l: &Expr, op: BinOp, r: &Expr) -> Result<Dec, BcError> {
        // short-circuit && ||
        if op == BinOp::And {
            let lv = self.eval(l)?;
            if !truthy(&lv) {
                return Ok(Dec::zero());
            }
            let rv = self.eval(r)?;
            return Ok(if truthy(&rv) { Dec::one() } else { Dec::zero() });
        }
        if op == BinOp::Or {
            let lv = self.eval(l)?;
            if truthy(&lv) {
                return Ok(Dec::one());
            }
            let rv = self.eval(r)?;
            return Ok(if truthy(&rv) { Dec::one() } else { Dec::zero() });
        }
        let a = self.eval(l)?;
        let b = self.eval(r)?;
        let ord = a.cmp(&b);
        let boolv = |t: bool| if t { Dec::one() } else { Dec::zero() };
        match op {
            BinOp::Add => Ok(a.add(&b)),
            BinOp::Sub => Ok(a.sub(&b)),
            BinOp::Mul => Ok(a.mul(&b)),
            BinOp::Div => a.div(&b, self.scale_var).map_err(BcError::Runtime),
            BinOp::Mod => self.eval_mod(&a, &b),
            BinOp::Pow => a.pow(&b, self.scale_var).map_err(BcError::Runtime),
            BinOp::Eq => Ok(boolv(ord == Ordering::Equal)),
            BinOp::Ne => Ok(boolv(ord != Ordering::Equal)),
            BinOp::Lt => Ok(boolv(ord == Ordering::Less)),
            BinOp::Le => Ok(boolv(ord != Ordering::Greater)),
            BinOp::Gt => Ok(boolv(ord == Ordering::Greater)),
            BinOp::Ge => Ok(boolv(ord != Ordering::Less)),
            BinOp::And | BinOp::Or => unreachable!(),
        }
    }

    /// bc `%`: a - (a/b)*b with the division done at
    /// scale = max(scale_var + scale(b), scale(a)).
    fn eval_mod(&self, a: &Dec, b: &Dec) -> Result<Dec, BcError> {
        if b.cmp(&Dec::zero()) == Ordering::Equal {
            return Err(BcError::Runtime("division by zero".into()));
        }
        let qs = (self.scale_var + b.scale()).max(a.scale());
        let q = a.div(b, qs).map_err(BcError::Runtime)?;
        let qb = q.mul(b);
        Ok(a.sub(&qb))
    }

    fn eval_assign(&mut self, lv: &LValue, op: AsnOp, rhs: &Expr) -> Result<Dec, BcError> {
        let rv = self.eval(rhs)?;
        match lv {
            LValue::Var(n) => {
                let name = n.clone();
                let cur = self.get_var(&name);
                let val = self.apply_asn(cur, op, rv)?;
                self.set_var(&name, val.clone())?;
                Ok(val)
            }
            LValue::Array(n, i) => {
                let name = n.clone();
                let idx = self.arr_key(i)?;
                let cur = self.get_elem(&name, idx);
                let val = self.apply_asn(cur, op, rv)?;
                self.set_elem(&name, idx, val.clone());
                Ok(val)
            }
        }
    }

    fn apply_asn(&self, cur: Dec, op: AsnOp, rv: Dec) -> Result<Dec, BcError> {
        match op {
            AsnOp::Assign => Ok(rv),
            AsnOp::Add => Ok(cur.add(&rv)),
            AsnOp::Sub => Ok(cur.sub(&rv)),
            AsnOp::Mul => Ok(cur.mul(&rv)),
            AsnOp::Div => cur.div(&rv, self.scale_var).map_err(BcError::Runtime),
            AsnOp::Mod => self.eval_mod(&cur, &rv),
            AsnOp::Pow => cur.pow(&rv, self.scale_var).map_err(BcError::Runtime),
        }
    }

    // ----- numbers -----

    /// Parse a numeric literal under the current ibase.
    fn parse_num(&self, raw: &str) -> Result<Dec, BcError> {
        parse_in_base(raw, self.ibase, self.scale_var).map_err(BcError::Runtime)
    }

    // ----- calls -----

    fn call(&mut self, name: &str, args: &[Expr]) -> Result<Dec, BcError> {
        // builtins
        match name {
            "length" => {
                if args.len() != 1 {
                    return Err(BcError::Runtime("length() takes 1 arg".into()));
                }
                let v = self.eval(&args[0])?;
                return Ok(Dec::from_i64(v.length() as i64));
            }
            "scale" => {
                if args.len() != 1 {
                    return Err(BcError::Runtime("scale() takes 1 arg".into()));
                }
                let v = self.eval(&args[0])?;
                return Ok(Dec::from_i64(v.scale() as i64));
            }
            "sqrt" => {
                if args.len() != 1 {
                    return Err(BcError::Runtime("sqrt() takes 1 arg".into()));
                }
                let v = self.eval(&args[0])?;
                return v.sqrt(self.scale_var).map_err(BcError::Runtime);
            }
            "read" => {
                return Err(BcError::Runtime(
                    "read() is not available in batch mode".into(),
                ));
            }
            _ => {}
        }
        // -l math functions
        if self.math_lib {
            match name {
                "e" | "l" | "s" | "c" | "a" | "j" => {
                    return self.call_math(name, args);
                }
                _ => {}
            }
        }
        let (params, autos, body) = self
            .funcs
            .get(name)
            .cloned()
            .ok_or_else(|| BcError::Runtime(format!("undefined function '{name}'")))?;
        if args.len() != params.len() {
            return Err(BcError::Runtime(format!(
                "{name}() expects {} args, got {}",
                params.len(),
                args.len()
            )));
        }
        if self.depth >= MAX_DEPTH {
            return Err(BcError::Runtime("recursion limit exceeded".into()));
        }
        // evaluate args before binding (bc semantics: args eval'd first)
        let vals: Vec<Dec> = args
            .iter()
            .map(|a| self.eval(a))
            .collect::<Result<_, _>>()?;
        self.depth += 1;
        let r = self.call_frame(name, &params, &autos, &body, &vals);
        self.depth -= 1;
        r
    }

    fn call_frame(
        &mut self,
        _name: &str,
        params: &[String],
        autos: &[String],
        body: &[Stmt],
        vals: &[Dec],
    ) -> Result<Dec, BcError> {
        // save/restore named params + autos + arrays used? bc autos are
        // function-local; params too. Save whole vars map for locals is
        // simplest and correct (params/autos are the only locals).
        let mut saved_vars: HashMap<String, Option<Dec>> = HashMap::new();
        for n in params.iter().chain(autos.iter()) {
            saved_vars.insert(n.clone(), self.vars.get(n).cloned());
        }
        // bind params
        for (n, v) in params.iter().zip(vals.iter()) {
            self.vars.insert(n.clone(), v.clone());
        }
        for n in autos {
            self.vars.entry(n.clone()).or_insert_with(Dec::zero);
        }
        let result = self.exec_stmts(body);
        // restore
        for (n, old) in saved_vars {
            match old {
                Some(v) => {
                    self.vars.insert(n, v);
                }
                None => {
                    self.vars.remove(&n);
                }
            }
        }
        match result? {
            Flow::Return(v) => Ok(v),
            Flow::Normal => Ok(Dec::zero()),
            Flow::Quit => Ok(Dec::zero()), // quit flag already set
            Flow::Break | Flow::Continue => Ok(Dec::zero()),
        }
    }

    fn call_math(&mut self, name: &str, args: &[Expr]) -> Result<Dec, BcError> {
        let need = if name == "j" { 2 } else { 1 };
        if args.len() != need {
            return Err(BcError::Runtime(format!("{name}() takes {need} args")));
        }
        let sv = self.scale_var;
        match name {
            "e" => {
                let x = self.eval(&args[0])?;
                Ok(math_exp(&x, sv))
            }
            "l" => {
                let x = self.eval(&args[0])?;
                math_ln(&x, sv).map_err(BcError::Runtime)
            }
            "s" => {
                let x = self.eval(&args[0])?;
                Ok(math_sin(&x, sv))
            }
            "c" => {
                let x = self.eval(&args[0])?;
                Ok(math_cos(&x, sv))
            }
            "a" => {
                let x = self.eval(&args[0])?;
                math_atan(&x, sv).map_err(BcError::Runtime)
            }
            "j" => {
                let n = self.eval(&args[0])?;
                let n_i = dec_to_i64(&n).map_err(BcError::Runtime)?;
                let x = self.eval(&args[1])?;
                Ok(math_j(n_i, &x, sv))
            }
            _ => unreachable!(),
        }
    }
}

/// Parse a numeric literal under a given ibase (2..=16) and scale.
/// Shared by the bc VM and the dc engine.
pub(crate) fn parse_in_base(raw: &str, ibase: u32, _scale_var: u32) -> Result<Dec, String> {
    let (neg, body) = match raw.strip_prefix('-') {
        Some(r) => (true, r),
        None => (false, raw.strip_prefix('+').unwrap_or(raw)),
    };
    let mut parts = body.splitn(2, '.');
    let int_part = parts.next().unwrap_or("");
    let frac_part = parts.next().unwrap_or("");
    if int_part.is_empty() && frac_part.is_empty() {
        return Err(format!("bad number '{raw}'"));
    }
    // GNU bc ibase rules: a single-digit literal is always decimal;
    // in multi-digit literals each digit is clamped to ibase-1.
    let single_digit = int_part.len() == 1 && frac_part.is_empty();
    let base = Dec::from_i64(ibase as i64);
    let mut int_val = Dec::zero();
    for &c in int_part.as_bytes() {
        let raw_d = digit_val_pub(c, ibase.clamp(10, 16))
            .ok_or_else(|| format!("bad digit in '{raw}' (ibase {ibase})"))?;
        let d = if single_digit {
            raw_d
        } else {
            raw_d.min(ibase - 1)
        };
        int_val = int_val.mul(&base).add(&Dec::from_i64(d as i64));
    }
    if frac_part.is_empty() {
        if neg {
            int_val = int_val.neg();
        }
        return Ok(int_val);
    }
    let mut num = Dec::zero();
    let mut den = Dec::one();
    for &c in frac_part.as_bytes() {
        let raw_d = digit_val_pub(c, 16).ok_or_else(|| format!("bad digit in '{raw}'"))?;
        let d = raw_d.min(ibase - 1);
        num = num.mul(&base).add(&Dec::from_i64(d as i64));
        den = den.mul(&base);
    }
    let frac = num.div(&den, frac_part.len() as u32)?;
    let mut v = int_val.add(&frac);
    if neg {
        v = v.neg();
    }
    Ok(v)
}

fn digit_val_pub(c: u8, ibase: u32) -> Option<u32> {
    let d = match c {
        b'0'..=b'9' => (c - b'0') as u32,
        b'A'..=b'F' => (c - b'A' + 10) as u32,
        b'a'..=b'f' => (c - b'a' + 10) as u32,
        _ => return None,
    };
    if d < ibase {
        Some(d)
    } else {
        None
    }
}

// ---------------- helpers ----------------

fn truthy(v: &Dec) -> bool {
    v.cmp(&Dec::zero()) != Ordering::Equal
}

pub(crate) fn dec_to_i64(d: &Dec) -> Result<i64, String> {
    // truncate toward zero
    let t = d.rescale(0);
    // convert via string (Dec has no to-i64; use to_bc_string parse)
    let s = t.to_bc_string();
    s.parse::<i64>().map_err(|_| format!("'{s}' out of range"))
}

pub(crate) fn dec_to_index(d: &Dec) -> Result<u64, String> {
    let i = dec_to_i64(d)?;
    if i < 0 {
        return Err("negative array index".into());
    }
    Ok(i as u64)
}

/// Format a Dec in an arbitrary output base (2..=36). Integer part is
/// converted exactly; the fraction is emitted with `scale` digits.
/// Bases <= 16 use 0-9A-F style digits; bases > 16 print each digit as a
/// separate zero-padded decimal group, matching GNU bc convention.
pub(crate) fn fmt_base(v: &Dec, base: u32) -> String {
    // collect integer digits (most-significant first)
    let neg = is_neg(v);
    let mag = if neg { v.neg() } else { v.clone() };
    let mut int_digits: Vec<u32> = Vec::new();
    {
        let mut n = mag.rescale(0);
        let b = Dec::from_i64(base as i64);
        loop {
            if n.cmp(&Dec::zero()) == Ordering::Equal {
                break;
            }
            let q = n.div(&b, 0).unwrap_or_else(|_| Dec::zero());
            let r = n.sub(&q.mul(&b));
            int_digits.push(dec_to_i64(&r).unwrap_or(0).clamp(0, 999) as u32);
            n = q;
            if int_digits.len() > 10_000 {
                break;
            }
        }
        if int_digits.is_empty() {
            int_digits.push(0);
        }
        int_digits.reverse();
    }
    // fraction digits: enough base-`base` digits to preserve the
    // decimal scale — ceil(scale * log(10)/log(base)) per GNU bc.
    let frac_count = if base == 10 {
        mag.scale() as usize
    } else {
        ((mag.scale() as f64) * 10f64.ln() / (base as f64).ln()).ceil() as usize
    }
    .min(400);
    let mut frac_digits: Vec<u32> = Vec::new();
    if frac_count > 0 {
        let int_part = mag.rescale(0);
        let mut f = mag.sub(&int_part);
        let b = Dec::from_i64(base as i64);
        for _ in 0..frac_count {
            f = f.mul(&b);
            let d = f.rescale(0);
            frac_digits.push(dec_to_i64(&d).unwrap_or(0).clamp(0, 999) as u32);
            f = f.sub(&d);
        }
    }
    let digit_char = |d: u32| {
        std::char::from_digit(d, 36)
            .unwrap_or('?')
            .to_ascii_uppercase()
    };
    let width = (base - 1).to_string().len();
    let int_zero = int_digits.iter().all(|&d| d == 0);
    let mut s = String::new();
    if base <= 16 {
        s.extend(int_digits.iter().map(|&d| digit_char(d)));
        if !frac_digits.is_empty() {
            s.push('.');
            s.extend(frac_digits.iter().map(|&d| digit_char(d)));
        }
    } else {
        // GNU style for base > 16: integer digits are space-separated
        // zero-padded decimal groups with a leading space; fraction
        // digits follow the '.' as groups separated by single spaces.
        if !(int_zero && !frac_digits.is_empty()) {
            for &d in &int_digits {
                s.push_str(&format!(" {:0width$}", d, width = width));
            }
        }
        if !frac_digits.is_empty() {
            s.push('.');
            for (i, &d) in frac_digits.iter().enumerate() {
                if i > 0 {
                    s.push(' ');
                }
                s.push_str(&format!("{:0width$}", d, width = width));
            }
        }
    }
    if neg {
        s.insert(0, '-');
    }
    s
}

fn is_neg(v: &Dec) -> bool {
    v.to_bc_string().starts_with('-')
}
