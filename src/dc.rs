//! dc — desk calculator: stack machine over `Dec`.
//!
//! Commands: decimal numbers (`.` fraction, `_` negative prefix),
//! `+ - * / % ^ v`, stack ops `d r c z f`, print `p P n`, quit `q`.
//! dc semantics differ from bc: `+ -` keep max scale, `*` keeps
//! max(sa,sb) (truncated), `/` is integer division, `%` uses the
//! integer quotient, `^` uses bc-style scale rules, `v` is sqrt.

use crate::bc::{fmt_base, parse_in_base};
use crate::Dec;

#[derive(Debug)]
pub enum DcError {
    Parse(String),
    Stack(String),
}
impl std::fmt::Display for DcError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            DcError::Parse(m) | DcError::Stack(m) => write!(f, "{m}"),
        }
    }
}
impl std::error::Error for DcError {}

/// dc-style rendering: ".75" not "0.75", scale digits preserved.
pub fn dc_fmt(d: &Dec) -> String {
    let s = d.to_bc_string();
    // to_bc_string gives "0.75"; dc wants ".75"
    if let Some(rest) = s.strip_prefix("0.") {
        return format!(".{rest}");
    }
    if let Some(rest) = s.strip_prefix("-0.") {
        return format!("-.{rest}");
    }
    s
}

pub struct Dc {
    pub stack: Vec<Dec>,
    /// Raw output buffer; `p`/`f` append "\n", `P`/`n` do not.
    pub out: String,
    pub quit: bool,
    /// `k` — fractional precision for `/`, `%`, `v` (default 0).
    scale: u32,
    /// `i` — input radix (2..=16).
    ibase: u32,
    /// `o` — output radix (2..=36).
    obase: u32,
}

impl Default for Dc {
    fn default() -> Self {
        Self::new()
    }
}

impl Dc {
    pub fn new() -> Self {
        Dc {
            stack: Vec::new(),
            out: String::new(),
            quit: false,
            scale: 0,
            ibase: 10,
            obase: 10,
        }
    }

    fn pop(&mut self) -> Result<Dec, DcError> {
        self.stack
            .pop()
            .ok_or_else(|| DcError::Stack("stack empty".into()))
    }
    fn pop2(&mut self) -> Result<(Dec, Dec), DcError> {
        let b = self.pop()?;
        let a = self.pop()?;
        Ok((a, b))
    }

    fn fmt(&self, d: &Dec) -> String {
        if self.obase == 10 {
            dc_fmt(d)
        } else {
            fmt_base(d, self.obase)
        }
    }

    pub fn exec(&mut self, src: &str) -> Result<(), DcError> {
        let b = src.as_bytes();
        let mut i = 0;
        let mut num = String::new();
        macro_rules! flush_num {
            () => {
                if !num.is_empty() {
                    // numbers keep their literal scale; parse_in_base's
                    // scale arg only guards the fraction division
                    let frac_len = num.split('.').nth(1).map_or(0, |f| f.len()) as u32;
                    let d = parse_in_base(&num, self.ibase, frac_len).map_err(DcError::Parse)?;
                    self.stack.push(d);
                    num.clear();
                }
            };
        }
        while i < b.len() {
            let c = b[i] as char;
            match c {
                '0'..='9' | '.' | 'A'..='F' => {
                    num.push(c);
                    i += 1;
                }
                '_' => {
                    // negative prefix for the following number
                    flush_num!();
                    num.push('-');
                    i += 1;
                }
                '+' | '-' | '*' | '/' | '%' | '^' | 'v' => {
                    flush_num!();
                    match c {
                        '+' => {
                            let (a, b) = self.pop2()?;
                            self.stack.push(a.add(&b));
                        }
                        '-' => {
                            let (a, b) = self.pop2()?;
                            self.stack.push(a.sub(&b));
                        }
                        '*' => {
                            let (a, b) = self.pop2()?;
                            // dc mul: result scale = max(sa,sb), truncated
                            let m = a.mul(&b);
                            let keep = a.scale().max(b.scale());
                            self.stack.push(m.rescale(keep));
                        }
                        '/' => {
                            let (a, b) = self.pop2()?;
                            // dc division at scale k (default 0 = integer)
                            let q = a.div(&b, self.scale).map_err(DcError::Stack)?;
                            self.stack.push(q.rescale(self.scale));
                        }
                        '%' => {
                            let (a, b) = self.pop2()?;
                            let q = a.div(&b, self.scale).map_err(DcError::Stack)?;
                            self.stack.push(a.sub(&q.mul(&b)));
                        }
                        '^' => {
                            let (a, b) = self.pop2()?;
                            if b.scale() != 0 {
                                eprintln!("dc: warning: non-integer exponent");
                            }
                            let p = a.pow(&b, 0).map_err(DcError::Stack)?;
                            self.stack.push(p);
                        }
                        'v' => {
                            let a = self.pop()?;
                            let r = a.sqrt(self.scale).map_err(DcError::Stack)?;
                            self.stack.push(r.rescale(self.scale));
                        }
                        _ => unreachable!(),
                    }
                    i += 1;
                }
                'k' => {
                    flush_num!();
                    let v = self.pop()?;
                    let t = v.rescale(0);
                    let s = t.to_bc_string();
                    self.scale = s.parse::<u32>().unwrap_or(0).min(100);
                    i += 1;
                }
                'i' | 'I' => {
                    flush_num!();
                    let v = self.pop()?;
                    let t = v.rescale(0);
                    let s = t.to_bc_string();
                    self.ibase = s.parse::<u32>().unwrap_or(10).clamp(2, 16);
                    i += 1;
                }
                'o' | 'O' => {
                    flush_num!();
                    let v = self.pop()?;
                    let t = v.rescale(0);
                    let s = t.to_bc_string();
                    self.obase = s.parse::<u32>().unwrap_or(10).clamp(2, 36);
                    i += 1;
                }
                'a' => {
                    flush_num!();
                    self.pop()?;
                    i += 1;
                }
                'p' => {
                    flush_num!();
                    let t = self
                        .stack
                        .last()
                        .ok_or_else(|| DcError::Stack("stack empty".into()))?;
                    let s = self.fmt(t);
                    self.out.push_str(&s);
                    self.out.push('\n');
                    i += 1;
                }
                'P' => {
                    flush_num!();
                    let t = self
                        .stack
                        .last()
                        .ok_or_else(|| DcError::Stack("stack empty".into()))?;
                    let s = self.fmt(t);
                    self.out.push_str(&s);
                    i += 1;
                }
                'n' => {
                    flush_num!();
                    let t = self.pop()?;
                    let s = self.fmt(&t);
                    self.out.push_str(&s);
                    i += 1;
                }
                'f' => {
                    flush_num!();
                    for v in self.stack.iter().rev() {
                        let s = self.fmt(v);
                        self.out.push_str(&s);
                        self.out.push('\n');
                    }
                    i += 1;
                }
                'c' => {
                    flush_num!();
                    self.stack.clear();
                    i += 1;
                }
                'd' => {
                    flush_num!();
                    let t = self
                        .stack
                        .last()
                        .cloned()
                        .ok_or_else(|| DcError::Stack("stack empty".into()))?;
                    self.stack.push(t);
                    i += 1;
                }
                'r' => {
                    flush_num!();
                    let n = self.stack.len();
                    if n >= 2 {
                        self.stack.swap(n - 1, n - 2);
                    }
                    i += 1;
                }
                'z' => {
                    flush_num!();
                    self.stack.push(Dec::from_i64(self.stack.len() as i64));
                    i += 1;
                }
                'q' | 'Q' => {
                    flush_num!();
                    self.quit = true;
                    i += 1;
                }
                ' ' | '\t' | '\n' | '\r' => {
                    flush_num!();
                    i += 1;
                }
                '#' => {
                    // comment to end of line
                    while i < b.len() && b[i] != b'\n' {
                        i += 1;
                    }
                }
                '[' | ']' => {
                    // array ops unsupported — skip token
                    flush_num!();
                    i += 1;
                }
                other => {
                    flush_num!();
                    return Err(DcError::Parse(format!("unknown command '{other}'")));
                }
            }
            if self.quit {
                break;
            }
        }
        flush_num!();
        Ok(())
    }
}
