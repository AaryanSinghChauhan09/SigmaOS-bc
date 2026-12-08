//! dc — desk calculator: stack machine over `Dec`.
//!
//! Commands: decimal numbers (`.` fraction, `_` negative prefix),
//! `+ - * / % ^ v`, stack ops `d r c z f`, print `p P n`, quit `q`.
//! dc semantics differ from bc: `+ -` keep max scale, `*` keeps
//! max(sa,sb) (truncated), `/` is integer division, `%` uses the
//! integer quotient, `^` uses bc-style scale rules, `v` is sqrt.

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
}

impl Dc {
    pub fn new() -> Self {
        Dc {
            stack: Vec::new(),
            out: String::new(),
            quit: false,
        }
    }

    fn pop(&mut self) -> Result<Dec, DcError> {
        self.stack.pop().ok_or_else(|| DcError::Stack("stack empty".into()))
    }
    fn pop2(&mut self) -> Result<(Dec, Dec), DcError> {
        let b = self.pop()?;
        let a = self.pop()?;
        Ok((a, b))
    }

    pub fn exec(&mut self, src: &str) -> Result<(), DcError> {
        let b = src.as_bytes();
        let mut i = 0;
        let mut num = String::new();
        let mut neg = false;
        macro_rules! flush_num {
            () => {
                if !num.is_empty() {
                    let text = if neg {
                        format!("-{num}")
                    } else {
                        num.clone()
                    };
                    self.stack.push(Dec::parse(&text).map_err(DcError::Parse)?);
                    num.clear();
                    neg = false;
                }
            };
        }
        while i < b.len() {
            let c = b[i] as char;
            match c {
                '0'..='9' | '.' => {
                    num.push(c);
                    i += 1;
                }
                'A'..='F' => {
                    num.push(c);
                    i += 1;
                }
                '_' => {
                    // negative prefix applies to following number
                    if num.is_empty() && self.stack.last().is_none() || num.is_empty() {
                        neg = true;
                    }
                    i += 1;
                }
                '+' | '-' | '*' | '/' | '%' | '^' | 'v' => {
                    flush_num!();
                    // '-' could be binary op; we treat all as ops since
                    // dc has no unary minus (uses _)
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
                            // dc division: integer result (scale 0)
                            let q = a.div(&b, 0).map_err(DcError::Stack)?;
                            self.stack.push(q.rescale(0));
                        }
                        '%' => {
                            let (a, b) = self.pop2()?;
                            let q = a.div(&b, 0).map_err(DcError::Stack)?;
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
                            let r = a.sqrt(0).map_err(DcError::Stack)?;
                            self.stack.push(r.rescale(0));
                        }
                        _ => unreachable!(),
                    }
                    i += 1;
                }
                'p' => {
                    flush_num!();
                    let t = self.stack.last().ok_or_else(|| DcError::Stack("stack empty".into()))?;
                    self.out.push_str(&dc_fmt(t));
                    self.out.push('\n');
                    i += 1;
                }
                'P' => {
                    flush_num!();
                    let t = self.stack.last().ok_or_else(|| DcError::Stack("stack empty".into()))?;
                    self.out.push_str(&dc_fmt(t));
                    i += 1;
                }
                'n' => {
                    flush_num!();
                    let t = self.pop()?;
                    self.out.push_str(&dc_fmt(&t));
                    i += 1;
                }
                'f' => {
                    flush_num!();
                    for v in self.stack.iter().rev() {
                        self.out.push_str(&dc_fmt(v));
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
                    let t = self.stack.last().cloned().ok_or_else(|| DcError::Stack("stack empty".into()))?;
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
