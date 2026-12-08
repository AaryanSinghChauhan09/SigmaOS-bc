//! bc/dc — arbitrary-precision decimal calculator.
//!
//! `Dec` is a sign + digit vector + scale (value = ±digits × 10^-scale),
//! giving exact decimal arithmetic matching classic bc semantics:
//! addition/subtraction are exact, multiplication scale = sa+sb,
//! division scale = max(scale_var, sa), power follows POSIX bc rules,
//! sqrt uses Newton iteration at scale+guard digits.

#![forbid(unsafe_code)]

pub mod bc;
pub mod dc;

use std::cmp::Ordering;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Dec {
    neg: bool,
    /// digits, most-significant first; normalized: no leading zeros,
    /// at least one digit. Value = 0.digits? No: digits represents the
    /// integer formed by all digits; value = int(digits) * 10^-scale.
    digits: Vec<u8>,
    scale: u32,
}

impl Dec {
    pub fn zero() -> Self {
        Dec {
            neg: false,
            digits: vec![0],
            scale: 0,
        }
    }
    pub fn one() -> Self {
        Dec::from_i64(1)
    }
    pub fn from_i64(v: i64) -> Self {
        let neg = v < 0;
        let mut n = v.unsigned_abs();
        let mut d = Vec::new();
        if n == 0 {
            d.push(0);
        }
        while n > 0 {
            d.push((n % 10) as u8);
            n /= 10;
        }
        d.reverse();
        Dec {
            neg,
            digits: d,
            scale: 0,
        }
    }
    pub fn is_zero(&self) -> bool {
        self.digits.iter().all(|&d| d == 0)
    }
    pub fn scale(&self) -> u32 {
        self.scale
    }
    pub fn neg(&self) -> Self {
        let mut d = self.clone();
        if !d.is_zero() {
            d.neg = !d.neg;
        }
        d
    }

    fn normalized(mut self) -> Self {
        // strip leading zeros
        let mut i = 0;
        while i + 1 < self.digits.len() && self.digits[i] == 0 {
            i += 1;
        }
        self.digits.drain(..i);
        if self.digits.iter().all(|&d| d == 0) {
            self.neg = false;
            self.scale = 0;
            self.digits = vec![0];
        }
        self
    }

    /// Parse "123", "-45.67", ".5", "1e3" is NOT bc syntax — reject 'e'.
    pub fn parse(s: &str) -> Result<Self, String> {
        let s = s.trim();
        if s.is_empty() {
            return Err("empty number".into());
        }
        let (neg, body) = match s.strip_prefix('-') {
            Some(r) => (true, r),
            None => (false, s.strip_prefix('+').unwrap_or(s)),
        };
        let mut parts = body.splitn(2, '.');
        let int_part = parts.next().unwrap_or("");
        let frac_part = parts.next().unwrap_or("");
        if int_part.is_empty() && frac_part.is_empty() {
            return Err(format!("bad number '{s}'"));
        }
        if !int_part.bytes().all(|b| b.is_ascii_digit())
            || !frac_part.bytes().all(|b| b.is_ascii_digit())
        {
            return Err(format!("bad number '{s}'"));
        }
        let mut digits: Vec<u8> = int_part
            .bytes()
            .chain(frac_part.bytes())
            .map(|b| b - b'0')
            .collect();
        if digits.is_empty() {
            digits.push(0);
        }
        Ok(Dec {
            neg,
            digits,
            scale: frac_part.len() as u32,
        }
        .normalized())
    }

    /// Render with exactly `scale` fractional digits (bc print semantics:
    /// trailing zeros in the fraction are significant).
    pub fn to_bc_string(&self) -> String {
        if self.is_zero() {
            // bc prints 0 with its scale? `0.00` prints `.00`? GNU bc
            // prints ".00" for zero with scale — we print "0.00" form only
            // when scale>0 to stay readable; match GNU: it prints ".00".
            if self.scale > 0 {
                let frac = "0".repeat(self.scale as usize);
                return format!(".{}", &frac[1..]);
            }
            return "0".into();
        }
        // total significant digits needed = scale + 1 int digit min
        let mut all: Vec<u8> = self.digits.clone();
        // pad so that int part has at least one digit
        while all.len() as u32 <= self.scale {
            all.insert(0, 0);
        }
        let int_len = all.len() - self.scale as usize;
        let int_part: String = all[..int_len].iter().map(|d| (b'0' + d) as char).collect();
        let mut int_part = int_part.trim_start_matches('0').to_string();
        if int_part.is_empty() {
            int_part.push('0');
        }
        if self.scale == 0 {
            return format!("{}{}", if self.neg { "-" } else { "" }, int_part);
        }
        let frac_part: String = all[int_len..].iter().map(|d| (b'0' + d) as char).collect();
        format!(
            "{}{}.{}",
            if self.neg { "-" } else { "" },
            int_part,
            frac_part
        )
    }

    /// Align two decimals to a common scale, returning (sign-adjusted
    /// digit vectors at that scale, common scale).
    fn align(&self, other: &Self, scale: u32) -> (Vec<u8>, Vec<u8>) {
        let pad = |d: &Dec| -> Vec<u8> {
            let mut v = d.digits.clone();
            // value = digits * 10^-d.scale; express at 10^-scale
            // multiply digits by 10^(scale - d.scale) if scale>d.scale
            if scale >= d.scale {
                v.resize(v.len() + (scale - d.scale) as usize, 0);
            } else {
                // truncate extra frac digits (shouldn't happen for add/sub
                // where scale=max(sa,sb); guard anyway)
                let drop = (d.scale - scale) as usize;
                if drop < v.len() {
                    v.truncate(v.len() - drop);
                } else {
                    v = vec![0];
                }
            }
            v
        };
        (pad(self), pad(other))
    }

    pub fn add(&self, other: &Self) -> Self {
        let scale = self.scale.max(other.scale);
        let (mut a, mut b) = self.align(other, scale);
        if self.neg == other.neg {
            // add magnitudes
            let (res, carry) = add_mag(&a, &b);
            let _ = carry;
            let mut d = Dec {
                neg: self.neg,
                digits: res,
                scale,
            };
            d = d.normalized();
            return d;
        }
        // subtract smaller magnitude from larger
        match cmp_padded(&a, &b) {
            Ordering::Equal => Dec {
                neg: false,
                digits: vec![0],
                scale,
            },
            Ordering::Greater => {
                sub_mag_inplace(&mut a, &b);
                Dec {
                    neg: self.neg,
                    digits: a,
                    scale,
                }
                .normalized()
            }
            Ordering::Less => {
                sub_mag_inplace(&mut b, &a);
                Dec {
                    neg: other.neg,
                    digits: b,
                    scale,
                }
                .normalized()
            }
        }
    }

    pub fn sub(&self, other: &Self) -> Self {
        self.add(&other.neg())
    }

    pub fn mul(&self, other: &Self) -> Self {
        if self.is_zero() || other.is_zero() {
            return Dec {
                neg: false,
                digits: vec![0],
                scale: self.scale + other.scale,
            };
        }
        // little-endian schoolbook
        let a_le: Vec<u8> = self.digits.iter().rev().cloned().collect();
        let b_le: Vec<u8> = other.digits.iter().rev().cloned().collect();
        let mut out = vec![0u32; a_le.len() + b_le.len()];
        for (i, &a) in a_le.iter().enumerate() {
            let mut carry = 0u32;
            for (j, &b) in b_le.iter().enumerate() {
                let t = out[i + j] + a as u32 * b as u32 + carry;
                out[i + j] = t % 10;
                carry = t / 10;
            }
            let mut k = i + b_le.len();
            while carry > 0 && k < out.len() {
                let t = out[k] + carry;
                out[k] = t % 10;
                carry = t / 10;
                k += 1;
            }
        }
        let mut digits: Vec<u8> = out.iter().rev().map(|&d| d as u8).collect();
        trim_leading(&mut digits);
        Dec {
            neg: self.neg != other.neg,
            digits,
            scale: self.scale + other.scale,
        }
        .normalized()
    }

    /// Divide with result scale = max(scale_var, self.scale) — bc rule.
    pub fn div(&self, other: &Self, scale_var: u32) -> Result<Self, String> {
        if other.is_zero() {
            return Err("divide by zero".into());
        }
        if self.is_zero() {
            return Ok(Dec {
                neg: false,
                digits: vec![0],
                scale: scale_var.max(self.scale),
            });
        }
        let out_scale = scale_var.max(self.scale);
        // value = (A * 10^(out_scale)) / (B * 10^(sb - sa?)) — work with
        // integers: self = A*10^-sa, other = B*10^-sb
        // quotient = A/B * 10^(sb-sa); want Q*10^-out_scale
        // => Q = A * 10^(sb - sa + out_scale) / B
        let shift = other.scale as i64 - self.scale as i64 + out_scale as i64;
        let mut num: Vec<u8> = self.digits.clone(); // MSD
        if shift >= 0 {
            num.resize(num.len() + shift as usize, 0);
        } else {
            let drop = (-shift) as usize;
            if drop >= num.len() {
                num = vec![0];
            } else {
                num.truncate(num.len() - drop);
            }
        }
        let q = div_int(&num, &other.digits);
        Ok(Dec {
            neg: self.neg != other.neg,
            digits: q,
            scale: out_scale,
        }
        .normalized())
    }

    /// Integer power with bc scale rules:
    /// scale(a^b) = min(scale(a)*|b|, max(scale_var, scale(a))) for b>=0.
    pub fn pow(&self, exp: &Self, scale_var: u32) -> Result<Self, String> {
        if exp.scale != 0 || exp.digits.len() > 18 {
            return Err("exponent must be a small integer".into());
        }
        let e: i64 = exp.digits.iter().fold(0i64, |acc, &d| acc * 10 + d as i64);
        let e = if exp.neg { -e } else { e };
        if e == 0 {
            return Ok(Dec::one());
        }
        let ae = e.unsigned_abs();
        // result scale per bc
        let target_scale = if e >= 0 {
            (self.scale as u64 * ae).min(scale_var.max(self.scale) as u64) as u32
        } else {
            scale_var.max(self.scale)
        };
        // compute a^ae exactly (scale grows) then truncate/round to target
        let mut result = Dec::one();
        let mut base = self.clone();
        let mut n = ae;
        while n > 0 {
            if n & 1 == 1 {
                result = result.mul(&base);
            }
            n >>= 1;
            if n > 0 {
                base = base.mul(&base);
            }
        }
        if e < 0 {
            result = Dec::one().div(&result, target_scale)?;
        } else {
            result = result.rescale(target_scale);
        }
        Ok(result)
    }

    /// Truncate (bc does not round) to `scale` fractional digits.
    pub fn rescale(&self, scale: u32) -> Self {
        if self.scale <= scale {
            let mut d = self.clone();
            for _ in self.scale..scale {
                d.digits.push(0);
            }
            d.scale = scale;
            return d.normalized();
        }
        let drop = (self.scale - scale) as usize;
        let mut digits = self.digits.clone();
        if drop >= digits.len() {
            digits = vec![0];
        } else {
            digits.truncate(digits.len() - drop);
        }
        Dec {
            neg: self.neg,
            digits,
            scale,
        }
        .normalized()
    }

    pub fn sqrt(&self, scale_var: u32) -> Result<Self, String> {
        if self.neg && !self.is_zero() {
            return Err("sqrt of negative".into());
        }
        if self.is_zero() {
            return Ok(Dec {
                neg: false,
                digits: vec![0],
                scale: scale_var,
            });
        }
        let work_scale = scale_var + 6; // guard digits
                                        // seed from f64 sqrt (accurate to ~1e-16), then Newton-refine
                                        // at full decimal precision.
        let xf = dec_to_f64(self);
        let seed = if xf.is_finite() && xf > 0.0 {
            xf.sqrt()
        } else {
            1.0
        };
        let mut x = dec_from_f64(seed, work_scale);
        if x.is_zero() {
            x = Dec::one().rescale(work_scale);
        }
        let two = Dec::from_i64(2);
        for _ in 0..(work_scale as usize + 20) {
            let q = self.div(&x, work_scale)?;
            let next = x.add(&q).div(&two, work_scale)?;
            if next.cmp(&x) == Ordering::Equal {
                x = next;
                break;
            }
            x = next;
        }
        Ok(x.rescale(scale_var))
    }

    #[allow(clippy::should_implement_trait)]
    pub fn cmp(&self, other: &Self) -> Ordering {
        if self.neg != other.neg {
            return if self.neg {
                Ordering::Less
            } else {
                Ordering::Greater
            };
        }
        let scale = self.scale.max(other.scale);
        let (a, b) = self.align(other, scale);
        let m = cmp_padded(&a, &b);
        if self.neg {
            m.reverse()
        } else {
            m
        }
    }

    /// Number of significant digits (bc length()): for |x| >= 1 it is
    /// the digit count ignoring leading zeros; for 0 < |x| < 1 it is
    /// the scale (all fractional digits count, incl. leading zeros);
    /// length(0) = 1.
    pub fn length(&self) -> u64 {
        if self.is_zero() {
            return 1;
        }
        let int_digits = self.digits.len() as i64 - self.scale as i64;
        if int_digits > 0 {
            (self.digits.len() - leading_zeros(&self.digits)) as u64
        } else {
            self.scale as u64
        }
    }
}

fn trim_leading(v: &mut Vec<u8>) {
    let mut i = 0;
    while i + 1 < v.len() && v[i] == 0 {
        i += 1;
    }
    v.drain(..i);
}

fn leading_zeros(d: &[u8]) -> usize {
    d.iter().take_while(|&&x| x == 0).count()
}

fn cmp_padded(a: &[u8], b: &[u8]) -> Ordering {
    // strip leading zeros for comparison
    let sa = &a[leading_zeros(a).min(a.len().saturating_sub(1))..];
    let sb = &b[leading_zeros(b).min(b.len().saturating_sub(1))..];
    if sa.len() != sb.len() {
        return sa.len().cmp(&sb.len());
    }
    for (x, y) in sa.iter().zip(sb.iter()) {
        if x != y {
            return x.cmp(y);
        }
    }
    Ordering::Equal
}

/// a + b on equal-length-or-padded MSD vectors; returns sum digits.
fn add_mag(a: &[u8], b: &[u8]) -> (Vec<u8>, u8) {
    let mut out = vec![0u8; a.len().max(b.len()) + 1];
    let mut i = out.len();
    let mut carry = 0u32;
    let mut ai = a.len();
    let mut bi = b.len();
    while i > 0 {
        i -= 1;
        let da = if ai > 0 {
            ai -= 1;
            a[ai] as u32
        } else {
            0
        };
        let db = if bi > 0 {
            bi -= 1;
            b[bi] as u32
        } else {
            0
        };
        let t = da + db + carry;
        out[i] = (t % 10) as u8;
        carry = t / 10;
    }
    (out, carry as u8)
}

/// a -= b assuming |a| >= |b|; result in a (MSD, leading zeros ok).
fn sub_mag_inplace(a: &mut [u8], b: &[u8]) {
    let mut borrow = 0i32;
    let mut ai = a.len();
    let mut bi = b.len();
    while ai > 0 {
        ai -= 1;
        let db = if bi > 0 {
            bi -= 1;
            b[bi] as i32
        } else {
            0
        };
        let mut t = a[ai] as i32 - db - borrow;
        if t < 0 {
            t += 10;
            borrow = 1;
        } else {
            borrow = 0;
        }
        a[ai] = t as u8;
    }
}

/// Multiply an MSD digit vector by a small int; result is trimmed.
fn mul_small(d: &[u8], m: u32) -> Vec<u8> {
    if m == 0 {
        return vec![0];
    }
    let mut out = vec![0u8; d.len() + 1];
    let mut i = out.len();
    let mut carry = 0u64;
    let mut di = d.len();
    while i > 0 {
        i -= 1;
        let dv = if di > 0 {
            di -= 1;
            d[di] as u64
        } else {
            0
        };
        let t = dv * m as u64 + carry;
        out[i] = (t % 10) as u8;
        carry = t / 10;
    }
    while out.len() > 1 && out[0] == 0 {
        out.remove(0);
    }
    out
}

/// a - b on MSD vectors, requires a >= b numerically. Both trimmed first.
fn sub_mag(a: &[u8], b: &[u8]) -> Vec<u8> {
    let mut out = a.to_vec();
    let mut borrow = 0i32;
    let mut ai = out.len();
    let mut bi = b.len();
    while ai > 0 {
        ai -= 1;
        let db = if bi > 0 {
            bi -= 1;
            b[bi] as i32
        } else {
            0
        };
        let mut t = out[ai] as i32 - db - borrow;
        if t < 0 {
            t += 10;
            borrow = 1;
        } else {
            borrow = 0;
        }
        out[ai] = t as u8;
    }
    trim_leading(&mut out);
    out
}

/// Compare two MSD digit vectors numerically (leading zeros tolerated).
fn cmp_int(a: &[u8], b: &[u8]) -> Ordering {
    let sa = &a[leading_zeros(a).min(a.len().saturating_sub(1))..];
    let sb = &b[leading_zeros(b).min(b.len().saturating_sub(1))..];
    if sa.len() != sb.len() {
        return sa.len().cmp(&sb.len());
    }
    for (x, y) in sa.iter().zip(sb.iter()) {
        if x != y {
            return x.cmp(y);
        }
    }
    Ordering::Equal
}

/// Integer division of MSD digit vectors: returns quotient digits.
/// Schoolbook long division — O(num.len * den.len * 4).
fn div_int(num: &[u8], den: &[u8]) -> Vec<u8> {
    let mut q: Vec<u8> = Vec::with_capacity(num.len());
    let mut r: Vec<u8> = vec![0];
    for &ch in num {
        // r = r*10 + ch  ==  push(ch) on MSD integer vector
        r.push(ch);
        trim_leading(&mut r);
        // largest x in 0..=9 with den*x <= r
        let mut lo = 0u8;
        let mut hi = 9u8;
        let mut best = 0u8;
        while lo <= hi {
            let mid = (lo + hi) / 2;
            let p = mul_small(den, mid as u32);
            if cmp_int(&p, &r) != Ordering::Greater {
                best = mid;
                lo = mid + 1;
            } else {
                if mid == 0 {
                    break;
                }
                hi = mid - 1;
            }
        }
        q.push(best);
        if best > 0 {
            let p = mul_small(den, best as u32);
            r = sub_mag(&r, &p);
        }
    }
    trim_leading(&mut q);
    if q.is_empty() {
        q.push(0);
    }
    q
}

// ---------- math library (-l): e^x, ln, sin, cos, atan, bessel j ----------
//
// All series are evaluated at `work = scale + 6` guard digits with the
// running term rescaled to `work` each step — without that, term scale
// grows as sa+sb per multiply and iteration cost explodes.

fn dec_from_f64(x: f64, scale: u32) -> Dec {
    let s = format!("{:.prec$}", x, prec = scale as usize + 2);
    Dec::parse(&s)
        .unwrap_or_else(|_| Dec::zero())
        .rescale(scale)
}

fn dec_to_f64(d: &Dec) -> f64 {
    d.to_bc_string().parse::<f64>().unwrap_or(0.0)
}

/// pi at `work` digits via Machin's formula using the atan series.
fn pi_dec(work: u32) -> Dec {
    let fifth = Dec::parse("0.2").unwrap().rescale(work);
    let tiny = Dec::parse("0.0041841004184100418410041841")
        .unwrap()
        .rescale(work);
    atan_series(&fifth, work)
        .mul(&Dec::from_i64(16))
        .sub(&atan_series(&tiny, work).mul(&Dec::from_i64(4)))
        .rescale(work)
}

/// atan series for |x| < 1: sum (-1)^n x^(2n+1)/(2n+1).
fn atan_series(x: &Dec, work: u32) -> Dec {
    let x = x.rescale(work);
    let x2 = x.mul(&x).rescale(work);
    let mut sum = x.clone();
    let mut term = x.clone(); // x^(2n+1)/(2n+1), n = 0
    for n in 1..1000u32 {
        // term_n = -term_{n-1} * x^2 * (2n-1)/(2n+1)
        let f = |v: i64| Dec::from_i64(v).rescale(work);
        term = term
            .mul(&x2)
            .mul(&f((2 * n - 1) as i64))
            .div(&f((2 * n + 1) as i64), work)
            .unwrap_or_else(|_| Dec::zero())
            .rescale(work)
            .neg();
        if term.is_zero() {
            break;
        }
        sum = sum.add(&term).rescale(work);
    }
    sum
}

/// e^x via Taylor with argument reduction (x/2^k then square k times).
pub fn math_exp(x: &Dec, scale_var: u32) -> Dec {
    let xf = dec_to_f64(x);
    if !xf.is_finite() {
        return Dec::zero();
    }
    let k = (xf.abs() / 0.5).ceil() as i32;
    let k = k.clamp(0, 20);
    let xr = xf / 2f64.powi(k);
    let work = scale_var + 6;
    let mut sum = Dec::one().rescale(work);
    let mut term = Dec::one().rescale(work);
    let xdec = dec_from_f64(xr, work);
    for n in 1..2000u32 {
        term = term
            .mul(&xdec)
            .div(&Dec::from_i64(n as i64), work)
            .unwrap_or_else(|_| Dec::zero())
            .rescale(work);
        if term.is_zero() {
            break;
        }
        sum = sum.add(&term).rescale(work);
    }
    for _ in 0..k {
        sum = sum.mul(&sum).rescale(work);
    }
    if x.neg {
        Dec::one()
            .div(&sum, scale_var)
            .unwrap_or_else(|_| Dec::zero())
    } else {
        sum.rescale(scale_var)
    }
}

/// ln(x) via atanh series with powers-of-two range reduction.
pub fn math_ln(x: &Dec, scale_var: u32) -> Result<Dec, String> {
    if x.cmp(&Dec::zero()) != Ordering::Greater {
        return Err("log of non-positive".into());
    }
    let work = scale_var + 6;
    let xf = dec_to_f64(x);
    // x = m * 2^k with m in [sqrt(2)/2, sqrt(2))
    let mut k = 0i32;
    let mut m = xf;
    while m > std::f64::consts::SQRT_2 {
        m /= 2.0;
        k += 1;
    }
    while m < std::f64::consts::FRAC_1_SQRT_2 {
        m *= 2.0;
        k -= 1;
    }
    let mdec = dec_from_f64(m, work);
    let z = mdec
        .sub(&Dec::one().rescale(work))
        .div(&mdec.add(&Dec::one().rescale(work)), work)?
        .rescale(work);
    let z2 = z.mul(&z).rescale(work);
    // ln(m) = 2 * (z + z^3/3 + z^5/5 + ...)
    let mut sum = Dec::zero();
    let mut term = z.clone();
    for n in 0..2000u32 {
        let add = term
            .div(&Dec::from_i64((2 * n + 1) as i64), work)
            .unwrap_or_else(|_| Dec::zero());
        if add.is_zero() {
            break;
        }
        sum = sum.add(&add).rescale(work);
        term = term.mul(&z2).rescale(work);
    }
    let mut ln_m = sum.mul(&Dec::from_i64(2)).rescale(work);
    if k != 0 {
        // ln(2) via the same atanh series: z = 1/3
        let third = Dec::parse("0.3333333333333333333333333333")
            .unwrap()
            .rescale(work);
        let z2s = third.mul(&third).rescale(work);
        let mut s2 = Dec::zero();
        let mut t2 = third;
        for n in 0..2000u32 {
            let add = t2
                .div(&Dec::from_i64((2 * n + 1) as i64), work)
                .unwrap_or_else(|_| Dec::zero());
            if add.is_zero() {
                break;
            }
            s2 = s2.add(&add).rescale(work);
            t2 = t2.mul(&z2s).rescale(work);
        }
        ln_m = ln_m
            .add(&s2.mul(&Dec::from_i64(2)).mul(&Dec::from_i64(k as i64)))
            .rescale(work);
    }
    Ok(ln_m.rescale(scale_var))
}

fn sin_cos(x: &Dec, scale_var: u32, want_cos: bool) -> Dec {
    let work = scale_var + 6;
    // argument reduction mod 2*pi using f64 (fine for |x| < ~1e15)
    let xf = dec_to_f64(x);
    let tau = 2.0 * std::f64::consts::PI;
    let xr = if xf.is_finite() {
        xf.rem_euclid(tau)
    } else {
        0.0
    };
    // for cos, shift by pi/2 and reuse the sine series
    let xdec = if want_cos {
        let half_pi = pi_dec(work)
            .div(&Dec::from_i64(2), work)
            .unwrap_or_else(|_| Dec::zero());
        dec_from_f64(xr, work).add(&half_pi).rescale(work)
    } else {
        dec_from_f64(xr, work)
    };
    let x2 = xdec.mul(&xdec).rescale(work);
    let mut sum = xdec.clone();
    let mut term = xdec.clone();
    // term_n = term_{n-1} * (-x^2) / ((2n)(2n+1))
    for n in 1..2000u32 {
        let d = Dec::from_i64(((2 * n) * (2 * n + 1)) as i64);
        term = term
            .mul(&x2)
            .div(&d, work)
            .unwrap_or_else(|_| Dec::zero())
            .rescale(work)
            .neg();
        if term.is_zero() {
            break;
        }
        sum = sum.add(&term).rescale(work);
    }
    sum.rescale(scale_var)
}

pub fn math_sin(x: &Dec, scale_var: u32) -> Dec {
    sin_cos(x, scale_var, false)
}

pub fn math_cos(x: &Dec, scale_var: u32) -> Dec {
    sin_cos(x, scale_var, true)
}

pub fn math_atan(x: &Dec, scale_var: u32) -> Result<Dec, String> {
    let work = scale_var + 6;
    let one = Dec::one().rescale(work);
    let xw = x.rescale(work);
    let mut sign = false;
    let mut v = xw.clone();
    if v.neg {
        sign = true;
        v = v.neg();
    }
    let invert = v.cmp(&one) == Ordering::Greater;
    if invert {
        v = one.div(&v, work)?;
    }
    // halve the argument via atan(x) = 2*atan(x/(1+sqrt(1+x^2)))
    // until the Taylor series converges quickly.
    let threshold = Dec::parse("0.5").unwrap().rescale(work);
    let mut mult = 1i64;
    while v.cmp(&threshold) == Ordering::Greater {
        let v2 = v.mul(&v).rescale(work);
        let sq = Dec::one().add(&v2).sqrt(work)?;
        v = v.div(&Dec::one().add(&sq), work)?.rescale(work);
        mult *= 2;
    }
    let mut res = atan_series(&v, work)
        .mul(&Dec::from_i64(mult))
        .rescale(work);
    if invert {
        let half = pi_dec(work)
            .div(&Dec::from_i64(2), work)
            .unwrap_or_else(|_| Dec::zero());
        res = half.sub(&res);
    }
    if sign {
        res = res.neg();
    }
    Ok(res.rescale(scale_var))
}

/// Bessel J_n(x) via series (n>=0 integer).
pub fn math_j(n: i64, x: &Dec, scale_var: u32) -> Dec {
    if n < 0 {
        // J_{-n} = (-1)^n J_n for integer n
        let j = math_j(-n, x, scale_var);
        return if n % 2 == 0 { j } else { j.neg() };
    }
    let work = scale_var + 6;
    let half = dec_from_f64(0.5, work);
    let xh = x.mul(&half).rescale(work);
    // J_n(x) = sum_k (-1)^k (x/2)^(2k+n) / (k! (k+n)!)
    let mut term = xh
        .pow(&Dec::from_i64(n), work)
        .unwrap_or_else(|_| Dec::zero());
    let mut nf = Dec::one();
    for i in 2..=n {
        nf = nf.mul(&Dec::from_i64(i));
    }
    term = term
        .div(&nf, work)
        .unwrap_or_else(|_| Dec::zero())
        .rescale(work);
    let xh2 = xh.mul(&xh).rescale(work);
    let mut sum = Dec::zero();
    for _k in 0..2000u32 {
        if term.is_zero() {
            break;
        }
        sum = sum.add(&term).rescale(work);
        // term_{k+1} = -term_k * (x/2)^2 / ((k+1)(k+1+n))
        let k1 = _k as i64 + 1;
        let den = Dec::from_i64(k1 * (k1 + n));
        term = term
            .mul(&xh2)
            .div(&den, work)
            .unwrap_or_else(|_| Dec::zero())
            .rescale(work)
            .neg();
    }
    sum.rescale(scale_var)
}
