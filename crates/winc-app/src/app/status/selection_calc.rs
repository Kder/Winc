//! Bounded arithmetic on a single selection. No scripting or external process.
#[derive(Clone, Copy)]
struct Ratio(i128, i128);

impl Ratio {
    fn new(n: i128, d: i128) -> Option<Self> {
        if d == 0 { return None; }
        let (mut a, mut b) = (n.checked_abs()?, d.checked_abs()?);
        while b != 0 { (a, b) = (b, a % b); }
        Some(Self(n / a * d.signum(), d.abs() / a))
    }

    fn apply(self, op: u8, rhs: Self) -> Option<Self> {
        let Self(a, b) = self;
        let Self(c, d) = rhs;
        match op {
            b'+' => Self::new(a.checked_mul(d)?.checked_add(c.checked_mul(b)?)?, b.checked_mul(d)?),
            b'-' => Self::new(a.checked_mul(d)?.checked_sub(c.checked_mul(b)?)?, b.checked_mul(d)?),
            b'*' => Self::new(a.checked_mul(c)?, b.checked_mul(d)?),
            b'/' => Self::new(a.checked_mul(d)?, b.checked_mul(c)?),
            _ => None,
        }
    }

    fn display(self) -> Option<String> {
        let (n, d) = (self.0.abs(), self.1);
        let mut out = format!("{}{}", if self.0 < 0 { "-" } else { "" }, n / d);
        let mut rem = n % d;
        if rem == 0 { return Some(out); }
        out.push('.');
        for _ in 0..16 {
            rem = rem.checked_mul(10)?;
            out.push((b'0' + (rem / d) as u8) as char);
            rem %= d;
            if rem == 0 { return Some(out); }
        }
        // Round repeating or very small fractions to 15 significant digits.
        let v = self.0 as f64 / d as f64;
        if v.abs() < 1e-10 || v.abs() >= 1e14 {
            return Some(format!("{v:.14e}"));
        }
        let places = (14 - v.abs().log10().floor() as i32) as usize;
        Some(format!("{v:.places$}").trim_end_matches('0').trim_end_matches('.').to_owned())
    }
}

struct Parser<'a> {
    rest: &'a [u8],
    operation: bool,
}

impl Parser<'_> {
    fn peek(&mut self) -> u8 {
        self.rest = self.rest.trim_ascii_start();
        self.rest.first().copied().unwrap_or(0)
    }

    fn number(&mut self) -> Option<Ratio> {
        let (mut n, mut d) = (0i128, 1i128);
        let (mut digits, mut grouped, mut fraction) = (0, false, false);
        let mut any = false;
        while let Some(&ch) = self.rest.first() {
            match ch {
                b'0'..=b'9' => {
                    any = true;
                    n = n.checked_mul(10)?.checked_add(i128::from(ch-b'0'))?;
                    if fraction { d = d.checked_mul(10)?; }
                    digits += 1;
                }
                b',' if !fraction && (1..=3).contains(&digits) && (!grouped || digits == 3) => {
                    grouped = true;
                    digits = 0;
                }
                b'.' if !fraction && (!grouped || digits == 3) => {
                    fraction = true;
                }
                _ => break,
            }
            self.rest = &self.rest[1..];
        }
        if !any || (grouped && !fraction && digits != 3) { return None; }
        Ratio::new(n, d)
    }

    fn expr(&mut self, min: u8, depth: usize) -> Option<Ratio> {
        if depth > 32 { return None; }
        let mut value = match self.peek() {
            b'(' => {
                self.rest = &self.rest[1..];
                let inner = self.expr(0, depth+1)?;
                if self.peek() != b')' { return None; }
                self.rest = &self.rest[1..];
                inner
            }
            sign @ (b'+' | b'-') => {
                self.rest = &self.rest[1..];
                let v = self.expr(3, depth+1)?;
                if sign == b'-' { Ratio(-v.0, v.1) } else { v }
            }
            _ => self.number()?,
        };
        if self.peek() == b'%' {
            self.operation = true;
            self.rest = &self.rest[1..];
            value = value.apply(b'/', Ratio(100,1))?;
        }
        loop {
            let op = self.peek();
            let rank = match op { b'+' | b'-' => 1, b'*' | b'/' => 2, _ => break };
            if rank < min { break; }
            self.operation = true;
            self.rest = &self.rest[1..];
            value = value.apply(op, self.expr(rank+1, depth+1)?)?;
        }
        Some(value)
    }
}

pub(super) fn calculate(input: &str) -> Option<String> {
    if input.chars().take(513).count() > 512 { return None; }
    let mut buf = String::new();
    for c in input.chars() {
        buf.push(match c {
            '×' => '*', '÷' => '/', '−' => '-',
            '！'..='～' => char::from_u32(c as u32 - 0xfee0)?,
            c if c.is_whitespace() => ' ',
            c if c.is_ascii() => c,
            _ => return None,
        });
    }
    let s = buf.trim();
    let mut p = Parser {rest: s.strip_suffix('=').unwrap_or(s).as_bytes(), operation:false};
    let v = p.expr(0,0)?;
    if !p.operation || !p.rest.is_empty() { return None; }
    v.display()
}

#[cfg(test)]
mod tests {
    use super::calculate;

    #[test]
    fn selection_calc_examples() {
        for (s, expected) in [("0.1+0.2","0.3"),("12,000 × 3.5%","420"),
            ("（１２＋３）÷５＝","3"),("1/3*3","1"),("1+2*3","7"),("2*-3","-6"),
            ("1+\n.25","1.25"),("10-2-3","5"),("(2+3)%","0.05")] {
            assert_eq!(calculate(s).as_deref(), Some(expected), "{s}");
        }
        for s in ["1/0","1","1,23+4","a+1","1 2+3","()","2²+1","1+","1+2;","50%%"] {
            assert_eq!(calculate(s), None, "{s}");
        }
        assert!(calculate(&"(".repeat(512)).is_none());
        assert!(calculate(&"1+".repeat(300)).is_none());
    }
}
