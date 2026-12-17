// The same kernel as v0.fx, in Rust, as a yardstick.
struct M { vars: Vec<i64>, los: Vec<i64>, his: Vec<i64>, uniq: Vec<i64>, ca: Vec<i64>, cb: Vec<i64>, cr: Vec<i64>, count: i64, calls: i64, hits: i64, probes: i64, hk: i64, umask: i64, cmask: i64 }
impl M {
  fn find(&mut self, v: i64, lo: i64, hi: i64, mut i: i64) -> i64 {
    loop {
      let n = self.uniq[i as usize];
      if n == 0 { let n = self.count; self.count += 1;
        self.vars[n as usize] = v; self.los[n as usize] = lo; self.his[n as usize] = hi; self.uniq[i as usize] = n; return 2*n; }
      if self.los[n as usize] == lo && self.his[n as usize] == hi && self.vars[n as usize] == v { return 2*n; }
      i = (i + 1) & self.umask; self.probes += 1;
    }
  }
  #[inline] fn h(&self, v: i64, lo: i64, hi: i64) -> i64 {
    (match self.hk { 0 => lo*12582917 + hi*4256249 + v, 1 => lo*3 + hi*5 + v*7, 2 => (lo << 1) ^ (hi << 2) ^ v, 3 => lo + hi + (v << 4), 4 => (lo.max(hi) << 2) + (lo.min(hi) & 3) * 2 + (v & 1), _ => lo.max(hi) * 4 + ((lo.min(hi) * 40503) >> 8 & 3) }) & self.umask }
  fn mk(&mut self, v: i64, lo: i64, hi: i64) -> i64 {
    if lo == hi { return lo; }
    if hi & 1 == 1 { let (l, h) = (lo ^ 1, hi - 1); let x = self.h(v, l, h); 1 + self.find(v, l, h, x) }
    else { let x = self.h(v, lo, hi); self.find(v, lo, hi, x) }
  }
  fn band(&mut self, f: i64, g: i64) -> i64 {
    if f == g { return f; } if f == 1 || g == 1 { return 1; } if f == 0 { return g; } if g == 0 { return f; }
    if f ^ g == 1 { return 1; } if f > g { return self.band(g, f); }
    self.calls += 1; let i = ((f*12582917 + g) & self.cmask) as usize;
    if self.ca[i] == f && self.cb[i] == g { self.hits += 1; return self.cr[i]; }
    let (fnn, gn) = ((f >> 1) as usize, (g >> 1) as usize);
    let (fv, gv) = (self.vars[fnn], self.vars[gn]); let v = fv.min(gv);
    let (fc, gc) = (f & 1, g & 1);
    let (f0, f1) = if fv == v { (self.los[fnn] ^ fc, self.his[fnn] ^ fc) } else { (f, f) };
    let (g0, g1) = if gv == v { (self.los[gn] ^ gc, self.his[gn] ^ gc) } else { (g, g) };
    let r0 = self.band(f0, g0); let r1 = self.band(f1, g1); let r = self.mk(v, r0, r1);
    self.ca[i] = f; self.cb[i] = g; self.cr[i] = r; r
  }
  fn bor(&mut self, f: i64, g: i64) -> i64 { self.band(f ^ 1, g ^ 1) ^ 1 }
  fn var(&mut self, v: i64) -> i64 { self.mk(v, 1, 0) }
}
fn main() {
  let n: i64 = std::env::args().nth(1).unwrap().parse().unwrap();
  let nb: u32 = std::env::args().nth(2).unwrap().parse().unwrap(); let nmax = 1usize << 25; let umask = (1i64 << nb) - 1; let hk: i64 = std::env::args().nth(4).unwrap().parse().unwrap(); let cb: u32 = std::env::args().nth(3).unwrap().parse().unwrap(); let cmask = (1i64 << cb) - 1;
  let mut m = M { vars: vec![0; nmax], los: vec![0; nmax], his: vec![0; nmax], uniq: vec![0; (umask+1) as usize],
    ca: vec![-1; (cmask+1) as usize], cb: vec![-1; (cmask+1) as usize], cr: vec![0; (cmask+1) as usize], count: 1, calls: 0, hits: 0, probes: 0, hk, umask, cmask };
  m.vars[0] = n*n;
  let t = std::time::Instant::now();
  let mut acc = 0;
  for i in 0..n { let mut r = 1; for j in 0..n { let x = m.var(i*n+j); r = m.bor(r, x); } acc = m.band(acc, r); }
  for i in 0..n { for j in 0..n {
    let mut a = 0;
    for k in 0..n { for l in 0..n {
      if k == i && l == j { continue; }
      if k == i || l == j || k - i == l - j || k - i == j - l { let x = m.var(k*n+l); a = m.band(a, x ^ 1); }
    } }
    let x = m.var(i*n+j); let c = m.bor(x ^ 1, a); acc = m.band(acc, c);
  } }
  println!("{} nodes, {:.3} s, {} cached calls, {} hits, {} extra probes", m.count, t.elapsed().as_secs_f64(), m.calls, m.hits, m.probes);
}
