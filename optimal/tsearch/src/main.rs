// Typed dominance search for the shortest regular expression matching the
// binary numerals divisible by n (leading zeros allowed, non-empty).
//
// Rust port of typed_search.py for base 2, with one further shortcut:
//
//   Per-type truncation.  A subexpression of type (i, j) only spells walks
//   i -> j of the residue automaton, and such a walk of length l only occurs
//   inside closed walks at 0 of length >= d(0,i) + l + d(j,0).  So for covering
//   the target words of length <= m it is enough to keep, at type (i, j), the
//   words of length <= m - d(0,i) - d(j,0).
//
// Entries are (cost, set of words) filed under (class, type); an entry is
// dropped when another one of the same class and type costs no more and has a
// superset language.  Classes: 0 atom, 1 concatenation, 2 anything.
//
// usage: tsearch n m maxcost [threads] [texts=1]

use std::sync::Mutex;

const ATOM: usize = 0;
const CAT: usize = 1;
const ANY: usize = 2;

#[derive(Default, Clone)]
struct Bucket {
    masks: Vec<u64>, // entries * w
    texts: Vec<String>,
}

impl Bucket {
    fn len(&self, w: usize) -> usize {
        self.masks.len() / w
    }
}

struct P {
    n: usize,
    m: usize,
    w: usize,
    off: Vec<usize>,
    mx: Vec<i32>,       // per type: longest word kept, -1 if none
    allow: Vec<Vec<u64>>, // per type
    texts: bool,
}

#[inline]
fn get_bits(y: &[u64], pos: usize, len: usize) -> u64 {
    // len <= 64 bits starting at pos
    let wi = pos / 64;
    let sh = pos % 64;
    let mut v = y[wi] >> sh;
    if sh != 0 && wi + 1 < y.len() {
        v |= y[wi + 1] << (64 - sh);
    }
    if len < 64 {
        v &= (1u64 << len) - 1;
    }
    v
}

#[inline]
fn or_bits(r: &mut [u64], pos: usize, v: u64) {
    let wi = pos / 64;
    let sh = pos % 64;
    r[wi] |= v << sh;
    if sh != 0 && wi + 1 < r.len() {
        r[wi + 1] |= v >> (64 - sh);
    }
}

fn cat(p: &P, x: &[u64], y: &[u64], mx: usize, r: &mut [u64]) {
    for v in r.iter_mut() {
        *v = 0;
    }
    for l1 in 0..=mx {
        let n1 = 1usize << l1;
        let mut u = 0;
        while u < n1 {
            let chunk = get_bits(x, p.off[l1] + u, (n1 - u).min(64));
            if chunk == 0 {
                u += 64;
                continue;
            }
            let mut c = chunk;
            while c != 0 {
                let b = c.trailing_zeros() as usize;
                c &= c - 1;
                let uu = u + b;
                for l2 in 0..=(mx - l1) {
                    let n2 = 1usize << l2;
                    let dst = p.off[l1 + l2] + uu * n2;
                    let mut k = 0;
                    while k < n2 {
                        let len = (n2 - k).min(64);
                        let v = get_bits(y, p.off[l2] + k, len);
                        if v != 0 {
                            or_bits(r, dst + k, v);
                        }
                        k += 64;
                    }
                }
            }
            u += 64;
        }
    }
}

#[inline]
fn subset(a: &[u64], b: &[u64]) -> bool {
    for k in 0..a.len() {
        if a[k] & !b[k] != 0 {
            return false;
        }
    }
    true
}

struct TypeWork<'a> {
    p: &'a P,
    ty: usize,
    old: Vec<&'a [Bucket; 3]>, // per earlier cost, this type's buckets are at [cls][ty] -- see below
    cur: [Bucket; 3],
}

// all[cost][cls][ty]
type All = Vec<[Vec<Bucket>; 3]>;

fn dominated(p: &P, all: &All, cur: &Bucket, cls: usize, ty: usize, lang: &[u64]) -> bool {
    let w = p.w;
    for k in 0..cur.len(w) {
        if subset(lang, &cur.masks[k * w..(k + 1) * w]) {
            return true;
        }
    }
    for cost in (1..all.len()).rev() {
        let b = &all[cost][cls][ty];
        for k in 0..b.len(w) {
            if subset(lang, &b.masks[k * w..(k + 1) * w]) {
                return true;
            }
        }
    }
    false
}

fn add(p: &P, all: &All, cur: &mut [Bucket; 3], cls: usize, ty: usize, lang: &mut [u64], text: &dyn Fn() -> String) {
    let w = p.w;
    let al = &p.allow[ty];
    for k in 0..w {
        lang[k] &= al[k];
    }
    for c in cls..3 {
        if dominated(p, all, &cur[c], c, ty, lang) {
            continue;
        }
        let b = &mut cur[c];
        let mut k = 0;
        while k < b.len(w) {
            if subset(&b.masks[k * w..(k + 1) * w], lang) {
                let last = b.len(w) - 1;
                if k != last {
                    let (head, tail) = b.masks.split_at_mut(last * w);
                    head[k * w..(k + 1) * w].copy_from_slice(&tail[..w]);
                }
                b.masks.truncate(last * w);
                if p.texts {
                    b.texts.swap_remove(k);
                }
            } else {
                k += 1;
            }
        }
        b.masks.extend_from_slice(lang);
        if p.texts {
            b.texts.push(text());
        }
    }
}

fn txt<'a>(p: &P, b: &'a Bucket, k: usize) -> &'a str {
    if p.texts {
        &b.texts[k]
    } else {
        ""
    }
}

fn work(p: &P, all: &All, l: usize, ty: usize) -> [Bucket; 3] {
    let n = p.n;
    let w = p.w;
    let (i, j) = (ty / n, ty % n);
    let mut cur: [Bucket; 3] = Default::default();
    if p.mx[ty] < 0 {
        return cur;
    }
    let mx = p.mx[ty] as usize;
    let mut tmp = vec![0u64; w];
    // atoms
    if l == 1 {
        for d in 0..2 {
            if (2 * i + d) % n == j {
                for v in tmp.iter_mut() {
                    *v = 0;
                }
                or_bits(&mut tmp, p.off[1] + d, 1);
                add(p, all, &mut cur, ATOM, ty, &mut tmp, &|| d.to_string());
            }
        }
    }
    if l == 2 && i == j {
        for v in tmp.iter_mut() {
            *v = 0;
        }
        tmp[0] = 1;
        add(p, all, &mut cur, ATOM, ty, &mut tmp, &|| "()".to_string());
    }
    if l >= 3 {
        let b = &all[l - 2][ANY][ty];
        for k in 0..b.len(w) {
            tmp.copy_from_slice(&b.masks[k * w..(k + 1) * w]);
            add(p, all, &mut cur, ATOM, ty, &mut tmp, &|| format!("({})", txt(p, b, k)));
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ATOM][ty];
        let mut s = vec![0u64; w];
        let mut s2 = vec![0u64; w];
        for k in 0..b.len(w) {
            let x = &b.masks[k * w..(k + 1) * w];
            for v in s.iter_mut() {
                *v = 0;
            }
            s[0] = 1;
            loop {
                cat(p, &s, x, mx, &mut s2);
                let mut changed = false;
                for q in 0..w {
                    let nv = s[q] | (s2[q] & p.allow[ty][q]);
                    if nv != s[q] {
                        changed = true;
                        s[q] = nv;
                    }
                }
                if !changed {
                    break;
                }
            }
            tmp.copy_from_slice(&s);
            add(p, all, &mut cur, ATOM, ty, &mut tmp, &|| format!("{}*", txt(p, b, k)));
        }
    }
    // concatenations
    for a in 1..l {
        for k in 0..n {
            let xs = &all[a][CAT][i * n + k];
            let ys = &all[l - a][ATOM][k * n + j];
            if xs.masks.is_empty() || ys.masks.is_empty() {
                continue;
            }
            for xi in 0..xs.len(w) {
                let x = &xs.masks[xi * w..(xi + 1) * w];
                for yi in 0..ys.len(w) {
                    let y = &ys.masks[yi * w..(yi + 1) * w];
                    cat(p, x, y, mx, &mut tmp);
                    add(p, all, &mut cur, CAT, ty, &mut tmp, &|| format!("{}{}", txt(p, xs, xi), txt(p, ys, yi)));
                }
            }
        }
    }
    // alternations
    if l >= 3 {
        for a in 1..l - 1 {
            let xs = &all[a][ANY][ty];
            let ys = &all[l - 1 - a][CAT][ty];
            if xs.masks.is_empty() || ys.masks.is_empty() {
                continue;
            }
            for xi in 0..xs.len(w) {
                let x = &xs.masks[xi * w..(xi + 1) * w];
                for yi in 0..ys.len(w) {
                    let y = &ys.masks[yi * w..(yi + 1) * w];
                    for q in 0..w {
                        tmp[q] = x[q] | y[q];
                    }
                    add(p, all, &mut cur, ANY, ty, &mut tmp, &|| format!("{}|{}", txt(p, xs, xi), txt(p, ys, yi)));
                }
            }
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ANY][ty];
        for k in 0..b.len(w) {
            tmp.copy_from_slice(&b.masks[k * w..(k + 1) * w]);
            tmp[0] |= 1;
            add(p, all, &mut cur, ANY, ty, &mut tmp, &|| format!("{}|", txt(p, b, k)));
        }
    }
    cur
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let n: usize = args[1].parse().unwrap();
    let m: usize = args[2].parse().unwrap();
    let maxcost: usize = args[3].parse().unwrap();
    let threads: usize = args.get(4).map(|s| s.parse().unwrap()).unwrap_or(8);
    let texts: bool = args.get(5).map(|s| s != "0").unwrap_or(true);
    let off: Vec<usize> = (0..=m + 1).map(|l| (1usize << l) - 1).collect();
    let bits = off[m + 1];
    let w = (bits + 63) / 64;
    // distances
    let inf = 1 << 20;
    let mut dist = vec![vec![inf; n]; n];
    for q in 0..n {
        dist[q][q] = 0;
        let mut fr = vec![q];
        while !fr.is_empty() {
            let mut nf = vec![];
            for &x in &fr {
                for d in 0..2 {
                    let y = (2 * x + d) % n;
                    if dist[q][y] == inf {
                        dist[q][y] = dist[q][x] + 1;
                        nf.push(y);
                    }
                }
            }
            fr = nf;
        }
    }
    let mut mx = vec![-1i32; n * n];
    let mut allow = vec![vec![0u64; w]; n * n];
    for i in 0..n {
        for j in 0..n {
            let v = m as i32 - dist[0][i] as i32 - dist[j][0] as i32;
            mx[i * n + j] = v;
            if v >= 0 {
                for b in 0..off[v as usize + 1] {
                    allow[i * n + j][b / 64] |= 1u64 << (b % 64);
                }
            }
        }
    }
    let p = P { n, m, w, off, mx, allow, texts };
    // target
    let mut tgt = vec![0u64; w];
    for l in 1..=m {
        for v in 0..(1usize << l) {
            if v % n == 0 {
                or_bits(&mut tgt, p.off[l] + v, 1);
            }
        }
    }
    let empty: [Vec<Bucket>; 3] = [vec![Bucket::default(); n * n], vec![Bucket::default(); n * n], vec![Bucket::default(); n * n]];
    let mut all: All = vec![empty.clone()];
    let mut totals = [0usize; 3];
    for l in 1..=maxcost {
        let next = Mutex::new(0usize);
        let results: Mutex<Vec<(usize, [Bucket; 3])>> = Mutex::new(vec![]);
        std::thread::scope(|sc| {
            for _ in 0..threads {
                sc.spawn(|| loop {
                    let ty = {
                        let mut g = next.lock().unwrap();
                        let v = *g;
                        *g += 1;
                        v
                    };
                    if ty >= n * n {
                        break;
                    }
                    let r = work(&p, &all, l, ty);
                    results.lock().unwrap().push((ty, r));
                });
            }
        });
        let mut level = empty.clone();
        for (ty, r) in results.into_inner().unwrap() {
            let [a, b, c] = r;
            level[0][ty] = a;
            level[1][ty] = b;
            level[2][ty] = c;
        }
        let mut hit: Option<String> = None;
        {
            let b = &level[ANY][0];
            for k in 0..b.len(w) {
                if subset(&tgt, &b.masks[k * w..(k + 1) * w]) {
                    hit = Some(txt(&p, b, k).to_string());
                }
            }
        }
        for c in 0..3 {
            for ty in 0..n * n {
                totals[c] += level[c][ty].len(w);
            }
        }
        all.push(level);
        println!("cost {}: kept atom/cat/any = {:?}{}", l, totals, match &hit { Some(h) => format!(" HIT {}", h), None => String::new() });
        if hit.is_some() {
            return;
        }
    }
}
