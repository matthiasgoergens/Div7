// Typed dominance search over an abstract domain given by test words.
//
// The abstract value of a subexpression of type (i, j) is the set of typed
// factors (i, u) it spells, where (i, u) ranges over the factors of a given
// finite list of test words (closed walks at 0), i being the residue at which
// the factor starts inside the test word.  The set of factors is closed under
// taking factors, so the abstraction commutes with concatenation, union and
// star.  A regular expression for the full language must in particular spell
// every test word, so the least cost at which the abstract target is covered
// is a lower bound, whatever the test words are.
//
// With a driver that adds a counterexample for every spurious hit this gives a
// counterexample-guided search: see cegar.py.
//
// usage: factors n maxcost threads testfile
//   prints one line per cost and, at the first cost with a hit, all hits.

use std::collections::HashMap;
use std::sync::Mutex;

const ATOM: usize = 0;
const CAT: usize = 1;
const ANY: usize = 2;

#[derive(Default, Clone)]
struct Bucket {
    masks: Vec<u64>,
    texts: Vec<String>,
}

struct P {
    n: usize,
    w: Vec<usize>,                       // words per type
    eps: Vec<Option<usize>>,             // local index of the empty factor at type (i,i)
    digit: Vec<[Option<usize>; 2]>,      // per state i: local index of factor (i, d) at its type
    splits: Vec<Vec<Vec<(u32, u32, u32)>>>, // [ty][k] -> (g in (i,k), h in (k,j), f in (i,j)), sorted by g
}

fn blen(b: &Bucket, w: usize) -> usize {
    if w == 0 { 0 } else { b.masks.len() / w }
}

#[inline]
fn bit(x: &[u64], k: usize) -> bool {
    x[k / 64] >> (k % 64) & 1 == 1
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

fn cat(tab: &[(u32, u32, u32)], x: &[u64], y: &[u64], r: &mut [u64]) {
    for &(g, h, f) in tab {
        if bit(x, g as usize) && bit(y, h as usize) {
            r[f as usize / 64] |= 1u64 << (f % 64);
        }
    }
}

type All = Vec<[Vec<Bucket>; 3]>;

fn dominated(w: usize, all: &All, cur: &Bucket, cls: usize, ty: usize, lang: &[u64]) -> bool {
    for k in 0..blen(cur, w) {
        if subset(lang, &cur.masks[k * w..(k + 1) * w]) {
            return true;
        }
    }
    for cost in (1..all.len()).rev() {
        let b = &all[cost][cls][ty];
        for k in 0..blen(b, w) {
            if subset(lang, &b.masks[k * w..(k + 1) * w]) {
                return true;
            }
        }
    }
    false
}

fn add(w: usize, all: &All, cur: &mut [Bucket; 3], cls: usize, ty: usize, lang: &[u64], text: &dyn Fn() -> String) {
    for c in cls..3 {
        if dominated(w, all, &cur[c], c, ty, lang) {
            continue;
        }
        let b = &mut cur[c];
        let mut k = 0;
        while k < blen(b, w) {
            if subset(&b.masks[k * w..(k + 1) * w], lang) {
                let last = blen(b, w) - 1;
                if k != last {
                    let (head, tail) = b.masks.split_at_mut(last * w);
                    head[k * w..(k + 1) * w].copy_from_slice(&tail[..w]);
                }
                b.masks.truncate(last * w);
                b.texts.swap_remove(k);
            } else {
                k += 1;
            }
        }
        b.masks.extend_from_slice(lang);
        b.texts.push(text());
    }
}

fn work(p: &P, all: &All, l: usize, ty: usize) -> [Bucket; 3] {
    let n = p.n;
    let w = p.w[ty];
    let (i, j) = (ty / n, ty % n);
    let mut cur: [Bucket; 3] = Default::default();
    if w == 0 {
        return cur;
    }
    let mut tmp = vec![0u64; w];
    let clear = |t: &mut Vec<u64>| {
        for v in t.iter_mut() {
            *v = 0;
        }
    };
    if l == 1 {
        for d in 0..2 {
            if (2 * i + d) % n == j {
                clear(&mut tmp);
                if let Some(f) = p.digit[i][d] {
                    tmp[f / 64] |= 1u64 << (f % 64);
                }
                add(w, all, &mut cur, ATOM, ty, &tmp, &|| d.to_string());
            }
        }
    }
    if l == 2 && i == j {
        clear(&mut tmp);
        if let Some(f) = p.eps[ty] {
            tmp[f / 64] |= 1u64 << (f % 64);
        }
        add(w, all, &mut cur, ATOM, ty, &tmp, &|| "()".to_string());
    }
    if l >= 3 {
        let b = &all[l - 2][ANY][ty];
        for k in 0..blen(b, w) {
            add(w, all, &mut cur, ATOM, ty, &b.masks[k * w..(k + 1) * w], &|| format!("({})", b.texts[k]));
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ATOM][ty];
        let tab = &p.splits[ty][i];
        let mut s = vec![0u64; w];
        for k in 0..blen(b, w) {
            let x = &b.masks[k * w..(k + 1) * w];
            clear(&mut s);
            if let Some(f) = p.eps[ty] {
                s[f / 64] |= 1u64 << (f % 64);
            }
            loop {
                tmp.copy_from_slice(&s);
                cat(tab, &s, x, &mut tmp);
                if tmp == s {
                    break;
                }
                s.copy_from_slice(&tmp);
            }
            add(w, all, &mut cur, ATOM, ty, &s, &|| format!("{}*", b.texts[k]));
        }
    }
    for a in 1..l {
        for k in 0..n {
            let (wx, wy) = (p.w[i * n + k], p.w[k * n + j]);
            if wx == 0 || wy == 0 {
                continue;
            }
            let xs = &all[a][CAT][i * n + k];
            let ys = &all[l - a][ATOM][k * n + j];
            if xs.masks.is_empty() || ys.masks.is_empty() {
                continue;
            }
            let tab = &p.splits[ty][k];
            for xi in 0..blen(xs, wx) {
                let x = &xs.masks[xi * wx..(xi + 1) * wx];
                for yi in 0..blen(ys, wy) {
                    let y = &ys.masks[yi * wy..(yi + 1) * wy];
                    clear(&mut tmp);
                    cat(tab, x, y, &mut tmp);
                    add(w, all, &mut cur, CAT, ty, &tmp, &|| format!("{}{}", xs.texts[xi], ys.texts[yi]));
                }
            }
        }
    }
    if l >= 3 {
        for a in 1..l - 1 {
            let xs = &all[a][ANY][ty];
            let ys = &all[l - 1 - a][CAT][ty];
            for xi in 0..blen(xs, w) {
                let x = &xs.masks[xi * w..(xi + 1) * w];
                for yi in 0..blen(ys, w) {
                    let y = &ys.masks[yi * w..(yi + 1) * w];
                    for q in 0..w {
                        tmp[q] = x[q] | y[q];
                    }
                    add(w, all, &mut cur, ANY, ty, &tmp, &|| format!("{}|{}", xs.texts[xi], ys.texts[yi]));
                }
            }
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ANY][ty];
        for k in 0..blen(b, w) {
            tmp.copy_from_slice(&b.masks[k * w..(k + 1) * w]);
            if let Some(f) = p.eps[ty] {
                tmp[f / 64] |= 1u64 << (f % 64);
            }
            add(w, all, &mut cur, ANY, ty, &tmp, &|| format!("{}|", b.texts[k]));
        }
    }
    cur
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let n: usize = args[1].parse().unwrap();
    let maxcost: usize = args[2].parse().unwrap();
    let threads: usize = args[3].parse().unwrap();
    let tests: Vec<Vec<u8>> = std::fs::read_to_string(&args[4])
        .unwrap()
        .lines()
        .filter(|s| !s.is_empty())
        .map(|s| s.bytes().map(|c| c - b'0').collect())
        .collect();
    // typed factors
    let mut index: Vec<HashMap<Vec<u8>, usize>> = vec![HashMap::new(); n * n];
    let mut by_start: Vec<HashMap<Vec<u8>, (usize, usize)>> = vec![HashMap::new(); n]; // (i,u) -> (ty, local)
    for t in &tests {
        let mut st = vec![0usize; t.len() + 1];
        for (k, d) in t.iter().enumerate() {
            st[k + 1] = (2 * st[k] + *d as usize) % n;
        }
        assert!(st[t.len()] == 0, "test word not divisible");
        for a in 0..=t.len() {
            for b in a..=t.len() {
                let u = t[a..b].to_vec();
                let ty = st[a] * n + st[b];
                if !by_start[st[a]].contains_key(&u) {
                    let loc = index[ty].len();
                    index[ty].insert(u.clone(), loc);
                    by_start[st[a]].insert(u, (ty, loc));
                }
            }
        }
    }
    let w: Vec<usize> = (0..n * n).map(|ty| (index[ty].len() + 63) / 64).collect();
    let mut splits = vec![vec![Vec::new(); n]; n * n];
    for i in 0..n {
        for (u, &(ty, f)) in &by_start[i] {
            let mut s = i;
            for cut in 0..=u.len() {
                // s = state after u[..cut]
                let g = by_start[i][&u[..cut].to_vec()].1;
                let h = by_start[s][&u[cut..].to_vec()].1;
                splits[ty][s].push((g as u32, h as u32, f as u32));
                if cut < u.len() {
                    s = (2 * s + u[cut] as usize) % n;
                }
            }
        }
    }
    for ty in 0..n * n {
        for k in 0..n {
            splits[ty][k].sort();
        }
    }
    let eps: Vec<Option<usize>> = (0..n * n)
        .map(|ty| if ty / n == ty % n { by_start[ty / n].get(&vec![]).map(|x| x.1) } else { None })
        .collect();
    let digit: Vec<[Option<usize>; 2]> = (0..n)
        .map(|i| [by_start[i].get(&vec![0u8]).map(|x| x.1), by_start[i].get(&vec![1u8]).map(|x| x.1)])
        .collect();
    let mut tgt = vec![0u64; w[0].max(1)];
    for t in &tests {
        let f = by_start[0][t].1;
        tgt[f / 64] |= 1u64 << (f % 64);
    }
    let nf: usize = index.iter().map(|x| x.len()).sum();
    println!("tests {} typed factors {}", tests.len(), nf);
    let p = P { n, w, eps, digit, splits };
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
        let mut hits = vec![];
        {
            let b = &level[ANY][0];
            let w0 = p.w[0];
            for k in 0..blen(b, w0) {
                if subset(&tgt, &b.masks[k * w0..(k + 1) * w0]) {
                    hits.push(b.texts[k].clone());
                }
            }
        }
        for c in 0..3 {
            for ty in 0..n * n {
                totals[c] += blen(&level[c][ty], p.w[ty]);
            }
        }
        all.push(level);
        println!("cost {}: kept atom/cat/any = {:?}", l, totals);
        if !hits.is_empty() {
            for h in hits {
                println!("HIT {}", h);
            }
            return;
        }
    }
    println!("NOHIT up to {}", maxcost);
}
