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

use std::collections::{HashMap, HashSet};
use std::sync::Mutex;

const ATOM: usize = 0;
const CAT: usize = 1;
const ANY: usize = 2;

type M = u128;

#[derive(Default, Clone)]
struct Bucket {
    masks: Vec<M>,
    texts: Vec<String>,
}

// what one type remembers across cost levels, per class
#[derive(Default)]
struct TypeState {
    pareto: [Vec<M>; 3],  // all kept masks, sorted by popcount, largest first
    seen: [HashSet<M, std::hash::BuildHasherDefault<Mix>>; 3], // every mask ever offered: dominated from now on
}

struct P {
    n: usize,
    nf: Vec<usize>,                 // factors per type
    eps: Vec<M>,                    // mask of the empty factor at type (i,i), else 0
    digit: Vec<[M; 2]>,             // per state i: mask of factor (i, d) at its type
    // [ty][k]: for g in (i,k): list of (h in (k,j), f in (i,j))
    splits: Vec<Vec<Vec<Vec<(u8, u8)>>>>,
}

#[inline]
fn cat(tab: &[Vec<(u8, u8)>], x: M, y: M) -> M {
    let mut r: M = 0;
    let mut xx = x;
    while xx != 0 {
        let g = xx.trailing_zeros() as usize;
        xx &= xx - 1;
        for &(h, f) in &tab[g] {
            if y >> h & 1 == 1 {
                r |= 1 << f;
            }
        }
    }
    r
}

type All = Vec<[Vec<Bucket>; 3]>;

// a fast hasher for masks
#[derive(Default, Clone)]
struct Mix(u64);
impl std::hash::Hasher for Mix {
    fn finish(&self) -> u64 {
        self.0
    }
    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.0 = (self.0 ^ b as u64).wrapping_mul(0x100000001b3);
        }
    }
    fn write_u128(&mut self, v: u128) {
        let x = (v as u64) ^ ((v >> 64) as u64).wrapping_mul(0x9E3779B97F4A7C15);
        let mut z = x.wrapping_add(0x9E3779B97F4A7C15);
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58476D1CE4E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D049BB133111EB);
        self.0 = z ^ (z >> 31);
    }
}
type Build = std::hash::BuildHasherDefault<Mix>;
type MSet = HashSet<M, Build>;

#[derive(Clone, Copy)]
enum Prov {
    Cat(u16, u8, u32, u32), // a, k, xi, yi
    Alt(u16, u32, u32),     // a, xi, yi
}

fn add(st: &mut TypeState, cur: &mut [Bucket; 3], cls: usize, lang: M, text: &dyn Fn() -> String) {
    let pc = lang.count_ones();
    for c in cls..3 {
        if !st.seen[c].insert(lang) {
            continue;
        }
        let par = &mut st.pareto[c];
        let mut dom = false;
        let mut pos = par.len();
        for (k, &e) in par.iter().enumerate() {
            if e.count_ones() < pc {
                pos = k;
                break;
            }
            if lang & !e == 0 {
                dom = true;
                break;
            }
        }
        if dom {
            continue;
        }
        let b = &mut cur[c];
        let mut k = 0;
        while k < b.masks.len() {
            if b.masks[k] & !lang == 0 {
                let dead = b.masks[k];
                b.masks.swap_remove(k);
                b.texts.swap_remove(k);
                if let Some(q) = par.iter().position(|&e| e == dead) {
                    par.remove(q);
                    if q < pos {
                        pos -= 1;
                    }
                }
            } else {
                k += 1;
            }
        }
        par.insert(pos, lang);
        b.masks.push(lang);
        b.texts.push(text());
    }
}

// phase 1: candidates of one job, without those already seen at their class
fn cat_job(p: &P, all: &All, st: &TypeState, l: usize, ty: usize, a: usize, k: usize) -> Vec<(M, Prov)> {
    let n = p.n;
    let (i, j) = (ty / n, ty % n);
    let xs = &all[a][CAT][i * n + k];
    let ys = &all[l - a][ATOM][k * n + j];
    let mut out = vec![];
    if xs.masks.is_empty() || ys.masks.is_empty() {
        return out;
    }
    let tab = &p.splits[ty][k];
    let mut local: MSet = MSet::default();
    // per y: rows[g] = factors reachable from g
    let ng = tab.len();
    let mut rows = vec![0 as M; ng];
    for (yi, &y) in ys.masks.iter().enumerate() {
        for g in 0..ng {
            let mut r: M = 0;
            for &(h, f) in &tab[g] {
                if y >> h & 1 == 1 {
                    r |= 1 << f;
                }
            }
            rows[g] = r;
        }
        for (xi, &x) in xs.masks.iter().enumerate() {
            let mut r: M = 0;
            let mut xx = x;
            while xx != 0 {
                let g = xx.trailing_zeros() as usize;
                xx &= xx - 1;
                r |= rows[g];
            }
            if !st.seen[CAT].contains(&r) && local.insert(r) {
                out.push((r, Prov::Cat(a as u16, k as u8, xi as u32, yi as u32)));
            }
        }
    }
    out
}

fn alt_job(all: &All, st: &TypeState, l: usize, ty: usize, a: usize) -> Vec<(M, Prov)> {
    let xs = &all[a][ANY][ty];
    let ys = &all[l - 1 - a][CAT][ty];
    let mut out = vec![];
    let mut local: MSet = MSet::default();
    for (xi, &x) in xs.masks.iter().enumerate() {
        for (yi, &y) in ys.masks.iter().enumerate() {
            let r = x | y;
            if !st.seen[ANY].contains(&r) && local.insert(r) {
                out.push((r, Prov::Alt(a as u16, xi as u32, yi as u32)));
            }
        }
    }
    out
}

// phase 2: everything for one type, in the order atoms, concatenations, alternations
fn work(p: &P, all: &All, st: &mut TypeState, l: usize, ty: usize, cats: Vec<(M, Prov)>, alts: Vec<(M, Prov)>) -> [Bucket; 3] {
    let n = p.n;
    let (i, j) = (ty / n, ty % n);
    let mut cur: [Bucket; 3] = Default::default();
    if p.nf[ty] == 0 {
        return cur;
    }
    if l == 1 {
        for d in 0..2 {
            if (2 * i + d) % n == j {
                add(st, &mut cur, ATOM, p.digit[i][d], &|| d.to_string());
            }
        }
    }
    if l == 2 && i == j {
        add(st, &mut cur, ATOM, p.eps[ty], &|| "()".to_string());
    }
    if l >= 3 {
        let b = &all[l - 2][ANY][ty];
        for k in 0..b.masks.len() {
            add(st, &mut cur, ATOM, b.masks[k], &|| format!("({})", b.texts[k]));
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ATOM][ty];
        let tab = &p.splits[ty][i];
        for k in 0..b.masks.len() {
            let x = b.masks[k];
            let mut s = p.eps[ty];
            loop {
                let s2 = s | cat(tab, s, x);
                if s2 == s {
                    break;
                }
                s = s2;
            }
            add(st, &mut cur, ATOM, s, &|| format!("{}*", b.texts[k]));
        }
    }
    for (r, pv) in cats {
        if let Prov::Cat(a, k, xi, yi) = pv {
            let xs = &all[a as usize][CAT][i * n + k as usize];
            let ys = &all[l - a as usize][ATOM][k as usize * n + j];
            add(st, &mut cur, CAT, r, &|| format!("{}{}", xs.texts[xi as usize], ys.texts[yi as usize]));
        }
    }
    for (r, pv) in alts {
        if let Prov::Alt(a, xi, yi) = pv {
            let xs = &all[a as usize][ANY][ty];
            let ys = &all[l - 1 - a as usize][CAT][ty];
            add(st, &mut cur, ANY, r, &|| format!("{}|{}", xs.texts[xi as usize], ys.texts[yi as usize]));
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ANY][ty];
        for k in 0..b.masks.len() {
            add(st, &mut cur, ANY, b.masks[k] | p.eps[ty], &|| format!("{}|", b.texts[k]));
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
    let mut count = vec![0usize; n * n];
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
                    by_start[st[a]].insert(u, (ty, count[ty]));
                    count[ty] += 1;
                }
            }
        }
    }
    let maxf = *count.iter().max().unwrap();
    assert!(maxf <= 128, "more than 128 factors of one type: {}", maxf);
    let mut splits: Vec<Vec<Vec<Vec<(u8, u8)>>>> = (0..n * n)
        .map(|ty| (0..n).map(|k| vec![Vec::new(); count[(ty / n) * n + k]]).collect())
        .collect();
    for i in 0..n {
        for (u, &(ty, f)) in &by_start[i] {
            let mut s = i;
            for cut in 0..=u.len() {
                let g = by_start[i][&u[..cut].to_vec()].1;
                let h = by_start[s][&u[cut..].to_vec()].1;
                splits[ty][s][g].push((h as u8, f as u8));
                if cut < u.len() {
                    s = (2 * s + u[cut] as usize) % n;
                }
            }
        }
    }
    let bitof = |i: usize, u: &[u8]| -> M { by_start[i].get(u).map(|x| (1 as M) << x.1).unwrap_or(0) };
    let eps: Vec<M> = (0..n * n).map(|ty| if ty / n == ty % n { bitof(ty / n, &[]) } else { 0 }).collect();
    let digit: Vec<[M; 2]> = (0..n).map(|i| [bitof(i, &[0]), bitof(i, &[1])]).collect();
    let mut tgt: M = 0;
    for t in &tests {
        tgt |= bitof(0, t);
    }
    let nf: usize = count.iter().sum();
    println!("tests {} typed factors {} (largest type {})", tests.len(), nf, maxf);
    let p = P { n, nf: count, eps, digit, splits };
    let empty: [Vec<Bucket>; 3] = [vec![Bucket::default(); n * n], vec![Bucket::default(); n * n], vec![Bucket::default(); n * n]];
    let mut all: All = vec![empty.clone()];
    let states: Vec<std::sync::RwLock<TypeState>> = (0..n * n).map(|_| std::sync::RwLock::new(TypeState::default())).collect();
    let mut totals = [0usize; 3];
    for l in 1..=maxcost {
        // phase 1: candidate masks, in parallel over jobs (type, kind, a, k)
        let mut jobs: Vec<(usize, usize, usize, usize)> = vec![];
        for ty in 0..n * n {
            if p.nf[ty] == 0 {
                continue;
            }
            for a in 1..l {
                for k in 0..n {
                    jobs.push((ty, 0, a, k));
                }
            }
            if l >= 3 {
                for a in 1..l - 1 {
                    jobs.push((ty, 1, a, 0));
                }
            }
        }
        let next = Mutex::new(0usize);
        let cands: Vec<Mutex<(Vec<(M, Prov)>, Vec<(M, Prov)>)>> = (0..n * n).map(|_| Mutex::new((vec![], vec![]))).collect();
        std::thread::scope(|sc| {
            for _ in 0..threads {
                sc.spawn(|| loop {
                    let q = {
                        let mut g = next.lock().unwrap();
                        let v = *g;
                        *g += 1;
                        v
                    };
                    if q >= jobs.len() {
                        break;
                    }
                    let (ty, kind, a, k) = jobs[q];
                    let st = states[ty].read().unwrap();
                    if kind == 0 {
                        let r = cat_job(&p, &all, &st, l, ty, a, k);
                        cands[ty].lock().unwrap().0.extend(r);
                    } else {
                        let r = alt_job(&all, &st, l, ty, a);
                        cands[ty].lock().unwrap().1.extend(r);
                    }
                });
            }
        });
        // phase 2: insertion, in parallel over types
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
                    let (mut cats, mut alts) = std::mem::take(&mut *cands[ty].lock().unwrap());
                    // deterministic order whatever the thread interleaving was
                    cats.sort_by_key(|x| x.0);
                    alts.sort_by_key(|x| x.0);
                    let mut st = states[ty].write().unwrap();
                    let r = work(&p, &all, &mut st, l, ty, cats, alts);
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
            for k in 0..b.masks.len() {
                if tgt & !b.masks[k] == 0 {
                    hits.push(b.texts[k].clone());
                }
            }
        }
        for c in 0..3 {
            for ty in 0..n * n {
                totals[c] += level[c][ty].masks.len();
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
