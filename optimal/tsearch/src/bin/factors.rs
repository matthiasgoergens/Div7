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
    inject: Vec<usize>,             // per type: the cost at which the full mask is injected (0: never)
    eps: Vec<M>,                    // mask of the empty factor at type (i,i), else 0
    digit: Vec<[M; 2]>,             // per state i: mask of factor (i, d) at its type
    // [ty][k]: for g in (i,k): list of (h in (k,j), f in (i,j))
    splits: Vec<Vec<Vec<Vec<(u8, u8)>>>>,
    // splits of a tracked factor into parts that are not both tracked; an
    // untracked part counts as spelled by everything
    xonly: Vec<Vec<Vec<M>>>,        // [ty][k][g]: factors got from g alone
    yonly: Vec<Vec<Vec<(u8, u8)>>>, // [ty][k]: (h, f): f got from h alone
    always: Vec<Vec<M>>,            // [ty][k]: factors got from nothing
    dm: Vec<Vec<M>>,                // [ty][cost]: factors that count as spelled from that cost on
}

// the concatenation of x at (i,k) and y at (k,j), ty = (i,j)
#[inline]
fn catg(p: &P, ty: usize, k: usize, x: M, y: M) -> M {
    let mut r: M = p.always[ty][k];
    for &(h, f) in &p.yonly[ty][k] {
        if y >> h & 1 == 1 {
            r |= 1 << f;
        }
    }
    let tab = &p.splits[ty][k];
    let xo = &p.xonly[ty][k];
    let mut xx = x;
    while xx != 0 {
        let g = xx.trailing_zeros() as usize;
        xx &= xx - 1;
        r |= xo[g];
        for &(h, f) in &tab[g] {
            if y >> h & 1 == 1 {
                r |= 1 << f;
            }
        }
    }
    r
}

type All = Vec<[Vec<Bucket>; 3]>;

// is the mask dominated by the front (sorted by popcount, largest first)?
#[inline]
fn dominated(par: &[M], lang: M) -> bool {
    let pc = lang.count_ones();
    for &e in par {
        if e.count_ones() < pc {
            return false;
        }
        if lang & !e == 0 {
            return true;
        }
    }
    false
}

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
const CACHE: usize = 1 << 14;
#[inline]
fn hash(v: M) -> u64 {
    use std::hash::Hasher;
    let mut h = Mix::default();
    h.write_u128(v);
    h.finish()
}
type MSet = HashSet<M, Build>;

#[derive(Clone, Copy)]
enum Prov {
    Digit(u8),
    Eps,
    Paren(u32),             // index at cost l-2, class ANY
    Star(u32),              // index at cost l-1, class ATOM
    Cat(u16, u8, u32, u32), // a, k, xi, yi
    Alt(u16, u32, u32),     // a, xi, yi
    AltEps(u32),            // index at cost l-1, class ANY
    Full,                   // injected: stands for every expression of the type
}

// phase 1: candidates of one job, without those already seen at their class
fn cat_job(p: &P, all: &All, st: &TypeState, l: usize, ty: usize, a: usize, k: usize) -> (Vec<(M, Prov)>, usize) {
    let n = p.n;
    let (i, j) = (ty / n, ty % n);
    let xs = &all[a][CAT][i * n + k];
    let ys = &all[l - a][ATOM][k * n + j];
    let mut out = vec![];
    let mut dead = 0usize;
    if xs.masks.is_empty() || ys.masks.is_empty() {
        return (out, dead);
    }
    let tab = &p.splits[ty][k];
    let xo = &p.xonly[ty][k];
    let mut local: MSet = MSet::default();
    let mut cache = vec![!0 as M; CACHE];
    // per y: rows[g] = factors reachable from g
    let ng = tab.len();
    let mut rows = vec![0 as M; ng];
    for (yi, &y) in ys.masks.iter().enumerate() {
        let mut base: M = p.always[ty][k] | p.dm[ty][l];
        for &(h, f) in &p.yonly[ty][k] {
            if y >> h & 1 == 1 {
                base |= 1 << f;
            }
        }
        for g in 0..ng {
            let mut r: M = xo[g];
            for &(h, f) in &tab[g] {
                if y >> h & 1 == 1 {
                    r |= 1 << f;
                }
            }
            rows[g] = r;
        }
        for (xi, &x) in xs.masks.iter().enumerate() {
            let mut r: M = base;
            let mut xx = x;
            while xx != 0 {
                let g = xx.trailing_zeros() as usize;
                xx &= xx - 1;
                r |= rows[g];
            }
            let slot = (hash(r) & (CACHE as u64 - 1)) as usize;
            if cache[slot] == r {
                continue;
            }
            if !st.seen[CAT].contains(&r) && !local.contains(&r) {
                if dominated(&st.pareto[CAT], r) {
                    dead += 1;
                    cache[slot] = r;
                } else {
                    local.insert(r);
                    out.push((r, Prov::Cat(a as u16, k as u8, xi as u32, yi as u32)));
                }
            }
        }
    }
    (out, dead)
}

fn alt_job(p: &P, all: &All, st: &TypeState, l: usize, ty: usize, a: usize) -> (Vec<(M, Prov)>, usize) {
    let xs = &all[a][ANY][ty];
    let ys = &all[l - 1 - a][CAT][ty];
    let mut out = vec![];
    let mut dead = 0usize;
    let mut local: MSet = MSet::default();
    let mut cache = vec![!0 as M; CACHE];
    for (xi, &x) in xs.masks.iter().enumerate() {
        for (yi, &y) in ys.masks.iter().enumerate() {
            let r = x | y | p.dm[ty][l];
            let slot = (hash(r) & (CACHE as u64 - 1)) as usize;
            if cache[slot] == r {
                continue;
            }
            if !st.seen[ANY].contains(&r) && !local.contains(&r) {
                if dominated(&st.pareto[ANY], r) {
                    dead += 1;
                    cache[slot] = r;
                } else {
                    local.insert(r);
                    out.push((r, Prov::Alt(a as u16, xi as u32, yi as u32)));
                }
            }
        }
    }
    (out, dead)
}

// phase 2: everything for one type.  Offers of one cost are taken largest
// first, so that an offer can only be dominated by the front or by an earlier
// offer; nothing ever leaves the front.  What a class rejects the next class
// rejects too, because every kept entry of a class is offered to the next.
fn work(p: &P, all: &All, st: &mut TypeState, l: usize, ty: usize, cats: Vec<(M, Prov)>, alts: Vec<(M, Prov)>) -> [Bucket; 3] {
    let n = p.n;
    let (i, j) = (ty / n, ty % n);
    let mut cur: [Bucket; 3] = Default::default();
    let d = p.dm[ty][l];
    let mut atoms: Vec<(M, Prov)> = vec![];
    if l == 1 {
        for d in 0..2 {
            if (2 * i + d) % n == j {
                atoms.push((p.digit[i][d] | p.dm[ty][l], Prov::Digit(d as u8)));
            }
        }
    }
    if l == 2 && i == j {
        atoms.push((p.eps[ty] | d, Prov::Eps));
    }
    if p.inject[ty] == l {
        atoms.push((if p.nf[ty] == 0 { 0 } else { (!0 as M) >> (128 - p.nf[ty]) }, Prov::Full));
    }
    if l >= 3 {
        let b = &all[l - 2][ANY][ty];
        for k in 0..b.masks.len() {
            atoms.push((b.masks[k] | d, Prov::Paren(k as u32)));
        }
    }
    if l >= 2 && i == j {
        let b = &all[l - 1][ATOM][ty];
        for k in 0..b.masks.len() {
            let x = b.masks[k];
            let mut s = p.eps[ty];
            loop {
                let s2 = s | catg(p, ty, i, s, x);
                if s2 == s {
                    break;
                }
                s = s2;
            }
            atoms.push((s | d, Prov::Star(k as u32)));
        }
    }
    let mut alts = alts;
    if l >= 2 && i == j {
        let b = &all[l - 1][ANY][ty];
        for k in 0..b.masks.len() {
            alts.push((b.masks[k] | p.eps[ty] | d, Prov::AltEps(k as u32)));
        }
    }
    let text = |pv: Prov| -> String {
        match pv {
            Prov::Digit(d) => d.to_string(),
            Prov::Eps => "()".to_string(),
            Prov::Full => format!("<{}{}>", i, j),
            Prov::Paren(k) => format!("({})", all[l - 2][ANY][ty].texts[k as usize]),
            Prov::Star(k) => format!("{}*", all[l - 1][ATOM][ty].texts[k as usize]),
            Prov::Cat(a, k, xi, yi) => {
                let xs = &all[a as usize][CAT][i * n + k as usize];
                let ys = &all[l - a as usize][ATOM][k as usize * n + j];
                format!("{}{}", xs.texts[xi as usize], ys.texts[yi as usize])
            }
            Prov::Alt(a, xi, yi) => {
                let xs = &all[a as usize][ANY][ty];
                let ys = &all[l - 1 - a as usize][CAT][ty];
                format!("{}|{}", xs.texts[xi as usize], ys.texts[yi as usize])
            }
            Prov::AltEps(k) => format!("{}|", all[l - 1][ANY][ty].texts[k as usize]),
        }
    };
    let mut offers = [atoms, cats, alts];
    let mut carry: Vec<(M, String)> = vec![];
    for c in 0..3 {
        let mut list: Vec<(M, Option<String>, Prov)> = carry.drain(..).map(|(m, t)| (m, Some(t), Prov::Eps)).collect();
        list.extend(offers[c].drain(..).map(|(m, pv)| (m, None, pv)));
        list.sort_by(|a, b| b.0.count_ones().cmp(&a.0.count_ones()).then(a.0.cmp(&b.0)));
        list.dedup_by_key(|x| x.0);
        let mut newp: Vec<M> = vec![];
        for (m, t, pv) in list {
            if !st.seen[c].insert(m) {
                continue;
            }
            if dominated(&st.pareto[c], m) || newp.iter().any(|&e| m & !e == 0) {
                continue;
            }
            let t = match t {
                Some(t) => t,
                None => text(pv),
            };
            newp.push(m);
            if c < 2 {
                carry.push((m, t.clone()));
            }
            cur[c].masks.push(m);
            cur[c].texts.push(t);
        }
        // merge, keeping the order by popcount
        let old = std::mem::take(&mut st.pareto[c]);
        let mut merged = Vec::with_capacity(old.len() + newp.len());
        let (mut x, mut y) = (0, 0);
        while x < old.len() || y < newp.len() {
            if y == newp.len() || (x < old.len() && old[x].count_ones() >= newp[y].count_ones()) {
                merged.push(old[x]);
                x += 1;
            } else {
                merged.push(newp[y]);
                y += 1;
            }
        }
        st.pareto[c] = merged;
    }
    cur
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let n: usize = args[1].parse().unwrap();
    let maxcost: usize = args[2].parse().unwrap();
    let threads: usize = args[3].parse().unwrap();
    // lines `T i bits` (bits may be `e` for the empty word) name the tracked
    // factors; all other lines are test words.  Without `T` lines every factor
    // of every test word is tracked.
    let text = std::fs::read_to_string(&args[4]).unwrap();
    let mut tests: Vec<Vec<u8>> = vec![];
    let mut tracked: Vec<(usize, Vec<u8>)> = vec![];
    let mut cutoff: HashMap<(usize, Vec<u8>), usize> = HashMap::new();
    let mut explicit = false;
    for line in text.lines() {
        let v: Vec<&str> = line.split_whitespace().collect();
        if v.is_empty() {
            continue;
        }
        if v[0] == "T" {
            explicit = true;
            let u: Vec<u8> = if v[2] == "e" { vec![] } else { v[2].bytes().map(|c| c - b'0').collect() };
            let i: usize = v[1].parse().unwrap();
            if v.len() > 3 {
                // `T i bits c`: from cost c on the factor counts as spelled
                cutoff.insert((i, u.clone()), v[3].parse().unwrap());
            }
            tracked.push((i, u));
        } else {
            tests.push(v[0].bytes().map(|c| c - b'0').collect());
        }
    }
    let run = |i: usize, u: &[u8]| -> usize { u.iter().fold(i, |s, d| (2 * s + *d as usize) % n) };
    for t in &tests {
        assert!(run(0, t) == 0, "test word not divisible");
    }
    if !explicit {
        for t in &tests {
            for a in 0..=t.len() {
                for b in a..=t.len() {
                    tracked.push((run(0, &t[..a]), t[a..b].to_vec()));
                }
            }
        }
    }
    // tracked typed factors
    let mut count = vec![0usize; n * n];
    let mut by_start: Vec<HashMap<Vec<u8>, (usize, usize)>> = vec![HashMap::new(); n]; // (i,u) -> (ty, local)
    for (i, u) in &tracked {
        let ty = i * n + run(*i, u);
        if !by_start[*i].contains_key(u) {
            by_start[*i].insert(u.clone(), (ty, count[ty]));
            count[ty] += 1;
        }
    }
    let maxf = *count.iter().max().unwrap();
    assert!(maxf <= 128, "more than 128 factors of one type: {}", maxf);
    let mut splits: Vec<Vec<Vec<Vec<(u8, u8)>>>> = (0..n * n)
        .map(|ty| (0..n).map(|k| vec![Vec::new(); count[(ty / n) * n + k]]).collect())
        .collect();
    let mut xonly: Vec<Vec<Vec<M>>> = (0..n * n).map(|ty| (0..n).map(|k| vec![0; count[(ty / n) * n + k]]).collect()).collect();
    let mut yonly: Vec<Vec<Vec<(u8, u8)>>> = vec![vec![Vec::new(); n]; n * n];
    let mut always: Vec<Vec<M>> = vec![vec![0; n]; n * n];
    for i in 0..n {
        for (u, &(ty, f)) in &by_start[i] {
            let mut s = i;
            for cut in 0..=u.len() {
                let g = by_start[i].get(&u[..cut]).map(|x| x.1);
                let h = by_start[s].get(&u[cut..]).map(|x| x.1);
                match (g, h) {
                    (Some(g), Some(h)) => splits[ty][s][g].push((h as u8, f as u8)),
                    (Some(g), None) => xonly[ty][s][g] |= 1 << f,
                    (None, Some(h)) => yonly[ty][s].push((h as u8, f as u8)),
                    (None, None) => always[ty][s] |= 1 << f,
                }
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
    // further arguments i,j,cost: from that cost on, type (i,j) is abstracted by its full mask
    let mut inject = vec![0usize; n * n];
    for a in &args[5..] {
        let v: Vec<usize> = a.split(',').map(|x| x.parse().unwrap()).collect();
        if v.len() == 1 {
            for ty in 1..n * n {
                inject[ty] = v[0];
            }
        } else {
            inject[v[0] * n + v[1]] = v[2];
        }
    }
    let mut dm: Vec<Vec<M>> = vec![vec![0; maxcost + 1]; n * n];
    for ((i, u), &c) in &cutoff {
        let (ty, f) = by_start[*i][u];
        for l in c..=maxcost {
            dm[ty][l] |= 1 << f;
        }
    }
    let p = P { n, nf: count, inject, eps, digit, splits, xonly, yonly, always, dm };
    let empty: [Vec<Bucket>; 3] = [vec![Bucket::default(); n * n], vec![Bucket::default(); n * n], vec![Bucket::default(); n * n]];
    let mut all: All = vec![empty.clone()];
    let states: Vec<std::sync::RwLock<TypeState>> = (0..n * n).map(|_| std::sync::RwLock::new(TypeState::default())).collect();
    let mut totals = [0usize; 3];
    for l in 1..=maxcost {
        // phase 1: candidate masks, in parallel over jobs (type, kind, a, k)
        let mut jobs: Vec<(usize, usize, usize, usize)> = vec![];
        for ty in 0..n * n {
            if p.inject[ty] != 0 && l >= p.inject[ty] {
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
        let deads = std::sync::atomic::AtomicUsize::new(0);
        let pairs = std::sync::atomic::AtomicUsize::new(0);
        let t0 = std::time::Instant::now();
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
                    {
                        let (i, j) = (ty / n, ty % n);
                        let np = if kind == 0 {
                            all[a][CAT][i * n + k].masks.len() * all[l - a][ATOM][k * n + j].masks.len()
                        } else {
                            all[a][ANY][ty].masks.len() * all[l - 1 - a][CAT][ty].masks.len()
                        };
                        pairs.fetch_add(np, std::sync::atomic::Ordering::Relaxed);
                    }
                    if kind == 0 {
                        let (r, d) = cat_job(&p, &all, &st, l, ty, a, k);
                        cands[ty].lock().unwrap().0.extend(r);
                        deads.fetch_add(d, std::sync::atomic::Ordering::Relaxed);
                    } else {
                        let (r, d) = alt_job(&p, &all, &st, l, ty, a);
                        cands[ty].lock().unwrap().1.extend(r);
                        deads.fetch_add(d, std::sync::atomic::Ordering::Relaxed);
                    }
                });
            }
        });
        let t1 = std::time::Instant::now();
        let ncand: usize = cands.iter().map(|c| { let g = c.lock().unwrap(); g.0.len() + g.1.len() }).sum();
        let ndead = deads.load(std::sync::atomic::Ordering::Relaxed);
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
        eprintln!("cost {}: phase1 {:.1}s phase2 {:.1}s survivors {} dominated {} pairs {}", l, (t1 - t0).as_secs_f64(), t1.elapsed().as_secs_f64(), ncand, ndead, pairs.load(std::sync::atomic::Ordering::Relaxed));
        if !hits.is_empty() {
            for h in hits {
                println!("HIT {}", h);
            }
            return;
        }
    }
    println!("NOHIT up to {}", maxcost);
}
