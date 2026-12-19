//! Minimum number of positions of a well-typed expression that generates every
//! walk of a given finite list (complete graph with loops, one letter per edge).
//! Same abstraction and dominance rule as `word_cover.py`, but compiled.
//!
//! An expression of type (a, b) is abstracted by the set of intervals of the
//! given walks that it generates.  Union is set union, concatenation is
//! composition of interval relations, star is reflexive-transitive closure
//! (applied automatically to loop types: stars cost no positions).  An entry is
//! dropped when another entry of the same type has no more positions and a
//! superset of intervals.  Any expression for a superset of the walk list
//! generates the list, so the answer is a lower bound for every such problem.
//!
//! stdin: maxwidth on the first line, then one walk per line as vertex numbers
//! (each walk at most 63 edges; all walks share their first and last vertex).

use std::collections::{BTreeMap, HashSet};
use std::io::{self, BufRead, Write};

type Ty = (u32, u32);

#[derive(Clone, Copy)]
enum Op {
    Atom,
    Cat(u32, u32),
    Alt(u32, u32),
}

struct Entry {
    width: u32,
    ty: Ty,
    op: Op,
    alive: bool,
}

struct Search {
    r: usize,
    vert: Vec<u32>,
    arena: Vec<u64>,
    ent: Vec<Entry>,
    store: BTreeMap<Ty, Vec<u32>>,
    bylen: Vec<BTreeMap<Ty, Vec<u32>>>,
    seen: BTreeMap<Ty, HashSet<u64>>,
    tmp: Vec<u64>,
}

fn compose(x: &[u64], y: &[u64], out: &mut [u64]) {
    for g in 0..x.len() {
        let mut r = x[g];
        let mut acc = 0u64;
        while r != 0 {
            let k = r.trailing_zeros() as usize;
            r &= r - 1;
            acc |= y[g + k] << k;
        }
        out[g] = acc;
    }
}

fn subset(x: &[u64], y: &[u64]) -> bool {
    x.iter().zip(y).all(|(a, b)| a & !b == 0)
}

fn hash(x: &[u64]) -> u64 {
    let mut h = 1469598103934665603u64;
    for &w in x {
        h ^= w;
        h = h.wrapping_mul(1099511628211);
        h ^= h >> 29;
    }
    h
}

impl Search {
    fn lang(&self, id: u32) -> &[u64] {
        let s = id as usize * self.r;
        &self.arena[s..s + self.r]
    }

    fn star(&mut self, x: &mut [u64], base: u32) {
        for g in 0..self.r {
            if self.vert[g] == base {
                x[g] |= 1;
            }
        }
        loop {
            compose(x, x, &mut self.tmp);
            let mut changed = false;
            for g in 0..self.r {
                let n = x[g] | self.tmp[g];
                if n != x[g] {
                    x[g] = n;
                    changed = true;
                }
            }
            if !changed {
                return;
            }
        }
    }

    fn add(&mut self, ty: Ty, w: u32, cand: &mut [u64], op: Op) {
        if cand.iter().all(|&v| v == 0) {
            return;
        }
        if ty.0 == ty.1 {
            self.star(cand, ty.0);
        }
        if !self.seen.entry(ty).or_default().insert(hash(cand)) {
            return;
        }
        let mut lst = self.store.remove(&ty).unwrap_or_default();
        if lst.iter().any(|&id| subset(cand, self.lang(id))) {
            self.store.insert(ty, lst);
            return;
        }
        let mut keep = Vec::with_capacity(lst.len() + 1);
        for id in lst.drain(..) {
            if self.ent[id as usize].width == w && subset(self.lang(id), cand) {
                self.ent[id as usize].alive = false;
            } else {
                keep.push(id);
            }
        }
        let id = self.ent.len() as u32;
        self.ent.push(Entry { width: w, ty, op, alive: true });
        self.arena.extend_from_slice(cand);
        keep.push(id);
        self.store.insert(ty, keep);
        self.bylen[w as usize].entry(ty).or_default().push(id);
    }

    fn text(&self, id: u32) -> String {
        let e = &self.ent[id as usize];
        let s = match e.op {
            Op::Atom => format!("{}{}", e.ty.0, e.ty.1),
            Op::Cat(l, r) => format!("{} {}", self.text(l), self.text(r)),
            Op::Alt(l, r) => format!("({} | {})", self.text(l), self.text(r)),
        };
        if e.ty.0 == e.ty.1 {
            format!("({})*", s)
        } else {
            s
        }
    }
}

fn main() {
    let stdin = io::stdin();
    let mut lines = stdin.lock().lines().map(|l| l.unwrap());
    let maxw: usize = lines.next().unwrap().trim().parse().unwrap();
    let mut vert: Vec<u32> = Vec::new();
    let mut spans: Vec<(usize, usize)> = Vec::new();
    for line in lines {
        let w: Vec<u32> = line.split_whitespace().map(|t| t.parse().unwrap()).collect();
        if w.len() < 2 {
            continue;
        }
        assert!(w.len() <= 64, "walk too long");
        spans.push((vert.len(), w.len() - 1));
        vert.extend(w);
    }
    let r = vert.len();
    let first = vert[spans[0].0];
    let last = vert[spans[0].0 + spans[0].1];
    let mut edges: BTreeMap<Ty, Vec<u64>> = BTreeMap::new();
    for &(s, n) in &spans {
        assert!(vert[s] == first && vert[s + n] == last);
        for g in s..s + n {
            edges.entry((vert[g], vert[g + 1])).or_insert_with(|| vec![0; r])[g] |= 2;
        }
    }
    println!("{} walks, {} vertex occurrences, {} edges", spans.len(), r, edges.len());
    let mut s = Search {
        r,
        vert,
        arena: Vec::new(),
        ent: Vec::new(),
        store: BTreeMap::new(),
        bylen: (0..=maxw).map(|_| BTreeMap::new()).collect(),
        seen: BTreeMap::new(),
        tmp: vec![0; r],
    };
    let mut cand = vec![0u64; r];
    let out = io::stdout();
    for w in 1..=maxw {
        if w == 1 {
            for (&ty, l) in &edges {
                cand.copy_from_slice(l);
                s.add(ty, 1, &mut cand, Op::Atom);
            }
        }
        for x in 1..w {
            // entries of width < w are never added during this level, so the
            // id lists can be snapshotted
            let left: Vec<(Ty, Vec<u32>)> = s.bylen[x].iter().map(|(k, v)| (*k, v.clone())).collect();
            let right: Vec<(Ty, Vec<u32>)> = s.bylen[w - x].iter().map(|(k, v)| (*k, v.clone())).collect();
            for (tx, xs) in &left {
                for (ty, ys) in &right {
                    if ty.0 != tx.1 {
                        continue;
                    }
                    for &ix in xs {
                        if !s.ent[ix as usize].alive {
                            continue;
                        }
                        for &iy in ys {
                            if !s.ent[iy as usize].alive {
                                continue;
                            }
                            compose(s.lang(ix), s.lang(iy), &mut cand);
                            s.add((tx.0, ty.1), w as u32, &mut cand, Op::Cat(ix, iy));
                        }
                    }
                }
            }
            if x <= w - x {
                for (tx, xs) in &left {
                    for (ty, ys) in &right {
                        if ty != tx {
                            continue;
                        }
                        for &ix in xs {
                            if !s.ent[ix as usize].alive {
                                continue;
                            }
                            for &iy in ys {
                                if !s.ent[iy as usize].alive {
                                    continue;
                                }
                                for g in 0..r {
                                    cand[g] = s.arena[ix as usize * r + g] | s.arena[iy as usize * r + g];
                                }
                                s.add(*tx, w as u32, &mut cand, Op::Alt(ix, iy));
                            }
                        }
                    }
                }
            }
        }
        let hit = s.store.get(&(first, last)).and_then(|lst| {
            lst.iter().copied().find(|&id| spans.iter().all(|&(g, n)| (s.lang(id)[g] >> n) & 1 == 1))
        });
        let kept: usize = s.store.values().map(|v| v.len()).sum();
        let mut o = out.lock();
        match hit {
            Some(id) => writeln!(o, "positions {}: kept {} HIT {}", w, kept, s.text(id)).unwrap(),
            None => writeln!(o, "positions {}: kept {}", w, kept).unwrap(),
        }
        o.flush().unwrap();
        if hit.is_some() {
            return;
        }
    }
    println!("no hit up to {}", maxw);
}
