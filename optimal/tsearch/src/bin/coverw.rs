// Base cases for the doubling argument (see LOWER_BOUNDS.md).
//
// Complete digraph with loops on k vertices, one letter per edge.  Given a
// walk w (a sequence of vertices), find the least number of positions of a
// typed expression that covers w, i.e. has a word with w as a factor.
// Letters cost 1 and a star costs `starcost`; union, concatenation and the
// empty word are free (this is the weight the Lean proof counts).
//
// A typed expression of type (i, j) is abstracted by four sets of intervals
// [a, b] of w:
//   X: the interval is a word of the expression,
//   S: it is a suffix of a word,   P: it is a prefix of a word,
//   I: it is a factor of a word.
// These compose exactly under concatenation, union and star, so the search
// with dominance (cost no larger, all four sets no smaller) is exact.
//
// usage: coverw k maxcost walk starcost     (walk as digits, e.g. 0120)

type Row = u128;

#[derive(Clone, PartialEq, Eq, Hash)]
struct Val {
    x: Vec<Row>,
    s: Vec<Row>,
    p: Vec<Row>,
    i: Vec<Row>,
}

fn comp(a: &[Row], b: &[Row]) -> Vec<Row> {
    let n = a.len();
    let mut r = vec![0; n];
    for u in 0..n {
        let mut m = a[u];
        let mut acc = 0;
        while m != 0 {
            let v = m.trailing_zeros() as usize;
            m &= m - 1;
            acc |= b[v];
        }
        r[u] = acc;
    }
    r
}

fn or(a: &[Row], b: &[Row]) -> Vec<Row> {
    a.iter().zip(b).map(|(x, y)| x | y).collect()
}

fn sub(a: &[Row], b: &[Row]) -> bool {
    a.iter().zip(b).all(|(x, y)| x & !y == 0)
}

impl Val {
    fn le(&self, o: &Val) -> bool {
        sub(&self.i, &o.i) && sub(&self.x, &o.x) && sub(&self.s, &o.s) && sub(&self.p, &o.p)
    }
    fn cat(&self, o: &Val) -> Val {
        Val {
            x: comp(&self.x, &o.x),
            s: or(&o.s, &comp(&self.s, &o.x)),
            p: or(&self.p, &comp(&self.x, &o.p)),
            i: or(&or(&self.i, &o.i), &comp(&self.s, &o.p)),
        }
    }
    fn alt(&self, o: &Val) -> Val {
        Val { x: or(&self.x, &o.x), s: or(&self.s, &o.s), p: or(&self.p, &o.p), i: or(&self.i, &o.i) }
    }
    // star at a vertex whose empty intervals are `eps`
    fn star(&self, eps: &[Row]) -> Val {
        let mut xs = eps.to_vec();
        loop {
            let nx = or(&xs, &comp(&xs, &self.x));
            if nx == xs {
                break;
            }
            xs = nx;
        }
        let s = comp(&self.s, &xs);
        let p = comp(&xs, &self.p);
        let i = or(&self.i, &comp(&s, &self.p));
        Val { x: xs, s: or(&s, eps), p: or(&p, eps), i: or(&or(&i, &comp(&self.s, &p)), &or(&s, &p)) }
    }
}

struct Entry {
    cost: usize,
    v: Val,
    text: String,
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let k: usize = args[1].parse().unwrap();
    let maxcost: usize = args[2].parse().unwrap();
    let w: Vec<usize> = args[3].bytes().map(|c| (c - b'0') as usize).collect();
    let starcost: usize = args[4].parse().unwrap();
    let n = w.len(); // positions 0..n-1 of the vertex sequence
    assert!(n <= 128);
    let full: Row = 1 << (n - 1);
    // empty intervals at a vertex
    let eps: Vec<Vec<Row>> = (0..k).map(|v| (0..n).map(|a| if w[a] == v { 1 << a } else { 0 }).collect()).collect();
    let mut tab: Vec<Vec<Entry>> = (0..k * k).map(|_| vec![]).collect();
    let mut by_cost: Vec<Vec<Vec<usize>>> = vec![vec![vec![]; k * k]];
    let mut best: Option<String> = None;
    for c in 1..=maxcost {
        let mut cand: Vec<Vec<(Val, String)>> = (0..k * k).map(|_| vec![]).collect();
        if c == 1 {
            for i in 0..k {
                for j in 0..k {
                    let x: Vec<Row> = (0..n).map(|a| if a + 1 < n && w[a] == i && w[a + 1] == j { 1 << (a + 1) } else { 0 }).collect();
                    let v = Val { s: or(&x, &eps[j]), p: or(&x, &eps[i]), i: x.clone(), x };
                    cand[i * k + j].push((v, format!("{}{}", i, j)));
                }
            }
        }
        for a in 1..c {
            let b = c - a;
            for i in 0..k {
                for j in 0..k {
                    for m in 0..k {
                        for &e in &by_cost[a][i * k + m] {
                            for &f in &by_cost[b][m * k + j] {
                                let (x, y) = (&tab[i * k + m][e], &tab[m * k + j][f]);
                                cand[i * k + j].push((x.v.cat(&y.v), format!("{} {}", x.text, y.text)));
                            }
                        }
                    }
                    if a <= b {
                        for &e in &by_cost[a][i * k + j] {
                            for &f in &by_cost[b][i * k + j] {
                                if a == b && f <= e {
                                    continue;
                                }
                                let (x, y) = (&tab[i * k + j][e], &tab[i * k + j][f]);
                                cand[i * k + j].push((x.v.alt(&y.v), format!("({}|{})", x.text, y.text)));
                            }
                        }
                    }
                }
            }
        }
        let mut level = vec![vec![]; k * k];
        let mut kept = 0;
        for ty in 0..k * k {
            let (i, j) = (ty / k, ty % k);
            let mut list = std::mem::take(&mut cand[ty]);
            if i == j {
                let e = Val { x: eps[i].clone(), s: eps[i].clone(), p: eps[i].clone(), i: vec![0; n] };
                // the empty word is free: offer each body with it
                let opts: Vec<(Val, String)> = list.iter().map(|(v, t)| (v.alt(&e), format!("({})?", t))).collect();
                list.extend(opts);
                // stars of the bodies that are `starcost` cheaper
                if c > starcost {
                    let stars: Vec<(Val, String)> = by_cost[c - starcost][ty]
                        .iter()
                        .map(|&x| (tab[ty][x].v.star(&eps[i]), format!("({})*", tab[ty][x].text)))
                        .collect();
                    list.extend(stars);
                } else if starcost == 0 {
                    unreachable!();
                }
            }
            // largest first, so that an offer is only dominated by the table or an earlier offer
            let size = |v: &Val| -> u32 { v.x.iter().chain(&v.s).chain(&v.p).chain(&v.i).map(|r| r.count_ones()).sum() };
            list.sort_by_key(|(v, _)| std::cmp::Reverse(size(v)));
            for (v, t) in list {
                if tab[ty].iter().any(|e| v.le(&e.v)) {
                    continue;
                }
                if v.i[0] & full != 0 && best.is_none() {
                    best = Some(t.clone());
                }
                level[ty].push(tab[ty].len());
                tab[ty].push(Entry { cost: c, v, text: t });
                kept += 1;
            }
        }
        by_cost.push(level);
        let total: usize = tab.iter().map(|t| t.len()).sum();
        println!("cost {}: new {} total {}", c, kept, total);
        if let Some(t) = &best {
            println!("HIT {}", t);
            return;
        }
    }
    println!("NOHIT up to {}", maxcost);
}
