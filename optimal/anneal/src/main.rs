// Simulated annealing over typed regular expressions for the language of all
// walks from a source i to a sink j through t intermediate vertices of the
// complete graph (every edge its own letter).
//
// A typed expression is a tree: Leaf, Cat(junction, l, r), Alt(l, r), Star(b).
// Types are pushed down from the root (i -> j): a leaf of type x -> y is the
// letter e_xy, so every word of every tree is a walk and only completeness has
// to be tested.  Size = number of leaves.  The elimination construction has
// 4^t leaves; the question is whether fewer are possible.
//
// usage: anneal t maxlen seed iterations [start=elim|random] [temp_high] [temp_low]

use std::collections::HashSet;

#[derive(Clone, Debug)]
enum Node {
    Leaf,
    Cat(u8, Box<Node>, Box<Node>),
    Alt(Box<Node>, Box<Node>),
    Star(Box<Node>),
}

struct Rng(u64);
impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: usize) -> usize {
        (self.next() % (n as u64)) as usize
    }
    fn unit(&mut self) -> f64 {
        (self.next() >> 11) as f64 / (1u64 << 53) as f64
    }
}

fn leaves(n: &Node) -> usize {
    match n {
        Node::Leaf => 1,
        Node::Cat(_, l, r) | Node::Alt(l, r) => leaves(l) + leaves(r),
        Node::Star(b) => leaves(b),
    }
}

fn count(n: &Node) -> usize {
    match n {
        Node::Leaf => 1,
        Node::Cat(_, l, r) | Node::Alt(l, r) => 1 + count(l) + count(r),
        Node::Star(b) => 1 + count(b),
    }
}

fn get_mut(n: &mut Node, k: usize) -> &mut Node {
    if k == 0 {
        return n;
    }
    match n {
        Node::Leaf => unreachable!(),
        Node::Cat(_, l, r) | Node::Alt(l, r) => {
            let cl = count(l);
            if k - 1 < cl {
                get_mut(l, k - 1)
            } else {
                get_mut(r, k - 1 - cl)
            }
        }
        Node::Star(b) => get_mut(b, k - 1),
    }
}

fn get(n: &Node, k: usize) -> &Node {
    if k == 0 {
        return n;
    }
    match n {
        Node::Leaf => unreachable!(),
        Node::Cat(_, l, r) | Node::Alt(l, r) => {
            let cl = count(l);
            if k - 1 < cl {
                get(l, k - 1)
            } else {
                get(r, k - 1 - cl)
            }
        }
        Node::Star(b) => get(b, k - 1),
    }
}

// Glushkov automaton.  Vertices: 0 = source, 1..=t intermediates, t+1 = sink.
struct Glu {
    letter: Vec<(u8, u8)>,
    follow: Vec<u128>,
    first: u128,
    last: u128,
}

fn build(n: &Node, x: u8, y: u8, g: &mut Glu) -> (bool, u128, u128) {
    match n {
        Node::Leaf => {
            let p = g.letter.len();
            g.letter.push((x, y));
            g.follow.push(0);
            (false, 1u128 << p, 1u128 << p)
        }
        Node::Cat(z, l, r) => {
            let (nl, fl, ll) = build(l, x, *z, g);
            let (nr, fr, lr) = build(r, *z, y, g);
            let mut m = ll;
            while m != 0 {
                let p = m.trailing_zeros() as usize;
                m &= m - 1;
                g.follow[p] |= fr;
            }
            (
                nl && nr,
                if nl { fl | fr } else { fl },
                if nr { ll | lr } else { lr },
            )
        }
        Node::Alt(l, r) => {
            let (nl, fl, ll) = build(l, x, y, g);
            let (nr, fr, lr) = build(r, x, y, g);
            (nl || nr, fl | fr, ll | lr)
        }
        Node::Star(b) => {
            if x != y {
                // a star needs a loop type; elsewhere it is read as its body
                return build(b, x, y, g);
            }
            let (_, fb, lb) = build(b, x, x, g);
            let mut m = lb;
            while m != 0 {
                let p = m.trailing_zeros() as usize;
                m &= m - 1;
                g.follow[p] |= fb;
            }
            (true, fb, lb)
        }
    }
}

struct Ctx {
    t: usize,
    maxlen: usize,
    below: Vec<u64>, // below[d] = number of walks that extend a prefix with d letters left (at least 1 more letter)
}

fn glushkov(n: &Node, t: usize) -> Option<Glu> {
    if leaves(n) > 120 {
        return None;
    }
    let mut g = Glu { letter: vec![], follow: vec![], first: 0, last: 0 };
    let (_, f, l) = build(n, 0, (t + 1) as u8, &mut g);
    g.first = f;
    g.last = l;
    Some(g)
}

fn masks(g: &Glu, t: usize) -> Vec<u128> {
    let w = t + 2;
    let mut m = vec![0u128; w * w];
    for (p, (x, y)) in g.letter.iter().enumerate() {
        m[*x as usize * w + *y as usize] |= 1u128 << p;
    }
    m
}

fn succ(g: &Glu, s: u128) -> u128 {
    let mut out = 0;
    let mut m = s;
    while m != 0 {
        let p = m.trailing_zeros() as usize;
        m &= m - 1;
        out |= g.follow[p];
    }
    out
}

// number of walks of at most maxlen letters that the expression misses
fn missing(c: &Ctx, g: &Glu, mk: &[u128], v: usize, avail: u128, left: usize) -> u64 {
    let w = c.t + 2;
    let mut miss = 0;
    // close the walk now
    let s = avail & mk[v * w + c.t + 1];
    if s & g.last == 0 {
        miss += 1;
    }
    if left > 1 {
        for y in 1..=c.t {
            let s = avail & mk[v * w + y];
            if s == 0 {
                miss += c.below[left - 1];
            } else {
                miss += missing(c, g, mk, y, succ(g, s), left - 1);
            }
        }
    }
    miss
}

fn exact_complete(c: &Ctx, g: &Glu, mk: &[u128]) -> bool {
    let w = c.t + 2;
    let mut seen: HashSet<(usize, u128)> = HashSet::new();
    let mut stack = vec![(0usize, g.first)];
    seen.insert((0, g.first));
    while let Some((v, avail)) = stack.pop() {
        if (avail & mk[v * w + c.t + 1]) & g.last == 0 {
            return false;
        }
        for y in 1..=c.t {
            let s = avail & mk[v * w + y];
            if s == 0 {
                return false;
            }
            let nx = (y, succ(g, s));
            if seen.insert(nx) {
                stack.push(nx);
            }
        }
    }
    true
}

// state elimination: block from x to y through the vertices in `inner`
fn elim(inner: &[u8]) -> Node {
    match inner.split_last() {
        None => Node::Leaf,
        Some((c, rest)) => {
            let a = elim(rest);
            Node::Alt(
                Box::new(a.clone()),
                Box::new(Node::Cat(
                    *c,
                    Box::new(a.clone()),
                    Box::new(Node::Cat(*c, Box::new(Node::Star(Box::new(a.clone()))), Box::new(a))),
                )),
            )
        }
    }
}

fn random_tree(rng: &mut Rng, t: usize, depth: usize) -> Node {
    if depth == 0 || rng.below(4) == 0 {
        return Node::Leaf;
    }
    match rng.below(5) {
        0 | 1 => Node::Cat(
            1 + rng.below(t) as u8,
            Box::new(random_tree(rng, t, depth - 1)),
            Box::new(random_tree(rng, t, depth - 1)),
        ),
        2 | 3 => Node::Alt(Box::new(random_tree(rng, t, depth - 1)), Box::new(random_tree(rng, t, depth - 1))),
        _ => Node::Star(Box::new(random_tree(rng, t, depth - 1))),
    }
}

fn mutate(rng: &mut Rng, tree: &mut Node, t: usize) {
    let n = count(tree);
    let k = rng.below(n);
    let donor = get(tree, rng.below(n)).clone();
    let z = 1 + rng.below(t) as u8;
    let small = random_tree(rng, t, 2);
    let target = get_mut(tree, k);
    let old = std::mem::replace(target, Node::Leaf);
    *target = match rng.below(12) {
        0 => Node::Leaf,
        1 => Node::Alt(Box::new(old), Box::new(small)),
        2 => Node::Cat(z, Box::new(old), Box::new(small)),
        3 => Node::Cat(z, Box::new(small), Box::new(old)),
        4 => Node::Star(Box::new(old)),
        5 => match old {
            Node::Cat(_, l, _) | Node::Alt(l, _) => *l,
            Node::Star(b) => *b,
            o => o,
        },
        6 => match old {
            Node::Cat(_, _, r) | Node::Alt(_, r) => *r,
            Node::Star(b) => *b,
            o => o,
        },
        7 => match old {
            Node::Cat(_, l, r) => Node::Cat(z, l, r),
            o => o,
        },
        8 => match old {
            Node::Cat(c, l, r) => Node::Alt(Box::new(Node::Cat(c, l, r)), Box::new(donor)),
            o => Node::Alt(Box::new(o), Box::new(donor)),
        },
        9 => donor,
        10 => match old {
            Node::Alt(l, r) => Node::Cat(z, l, r),
            Node::Cat(_, l, r) => Node::Alt(l, r),
            o => o,
        },
        _ => small,
    };
}

fn show(n: &Node, x: u8, y: u8, out: &mut String) {
    match n {
        Node::Leaf => out.push_str(&format!("{}{}", x, y)),
        Node::Cat(z, l, r) => {
            show(l, x, *z, out);
            out.push(' ');
            show(r, *z, y, out);
        }
        Node::Alt(l, r) => {
            out.push('(');
            show(l, x, y, out);
            out.push_str(" | ");
            show(r, x, y, out);
            out.push(')');
        }
        Node::Star(b) => {
            if x != y {
                show(b, x, y, out);
            } else {
                out.push('(');
                show(b, x, x, out);
                out.push_str(")*");
            }
        }
    }
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let t: usize = args[1].parse().unwrap();
    let maxlen: usize = args[2].parse().unwrap();
    let seed: u64 = args[3].parse().unwrap();
    let iters: u64 = args[4].parse().unwrap();
    let start = args.get(5).map(|s| s.as_str()).unwrap_or("elim");
    let mut rng = Rng(seed.wrapping_mul(0x9E3779B97F4A7C15) | 1);
    let mut below = vec![0u64; maxlen + 1];
    for d in 1..=maxlen {
        // walks continuing with d letters left: close now (1) or step and continue
        below[d] = 1 + if d > 1 { t as u64 * below[d - 1] } else { 0 };
    }
    let c = Ctx { t, maxlen, below };
    let inner: Vec<u8> = (1..=t as u8).collect();
    let mut cur = if start == "elim" { elim(&inner) } else { random_tree(&mut rng, t, 4) };
    let weight = 3.0f64;
    let thi: f64 = args.get(6).map(|s| s.parse().unwrap()).unwrap_or(1.5);
    let tlo: f64 = args.get(7).map(|s| s.parse().unwrap()).unwrap_or(0.15);
    let energy = |n: &Node| -> (f64, u64, usize) {
        match glushkov(n, t) {
            None => (1e18, u64::MAX, 999),
            Some(g) => {
                let mk = masks(&g, t);
                let m = missing(&c, &g, &mk, 0, g.first, c.maxlen);
                let l = leaves(n);
                (weight * m as f64 + l as f64, m, l)
            }
        }
    };
    let (mut e, mut m, mut l) = energy(&cur);
    let mut best = 999usize;
    println!("start: leaves {} missing {}", l, m);
    for it in 0..iters {
        let temp = thi * (1.0 - it as f64 / iters as f64) + tlo;
        let mut cand = cur.clone();
        let moves = 1 + rng.below(2);
        for _ in 0..moves {
            mutate(&mut rng, &mut cand, t);
        }
        let (e2, m2, l2) = energy(&cand);
        if e2 <= e || rng.unit() < ((e - e2) / temp).exp() {
            cur = cand;
            e = e2;
            m = m2;
            l = l2;
            if m == 0 && l < best {
                let g = glushkov(&cur, t).unwrap();
                let mk = masks(&g, t);
                if exact_complete(&c, &g, &mk) {
                    best = l;
                    let mut s = String::new();
                    show(&cur, 0, (t + 1) as u8, &mut s);
                    println!("it {} complete with {} leaves: {}", it, l, s);
                }
            }
        }
        if it % 2_000_000 == 0 {
            println!("it {} leaves {} missing {} best {}", it, l, m, best);
        }
    }
    println!("done: best {}", best);
}
