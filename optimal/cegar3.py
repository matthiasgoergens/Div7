"""Lazy counterexample-guided lower-bound search for binary divisibility by n,
with cost-dependent tracking.

The abstraction of tsearch/factors: a subexpression of type (i, j) and cost c
is abstracted by a set of factors of the test words.  Every tracked factor u
of a type has a cut-off cost; an expression of that type whose cost is at
least the cut-off counts as spelling u.  Whatever the cut-offs are, this is an
over-approximation, so "no expression of cost at most K covers all test
words" remains a proof that every correct expression costs more than K.

Refinement.  When the search returns an expression that is not correct, take
a test word w it does not match (a new shortest one if it matches all current
test words).  The abstraction claims w at the root; walk down: wherever the
abstraction claims a factor at a node that the node does not really spell,
either the claim comes from the cut-off (raise the cut-off just above the cost
of the node) or from the parts (descend).  Repeat until the abstraction of
the expression no longer has w.

usage: uv run --no-project python cegar3.py n maxcost statefile [threads] [injectfile]

The state file holds the test words and lines `T i bits cutoff` (bits is `e`
for the empty word); it is what factors reads.
"""
import os
import subprocess
import sys
import time

from cegar import BIN, missing, read_inject

N = 7
INF = 10 ** 6


def run(i, u):
    for c in u:
        i = (2 * i + int(c)) % N
    return i


class Node:
    __slots__ = ("kind", "a", "b", "d", "i", "j", "cost", "A", "base", "al")

    def __init__(self, kind, a=None, b=None, d=None):
        self.kind, self.a, self.b, self.d = kind, a, b, d


def parse(s):
    pos = 0

    def alt():
        nonlocal pos
        x = cat()
        while pos < len(s) and s[pos] == "|":
            pos += 1
            x = Node("alt", x, cat())
        return x

    def cat():
        nonlocal pos
        x = None
        while pos < len(s) and s[pos] not in "|)":
            y = post()
            x = y if x is None else Node("cat", x, y)
        return x if x is not None else Node("eps")

    def post():
        nonlocal pos
        x = atom()
        while pos < len(s) and s[pos] == "*":
            pos += 1
            x = Node("star", x)
        return x

    def atom():
        nonlocal pos
        c = s[pos]
        if c in "01":
            pos += 1
            return Node("lit", d=c)
        if c == "(":
            pos += 1
            r = Node("paren", alt())
            assert s[pos] == ")"
            pos += 1
            return r
        if c == "<":
            x = Node("X", d=(int(s[pos + 1]), int(s[pos + 2])))
            pos += 4
            return x
        raise ValueError((s, pos))

    r = alt()
    assert pos == len(s)
    return r


def settype(x, i, inject):
    """entry and exit residues and the cost of every node"""
    x.i = i
    k = x.kind
    if k == "lit":
        x.j = (2 * i + int(x.d)) % N
        x.cost = 1
    elif k == "eps":
        x.j = i
        x.cost = 0
    elif k == "X":
        assert x.d[0] == i
        x.j = x.d[1]
        x.cost = inject[x.d]
    elif k == "cat":
        settype(x.a, i, inject)
        settype(x.b, x.a.j, inject)
        x.j = x.b.j
        x.cost = x.a.cost + x.b.cost
    elif k == "alt":
        settype(x.a, i, inject)
        settype(x.b, i, inject)
        x.j = x.a.j if x.a.kind != "eps" else x.b.j
        assert x.a.j == x.j or x.a.kind == "eps"
        assert x.b.j == x.j or x.b.kind == "eps"
        x.cost = x.a.cost + x.b.cost + 1
    elif k == "paren":
        settype(x.a, i, inject)
        x.j = x.a.j
        x.cost = x.a.cost + 2
    else:
        settype(x.a, i, inject)
        assert x.a.j == i
        x.j = i
        x.cost = x.a.cost + 1


class World:
    def __init__(self, tests, cut):
        self.tests = list(tests)
        self.cut = dict(cut)  # (i, u) -> cut-off cost; absent: not tracked
        self.fact = [set() for _ in range(N)]
        for t in self.tests:
            self.addfact(t)
        self.index()

    def index(self):
        self.bytype = {}
        for (i, u) in self.cut:
            self.bytype.setdefault((i, run(i, u)), []).append(u)

    def addfact(self, t):
        for a in range(len(t) + 1):
            i = run(0, t[:a])
            for b in range(a, len(t) + 1):
                self.fact[i].add(t[a:b])

    # what the node really spells, among the factors that start at its entry residue
    def true(self, x):
        k = x.kind
        F = self.fact[x.i]
        if k == "lit":
            x.A = {x.d} & F
        elif k == "eps":
            x.A = {""}
        elif k == "X":
            x.A = {u for u in F if run(x.i, u) == x.j}
        elif k == "alt":
            self.true(x.a)
            self.true(x.b)
            x.A = x.a.A | x.b.A
        elif k == "paren":
            self.true(x.a)
            x.A = x.a.A
        elif k == "cat":
            self.true(x.a)
            self.true(x.b)
            x.A = {u + v for u in x.a.A for v in x.b.A if u + v in F}
        else:
            self.true(x.a)
            S = {""}
            todo = [""]
            while todo:
                u = todo.pop()
                for v in x.a.A:
                    if u + v in F and u + v not in S:
                        S.add(u + v)
                        todo.append(u + v)
            x.A = S

    def tracked_of(self, i, j):
        return self.bytype.get((i, j), ())

    def dont(self, i, j, cost):
        return {u for u in self.tracked_of(i, j) if self.cut[(i, u)] <= cost}

    def ok(self, i, u, S):
        """the abstraction accepts u at a part whose abstract value is S"""
        return (i, u) not in self.cut or u in S

    # base: what the abstraction derives from the parts; al: with the cut-offs of the node's own cost
    def alpha(self, x):
        k = x.kind
        T = self.cut
        if k == "lit":
            x.base = {x.d} if (x.i, x.d) in T else set()
        elif k == "eps":
            x.base = {""} if (x.i, "") in T else set()
            x.al = x.base
            return
        elif k == "X":
            x.base = set(self.tracked_of(x.i, x.j))
        elif k == "alt":
            self.alpha(x.a)
            self.alpha(x.b)
            x.base = (x.a.al | x.b.al) & set(self.tracked_of(x.i, x.j))
        elif k == "paren":
            self.alpha(x.a)
            x.base = set(x.a.al)
        elif k == "cat":
            self.alpha(x.a)
            self.alpha(x.b)
            m = x.a.j
            x.base = set()
            for f in self.tracked_of(x.i, x.j):
                for c in range(len(f) + 1):
                    if run(x.i, f[:c]) == m and self.ok(x.i, f[:c], x.a.al) and self.ok(m, f[c:], x.b.al):
                        x.base.add(f)
                        break
        else:
            self.alpha(x.a)
            S = {""} if (x.i, "") in T else set()
            cand = self.tracked_of(x.i, x.i)
            changed = True
            while changed:
                changed = False
                for f in cand:
                    if f in S:
                        continue
                    for c in range(len(f) + 1):
                        if run(x.i, f[:c]) == x.i and self.ok(x.i, f[:c], S) and self.ok(x.i, f[c:], x.a.al):
                            S.add(f)
                            changed = True
                            break
            x.base = S
        x.al = x.base | self.dont(x.i, x.j, x.cost)

    def blame(self, x, f, new, seen):
        """f is tracked, in x.al, not in x.A: collect cut-offs to raise"""
        key = (id(x), f)
        if key in seen:
            return
        seen.add(key)
        k = x.kind
        if self.cut[(x.i, f)] <= x.cost:
            new[(x.i, f)] = max(new.get((x.i, f), 0), x.cost + 1)
        if f not in x.base:
            return
        assert k not in ("lit", "eps", "X"), (k, f)
        if k == "paren":
            self.blame(x.a, f, new, seen)
            return
        if k == "alt":
            for c in (x.a, x.b):
                if f in c.al:
                    self.blame(c, f, new, seen)
            return
        if k == "cat":
            m = x.a.j
            for c in range(len(f) + 1):
                u, v = f[:c], f[c:]
                if run(x.i, u) != m or not (self.ok(x.i, u, x.a.al) and self.ok(m, v, x.b.al)):
                    continue
                self.pick(x.a, x.i, u, x.b, m, v, new, seen)
            return
        # star: f = u v with u spelled by the star and v by the body, v not empty.
        # The star's own value during the iteration is its base.
        for c in range(len(f)):
            u, v = f[:c], f[c:]
            if run(x.i, u) != x.i or not (self.ok(x.i, u, x.base) and self.ok(x.i, v, x.a.al)):
                continue
            self.pick(x, x.i, u, x.a, x.i, v, new, seen, star=True)

    def pick(self, xa, ia, u, xb, ib, v, new, seen, star=False):
        """the abstraction accepts u at xa and v at xb, but not both are really spelled"""
        sides = []
        if u not in xa.A:
            sides.append((xa, ia, u, star))
        if v not in xb.A:
            sides.append((xb, ib, v, False))
        assert sides, (u, v)

        def live(s):
            node, i, w, inner = s
            return (i, w) in self.cut and (inner or self.cut[(i, w)] > node.cost)

        # a side whose factor is tracked at that cost needs no change here; otherwise the shorter word
        node, i, w, inner = min(sides, key=lambda s: (not live(s), len(s[2])))
        if (i, w) in self.cut:
            if inner:
                # inside the iteration of a star the cut-off of the star itself plays no part
                self.blame_star_inner(node, w, new, seen)
            else:
                self.blame(node, w, new, seen)
        else:
            new[(i, w)] = max(new.get((i, w), 0), node.cost + 1)

    def blame_star_inner(self, x, f, new, seen):
        key = (id(x), f, "inner")
        if key in seen:
            return
        seen.add(key)
        for c in range(len(f)):
            u, v = f[:c], f[c:]
            if run(x.i, u) != x.i or not (self.ok(x.i, u, x.base) and self.ok(x.i, v, x.a.al)):
                continue
            self.pick(x, x.i, u, x.a, x.i, v, new, seen, star=True)

    def refute(self, root, w):
        """raise cut-offs until the abstraction of root no longer has the test word w"""
        changes = 0
        if self.cut.get((0, w)) != INF:
            self.cut[(0, w)] = INF
            self.index()
        while True:
            self.alpha(root)
            if w not in root.al:
                return changes
            new = {}
            self.blame(root, w, new, set())
            new = {k: c for k, c in new.items() if c > self.cut.get(k, 0)}
            assert new, "no progress"
            self.cut.update(new)
            self.index()
            changes += len(new)


def write_state(path, world):
    with open(path, "w") as f:
        for t in world.tests:
            f.write(t + "\n")
        for (i, u), c in sorted(world.cut.items(), key=lambda t: (t[0][0], len(t[0][1]), t[0][1])):
            f.write("T %d %s%s\n" % (i, u if u else "e", "" if c >= INF else " %d" % c))


def read_state(path):
    tests, cut = [], {}
    for l in open(path):
        v = l.split()
        if not v:
            continue
        if v[0] == "T":
            cut[(int(v[1]), "" if v[2] == "e" else v[2])] = int(v[3]) if len(v) > 3 else INF
        else:
            tests.append(v[0])
    return tests, cut


def main():
    global N
    N = int(sys.argv[1])
    maxcost = int(sys.argv[2])
    statefile = sys.argv[3]
    threads = sys.argv[4] if len(sys.argv) > 4 else "8"
    injectfile = sys.argv[5] if len(sys.argv) > 5 else None
    inject = read_inject(injectfile, N)
    if os.path.exists(statefile):
        tests, cut = read_state(statefile)
    else:
        tests = [format(v, "0%db" % l) for l in range(1, 4) for v in range(0, 1 << l, N)]
        cut = {(0, t): INF for t in tests}
    world = World(tests, cut)
    rnd = 0
    while True:
        rnd += 1
        write_state(statefile, world)
        if injectfile:
            with open(injectfile, "w") as f:
                for (i, j), c in sorted(inject.items()):
                    f.write(f"{i} {j} {c}\n")
        extra = [f"{i},{j},{c}" for (i, j), c in sorted(inject.items())]
        t0 = time.time()
        res = subprocess.run(["nice", BIN, str(N), str(maxcost), threads, statefile] + extra, capture_output=True, text=True)
        secs = time.time() - t0
        with open(statefile + ".err", "w") as f:
            f.write(res.stderr)
        lines = res.stdout.strip().split("\n")
        hits = [l[4:] for l in lines if l.startswith("HIT ")]
        costs = [l for l in lines if l.startswith("cost ")]
        if not costs:
            print(res.stdout, res.stderr)
            return
        if not hits:
            print(f"round {rnd}: tests {len(world.tests)} tracked {len(world.cut)}: {costs[-1]}; {secs:.0f}s; NO HIT up to {maxcost}", flush=True)
            return
        cost = int(costs[-1].split()[1].rstrip(":"))
        newtests = changes = 0
        good, raised = [], []
        for h in hits:
            root = parse(h)
            settype(root, 0, inject)
            world.true(root)
            miss = [t for t in world.tests if t not in root.A]
            if miss:
                w = min(miss, key=len)
            else:
                ms, exact = missing(h, N, 1)
                if not ms:
                    if "<" not in h:
                        good.append((h, exact))
                        continue
                    used = [(int(h[k + 1]), int(h[k + 2])) for k in range(len(h)) if h[k] == "<"]
                    rest = cost - sum(inject[t] for t in used)
                    for t in set(used):
                        c = maxcost + 1 - rest if len(used) == 1 else inject[t] + 1
                        if c > inject[t]:
                            inject[t] = c
                            raised.append((t, c))
                    continue
                w = ms[0]
                world.tests.append(w)
                world.addfact(w)
                world.true(root)
                newtests += 1
            changes += world.refute(root, w)
        print(f"round {rnd}: tests {len(world.tests)} tracked {len(world.cut)}: {costs[-1]}; {secs:.0f}s; hit cost {cost}, {len(hits)} hits, {newtests} new tests, {changes} changes, raised {raised}", flush=True)
        print("   ", hits[0], flush=True)
        if good:
            write_state(statefile, world)
            print("CANDIDATES (correct expressions, exact check unless marked):")
            for g, exact in good:
                print(len(g), g, "" if exact else "(check gave up)")
            return
        assert newtests or changes or raised, "no progress"


if __name__ == "__main__":
    main()
