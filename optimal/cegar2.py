"""Lazy counterexample-guided lower-bound search for binary divisibility by n.

Like cegar.py, but the abstraction tracks only chosen factors of the test
words.  A factor that is not tracked counts as spelled by every expression of
its type, which is sound.  When the search (tsearch/factors) returns an
expression that is not correct, a test word w it does not match is chosen (a
new shortest one if it matches all current test words), and factors are added
to the tracked set until the abstraction itself shows that the expression
does not spell w: walk down the expression, and wherever the abstraction
claims a factor that the subexpression does not really spell, either descend
(if the factor is tracked) or start tracking it.

usage: uv run --no-project python cegar2.py n maxcost statefile [threads] [injectfile]

The state file holds the test words and lines `T i bits` for the tracked
factors (bits is `e` for the empty word); it is what factors reads.
"""
import os
import subprocess
import sys

from cegar import BIN, missing, read_inject

N = 7


def run(i, u):
    for c in u:
        i = (2 * i + int(c)) % N
    return i


# ---------------------------------------------------------------- expressions

class Node:
    __slots__ = ("kind", "a", "b", "d", "i", "j", "A", "al")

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
            r = alt()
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


def settype(x, i):
    """entry and exit residues of every node"""
    x.i = i
    k = x.kind
    if k == "lit":
        x.j = (2 * i + int(x.d)) % N
    elif k == "eps":
        x.j = i
    elif k == "X":
        assert x.d[0] == i
        x.j = x.d[1]
    elif k == "cat":
        settype(x.a, i)
        settype(x.b, x.a.j)
        x.j = x.b.j
    elif k == "alt":
        settype(x.a, i)
        settype(x.b, i)
        x.j = x.a.j if x.a.kind != "eps" else x.b.j
        assert x.a.j == x.j or x.a.kind == "eps"
        assert x.b.j == x.j or x.b.kind == "eps"
    else:
        settype(x.a, i)
        assert x.a.j == i
        x.j = i


class World:
    def __init__(self, tests, tracked):
        self.tests = list(tests)
        self.T = set(tracked)  # (i, u)
        self.fact = [set() for _ in range(N)]
        for t in self.tests:
            self.addfact(t)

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
        return [u for (a, u) in self.T if a == i and run(i, u) == j]

    def ok(self, i, u, S):
        """the abstraction accepts u at a part whose abstract value is S"""
        return (i, u) not in self.T or u in S

    # the abstract value: tracked factors of the node's type that it may spell
    def alpha(self, x):
        k = x.kind
        if k == "lit":
            x.al = {x.d} if (x.i, x.d) in self.T else set()
        elif k == "eps":
            x.al = {""} if (x.i, "") in self.T else set()
        elif k == "X":
            x.al = set(self.tracked_of(x.i, x.j))
        elif k == "alt":
            self.alpha(x.a)
            self.alpha(x.b)
            x.al = (x.a.al | x.b.al) & set(self.tracked_of(x.i, x.j))
            # an empty branch has type (i, i) only
        elif k == "cat":
            self.alpha(x.a)
            self.alpha(x.b)
            m = x.a.j
            x.al = set()
            for f in self.tracked_of(x.i, x.j):
                for c in range(len(f) + 1):
                    if run(x.i, f[:c]) == m and self.ok(x.i, f[:c], x.a.al) and self.ok(m, f[c:], x.b.al):
                        x.al.add(f)
                        break
        else:
            self.alpha(x.a)
            S = {""} if (x.i, "") in self.T else set()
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
            x.al = S

    def blame(self, x, f, new, seen):
        """f is tracked, in x.al, not in x.A: collect factors to track"""
        key = (id(x), f)
        if key in seen:
            return
        seen.add(key)
        k = x.kind
        assert k not in ("lit", "eps", "X"), (k, f)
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
        # star: f = u v with u spelled by the star and v by the body, v not empty
        for c in range(len(f)):
            u, v = f[:c], f[c:]
            if run(x.i, u) != x.i or not (self.ok(x.i, u, x.al) and self.ok(x.i, v, x.a.al)):
                continue
            self.pick(x, x.i, u, x.a, x.i, v, new, seen)

    def pick(self, xa, ia, u, xb, ib, v, new, seen):
        """the abstraction accepts u at xa and v at xb, but not both are really spelled"""
        sides = []
        if u not in xa.A:
            sides.append((xa, ia, u))
        if v not in xb.A:
            sides.append((xb, ib, v))
        assert sides
        # a side that is tracked already costs nothing here; otherwise the shorter word
        def rank(s):
            node, i, w = s
            return ((i, w) not in self.T and (i, w) not in new, len(w))
        node, i, w = min(sides, key=rank)
        if (i, w) in self.T:
            self.blame(node, w, new, seen)
        else:
            new.add((i, w))

    def refute(self, root, w):
        """track factors until the abstraction of root no longer has the test word w"""
        added = 0
        self.T.add((0, w))
        while True:
            self.alpha(root)
            if w not in root.al:
                return added
            new = set()
            self.blame(root, w, new, set())
            assert new, "no progress"
            self.T |= new
            added += len(new)


def write_state(path, world):
    with open(path, "w") as f:
        for t in world.tests:
            f.write(t + "\n")
        for (i, u) in sorted(world.T, key=lambda t: (t[0], len(t[1]), t[1])):
            f.write("T %d %s\n" % (i, u if u else "e"))


def read_state(path):
    tests, T = [], set()
    for l in open(path):
        v = l.split()
        if not v:
            continue
        if v[0] == "T":
            T.add((int(v[1]), "" if v[2] == "e" else v[2]))
        else:
            tests.append(v[0])
    return tests, T


def main():
    global N
    N = int(sys.argv[1])
    maxcost = int(sys.argv[2])
    statefile = sys.argv[3]
    threads = sys.argv[4] if len(sys.argv) > 4 else "8"
    injectfile = sys.argv[5] if len(sys.argv) > 5 else None
    inject = read_inject(injectfile, N)
    if os.path.exists(statefile):
        tests, T = read_state(statefile)
    else:
        tests = [format(v, "0%db" % l) for l in range(1, 4) for v in range(0, 1 << l, N)]
        T = {(0, t) for t in tests}
    world = World(tests, T)
    rnd = 0
    while True:
        rnd += 1
        write_state(statefile, world)
        if injectfile:
            with open(injectfile, "w") as f:
                for (i, j), c in sorted(inject.items()):
                    f.write(f"{i} {j} {c}\n")
        extra = [f"{i},{j},{c}" for (i, j), c in sorted(inject.items())]
        res = subprocess.run(["nice", BIN, str(N), str(maxcost), threads, statefile] + extra, capture_output=True, text=True)
        with open(statefile + ".err", "w") as f:
            f.write(res.stderr)
        lines = res.stdout.strip().split("\n")
        hits = [l[4:] for l in lines if l.startswith("HIT ")]
        costs = [l for l in lines if l.startswith("cost ")]
        if not hits:
            print(f"round {rnd}: tests {len(world.tests)} tracked {len(world.T)}: {costs[-1]}; NO HIT up to {maxcost}", flush=True)
            return
        cost = int(costs[-1].split()[1].rstrip(":"))
        newtests = added = 0
        good, raised = [], []
        for h in hits:
            root = parse(h)
            settype(root, 0)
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
            added += world.refute(root, w)
        print(f"round {rnd}: tests {len(world.tests)} tracked {len(world.T)}: {costs[-1]}; hit cost {cost}, {len(hits)} hits, {newtests} new tests, {added} factors, raised {raised}", flush=True)
        print("   ", hits[0], flush=True)
        if good:
            write_state(statefile, world)
            print("CANDIDATES (correct expressions, exact check unless marked):")
            for g, exact in good:
                print(len(g), g, "" if exact else "(check gave up)")
            return
        assert newtests or added or raised, "no progress"


if __name__ == "__main__":
    main()
