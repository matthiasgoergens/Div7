"""Grow a walk on k vertices until no small typed expression covers it.

Runs tsearch/cover on a walk.  If it finds a cover below the target, a
shortest walk that this cover does not have as a factor is appended (with a
connecting step) and the search is repeated.  The result is a walk w and a
number f such that every typed expression covering w has at least f
positions: a base case H(k, f) for the doubling argument in LOWER_BOUNDS.md.

usage: uv run --no-project python cover_cegar.py k maxcost walkfile
"""
import itertools
import os
import re
import subprocess
import sys

BIN = os.path.join(os.path.dirname(os.path.abspath(__file__)), "tsearch/target/release/cover")


def main():
    k = int(sys.argv[1])
    maxcost = sys.argv[2]
    path = sys.argv[3]
    walk = open(path).read().strip()
    while True:
        out = subprocess.run(["nice", BIN, str(k), maxcost, walk], capture_output=True, text=True).stdout.strip().split("\n")
        if not out[-1].startswith("HIT "):
            print(len(walk) - 1, "steps:", out[-1], out[-2], flush=True)
            print(walk)
            return
        text = out[-1][4:]
        cost = sum(1 for _ in re.finditer(r"\d\d", text))
        fac = Factors(text, k)
        new = None
        for n in itertools.count(2):
            for seq in itertools.product(range(k), repeat=n):
                if not fac.has(seq):
                    new = "".join(map(str, seq))
                    break
            if new:
                break
        print(len(walk) - 1, "steps: cover with", cost, "positions:", text, "| misses", new, flush=True)
        # append, closing at the first vertex again
        walk = walk + new + (walk[0] if new[-1] != walk[0] else "")
        with open(path, "w") as f:
            f.write(walk + "\n")


class Factors:
    """the factors of the words of a typed expression, via a position automaton"""

    def __init__(self, text, k):
        self.k = k
        toks = re.findall(r"\d\d|[()|*]", text)
        self.edges = []  # letter of each position
        self.pos = 0
        self.toks = toks
        first, last, null, follow = self.alt()
        assert self.pos == len(toks)
        self.follow = follow
        self.start = set(range(len(self.edges)))  # a factor may start anywhere

    def alt(self):
        f, l, n, fo = self.cat()
        while self.pos < len(self.toks) and self.toks[self.pos] == "|":
            self.pos += 1
            f2, l2, n2, fo2 = self.cat()
            f, l, n = f | f2, l | l2, n or n2
            fo = {**fo, **fo2}
        return f, l, n, fo

    def cat(self):
        f, l, n, fo = set(), set(), True, {}
        while self.pos < len(self.toks) and self.toks[self.pos] not in "|)":
            f2, l2, n2, fo2 = self.post()
            fo = {**fo, **fo2}
            for p in l:
                fo[p] = fo.get(p, set()) | f2
            f = f | f2 if n else f
            l = l2 | l if n2 else l2
            n = n and n2
        return f, l, n, fo

    def post(self):
        f, l, n, fo = self.atom()
        while self.pos < len(self.toks) and self.toks[self.pos] == "*":
            self.pos += 1
            for p in l:
                fo[p] = fo.get(p, set()) | f
            n = True
        return f, l, n, fo

    def atom(self):
        t = self.toks[self.pos]
        self.pos += 1
        if t == "(":
            r = self.alt()
            assert self.toks[self.pos] == ")"
            self.pos += 1
            return r
        p = len(self.edges)
        self.edges.append((int(t[0]), int(t[1])))
        return {p}, {p}, False, {p: set()}

    def has(self, seq):
        """is the walk with this vertex sequence a factor of some word?"""
        cur = {p for p in self.start if self.edges[p] == (seq[0], seq[1])}
        for a, b in zip(seq[1:], seq[2:]):
            cur = {q for p in cur for q in self.follow.get(p, ()) if self.edges[q] == (a, b)}
            if not cur:
                return False
        return bool(cur)


if __name__ == "__main__":
    main()
