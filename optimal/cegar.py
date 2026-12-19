"""Counterexample-guided lower-bound search for binary divisibility by n.

Runs tsearch/factors on a list of test words.  Every hit below the target cost
is a regular expression that spells all test words; if it is not a correct
expression, some multiple of n is missing from it, and the shortest such
words are added to the tests.  The loop ends when either no expression below
`maxcost + 1` spells all tests (a lower bound, given the proved shortcuts), or
a hit turns out to be correct (a candidate).

Hits are checked exactly, by a subset construction against the residue
automaton, so a candidate is a correct expression and not just one that
survives testing.

Injections.  The optional inject file has lines `i j cost`: from that cost on
the search abstracts every expression of type (i, j) by "all walks from i to
j", printed as `<ij>`.  That is sound whatever the costs are, and it removes
most of the work at high cost.  A hit that uses `<ij>` is checked with `<ij>`
read as the language of all walks from i to j; if it is then a correct
expression, the injection was too early and its cost is raised to
maxcost + 1 - (cost of the rest of the hit).

usage: uv run --no-project python cegar.py n maxcost testfile [threads] [init_len] [injectfile]
"""
import os
import subprocess
import sys

BIN = os.path.join(os.path.dirname(os.path.abspath(__file__)), "tsearch/target/release/factors")
LIMIT = 2_000_000  # subset states explored before a check gives up


class Nfa:
    def __init__(self):
        self.eps = []    # per state: list of (guard residue or None, target)
        self.step = []   # per state: {digit: [targets]}

    def new(self):
        self.eps.append([])
        self.step.append({})
        return len(self.eps) - 1


def parse(s, nfa):
    """returns (start, end) of an automaton for s; grammar: alt of cats of starred atoms"""
    pos = 0

    def alt():
        nonlocal pos
        a, b = nfa.new(), nfa.new()
        while True:
            x, y = cat()
            nfa.eps[a].append((None, x))
            nfa.eps[y].append((None, b))
            if pos < len(s) and s[pos] == "|":
                pos += 1
            else:
                return a, b

    def cat():
        nonlocal pos
        a = nfa.new()
        cur = a
        while pos < len(s) and s[pos] not in "|)":
            x, y = post()
            nfa.eps[cur].append((None, x))
            cur = y
        return a, cur

    def post():
        nonlocal pos
        x, y = atom()
        while pos < len(s) and s[pos] in "*+?":
            c = s[pos]
            pos += 1
            a, b = nfa.new(), nfa.new()
            nfa.eps[a].append((None, x))
            nfa.eps[y].append((None, b))
            if c in "*+":
                nfa.eps[y].append((None, x))
            if c in "*?":
                nfa.eps[a].append((None, b))
            x, y = a, b
        return x, y

    def atom():
        nonlocal pos
        c = s[pos]
        if c in "01":
            pos += 1
            a, b = nfa.new(), nfa.new()
            nfa.step[a].setdefault(int(c), []).append(b)
            return a, b
        if c == "(":
            pos += 1
            r = alt()
            assert s[pos] == ")"
            pos += 1
            return r
        if c == "<":
            i, j = int(s[pos + 1]), int(s[pos + 2])
            assert s[pos + 3] == ">"
            pos += 4
            a, m, b = nfa.new(), nfa.new(), nfa.new()
            nfa.eps[a].append((i, m))
            nfa.eps[m].append((j, b))
            nfa.step[m] = {0: [m], 1: [m]}
            return a, b
        raise ValueError("cannot parse %r at %d" % (s, pos))

    r = alt()
    assert pos == len(s), (s, pos)
    return r


def closure(nfa, states, r):
    out = set(states)
    todo = list(states)
    while todo:
        q = todo.pop()
        for g, t in nfa.eps[q]:
            if (g is None or g == r) and t not in out:
                out.add(t)
                todo.append(t)
    return frozenset(out)


def missing(text, n, want):
    """(shortest multiples of n that text does not match, whether the check was exhaustive)"""
    nfa = Nfa()
    start, end = parse(text, nfa)
    first = (0, closure(nfa, [start], 0))
    seen = {first}
    level = [(first, "")]
    out = []
    while level and not out:
        nxt = []
        for (r, S), w in level:
            if r == 0 and w and end not in S:
                out.append(w)
                if len(out) >= want:
                    break
            assert r == 0 or end not in S, "hit matches a non-multiple: " + text + " " + w
            for d in (0, 1):
                T = set()
                for q in S:
                    T.update(nfa.step[q].get(d, ()))
                r2 = (2 * r + d) % n
                st = (r2, closure(nfa, T, r2))
                if st not in seen:
                    seen.add(st)
                    nxt.append((st, w + str(d)))
        if len(seen) > LIMIT:
            return out, False
        level = nxt
    return out, True


def read_inject(path, n):
    inj = {}
    if path and os.path.exists(path):
        for l in open(path):
            v = l.split()
            if len(v) == 3:
                inj[(int(v[0]), int(v[1]))] = int(v[2])
    return inj


def main():
    n = int(sys.argv[1])
    maxcost = int(sys.argv[2])
    testfile = sys.argv[3]
    threads = sys.argv[4] if len(sys.argv) > 4 else "8"
    init_len = int(sys.argv[5]) if len(sys.argv) > 5 else 5
    injectfile = sys.argv[6] if len(sys.argv) > 6 else None
    inject = read_inject(injectfile, n)
    if os.path.exists(testfile):
        tests = [l.strip() for l in open(testfile) if l.strip()]
    else:
        tests = [format(v, "0%db" % l) for l in range(1, init_len + 1) for v in range(0, 1 << l, n)]
    seen = set(tests)
    rnd = 0
    while True:
        rnd += 1
        with open(testfile, "w") as f:
            f.write("\n".join(tests) + "\n")
        if injectfile:
            with open(injectfile, "w") as f:
                for (i, j), c in sorted(inject.items()):
                    f.write(f"{i} {j} {c}\n")
        extra = [f"{i},{j},{c}" for (i, j), c in sorted(inject.items())]
        run = subprocess.run(["nice", BIN, str(n), str(maxcost), threads, testfile] + extra, capture_output=True, text=True)
        out = run.stdout
        with open(testfile + ".err", "w") as f:
            f.write(run.stderr)
        lines = out.strip().split("\n")
        hits = [l[4:] for l in lines if l.startswith("HIT ")]
        costs = [l for l in lines if l.startswith("cost ")]
        if not hits:
            print(f"round {rnd}: tests {len(tests)}: {lines[0]}; {costs[-1]}; NO HIT up to {maxcost}", flush=True)
            return
        cost = int(costs[-1].split()[1].rstrip(":"))
        new = []
        good = []
        raised = []
        for h in hits:
            ms, exact = missing(h, n, 2)
            for w in ms:
                if w not in seen:
                    seen.add(w)
                    new.append(w)
            if ms:
                continue
            if "<" not in h:
                good.append((h, exact))
                continue
            # a correct expression around injected types: those were injected too early
            used = [(int(h[k + 1]), int(h[k + 2])) for k in range(len(h)) if h[k] == "<"]
            rest = cost - sum(inject[t] for t in used)
            for t in set(used):
                c = maxcost + 1 - rest if len(used) == 1 else inject[t] + 1
                if c > inject[t]:
                    inject[t] = c
                    raised.append((t, c))
        print(f"round {rnd}: tests {len(tests)}: {lines[0]}; {costs[-1]}; hit cost {cost}, {len(hits)} hits, {len(new)} new tests, longest {max(map(len, new), default=0)}, raised {raised}", flush=True)
        for h in hits[:3]:
            print("   ", h, flush=True)
        if good:
            print("CANDIDATES (correct expressions, exact check unless marked):")
            for g, exact in good:
                print(len(g), g, "" if exact else "(check gave up)")
            return
        assert new or raised, "hits without new counterexamples"
        tests.extend(new)


if __name__ == "__main__":
    main()
