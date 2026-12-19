"""Exact language-equality checker for the regular fragment of POSIX ERE as
used with `grep -x -E`.

Supported syntax: literal digits, bracket expressions with digits and ranges
([07], [0-3]), grouping (...), alternation |, and the postfix operators
* + ? {m} {m,} {m,n}.  The whole pattern must match the whole line (-x).

The check builds a Thompson NFA, then explores the product of its subset
automaton with a target DFA and fails on the first reachable pair whose
acceptance differs.  This is a decision procedure, not a test.
"""
import sys

DIGITS = "0123456789"


class Parser:
    def __init__(self, s):
        self.s, self.i = s, 0

    def peek(self):
        return self.s[self.i] if self.i < len(self.s) else None

    def eat(self, c=None):
        ch = self.peek()
        if c is not None and ch != c:
            raise SyntaxError(f"expected {c!r} at {self.i}, got {ch!r}")
        self.i += 1
        return ch

    def parse(self):
        e = self.alt()
        if self.peek() is not None:
            raise SyntaxError(f"trailing input at {self.i}")
        return e

    def alt(self):
        xs = [self.cat()]
        while self.peek() == "|":
            self.eat()
            xs.append(self.cat())
        return ("alt", xs) if len(xs) > 1 else xs[0]

    def cat(self):
        xs = []
        while self.peek() not in (None, "|", ")"):
            xs.append(self.post())
        return ("cat", xs)

    def post(self):
        e = self.atom()
        while self.peek() in ("*", "+", "?", "{"):
            c = self.eat()
            if c == "*":
                e = ("rep", e, 0, None)
            elif c == "+":
                e = ("rep", e, 1, None)
            elif c == "?":
                e = ("rep", e, 0, 1)
            else:
                m = self.num()
                n = m
                if self.peek() == ",":
                    self.eat()
                    n = self.num() if self.peek() != "}" else None
                self.eat("}")
                e = ("rep", e, m, n)
        return e

    def num(self):
        j = self.i
        while self.peek() is not None and self.peek().isdigit():
            self.i += 1
        return int(self.s[j:self.i])

    def atom(self):
        c = self.eat()
        if c == "(":
            e = self.alt()
            self.eat(")")
            return e
        if c == "[":
            chars = set()
            neg = False
            if self.peek() == "^":
                neg = True
                self.eat()
            while self.peek() != "]":
                a = self.eat()
                if self.peek() == "-" and self.s[self.i + 1] != "]":
                    self.eat()
                    b = self.eat()
                    chars |= {chr(x) for x in range(ord(a), ord(b) + 1)}
                else:
                    chars.add(a)
            self.eat("]")
            if neg:
                chars = set(DIGITS) - chars
            return ("sym", frozenset(chars) & set(DIGITS))
        if c == ".":
            return ("sym", frozenset(DIGITS))
        if c in DIGITS:
            return ("sym", frozenset(c))
        raise SyntaxError(f"unsupported char {c!r} at {self.i - 1}")


class NFA:
    def __init__(self):
        self.eps, self.tr = [], []

    def new(self):
        self.eps.append([])
        self.tr.append([])
        return len(self.eps) - 1

    def build(self, e):
        """Return (start, end) fragment."""
        k = e[0]
        if k == "sym":
            a, b = self.new(), self.new()
            self.tr[a].append((e[1], b))
            return a, b
        if k == "cat":
            a = self.new()
            cur = a
            for x in e[1]:
                s, t = self.build(x)
                self.eps[cur].append(s)
                cur = t
            return a, cur
        if k == "alt":
            a, b = self.new(), self.new()
            for x in e[1]:
                s, t = self.build(x)
                self.eps[a].append(s)
                self.eps[t].append(b)
            return a, b
        if k == "rep":
            _, x, m, n = e
            a = self.new()
            cur = a
            for _ in range(m):
                s, t = self.build(x)
                self.eps[cur].append(s)
                cur = t
            if n is None:
                s, t = self.build(x)
                self.eps[cur].append(s)
                self.eps[t].append(cur)
                return a, cur
            end = self.new()
            self.eps[cur].append(end)
            for _ in range(n - m):
                s, t = self.build(x)
                self.eps[cur].append(s)
                self.eps[t].append(end)
                cur = t
            return a, end
        raise ValueError(k)

    def closure(self, states):
        st, seen = list(states), set(states)
        while st:
            q = st.pop()
            for r in self.eps[q]:
                if r not in seen:
                    seen.add(r)
                    st.append(r)
        return frozenset(seen)


def target_div7(leading_zeros=True):
    """Target DFA as (start, delta(q, d), accepting(q))."""
    if leading_zeros:
        def delta(q, d):
            return (10 * (0 if q == "s" else q) + d) % 7
        return "s", delta, lambda q: q == 0

    def delta(q, d):
        if q == "dead" or q == "z":
            return "dead"
        if q == "s":
            return "z" if d == 0 else d % 7
        return (10 * q + d) % 7
    return "s", delta, lambda q: q in (0, "z")


def check(regex, leading_zeros=True):
    ast = Parser(regex).parse()
    nfa = NFA()
    s, f = nfa.build(ast)
    t0, delta, acc = target_div7(leading_zeros)
    start = (nfa.closure([s]), t0)
    seen = {start: ""}
    work = [start]
    while work:
        S, q = work.pop()
        if (f in S) != acc(q):
            return False, seen[(S, q)]
        for d in range(10):
            ch = str(d)
            nxt = [r for p in S for (cs, r) in nfa.tr[p] if ch in cs]
            key = (nfa.closure(nxt), delta(q, d))
            if key not in seen:
                seen[key] = seen[(S, q)] + ch
                work.append(key)
    return True, len(seen)


if __name__ == "__main__":
    lz = "--no-leading-zeros" not in sys.argv
    for path in [a for a in sys.argv[1:] if not a.startswith("--")]:
        r = open(path).read().strip()
        ok, info = check(r, lz)
        print(path, len(r), "OK" if ok else f"FAIL counterexample={info!r}",
              f"(product states: {info})" if ok else "")
