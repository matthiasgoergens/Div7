"""Lower bounds by typed search with dominance pruning.

Setting: base b, modulus n with gcd(b, n) = 1, target = non-empty base-b
numerals (leading zeros allowed) divisible by n.

Proved shortcuts (see LOWER_BOUNDS.md):

 1. Typing.  In a regex for the target every subexpression occurrence has an
    entry residue i and an exit residue j and only spells walks i -> j of the
    residue automaton; atoms are single digits or brackets of digits of one
    residue class; operands of * + ? and nullable things have i = j.
 2. Coverage.  A well-typed (0,0) expression only spells multiples of n, so the
    only requirement is to COVER all non-empty closed walks at 0.
 3. Dominance.  All contexts are monotone, so a subexpression may be replaced
    by one of the same type and syntactic class that costs no more and covers
    a superset.  Hence only Pareto-maximal (cost, language) entries are kept.
 4. Truncation.  Restricting languages to words of length <= m commutes with
    all operators, so the least cost at which the truncated target is covered
    is a sound lower bound for the real problem.

Empty word: we search the relaxed problem (the regex may or may not accept
the empty word), whose optimum is <= the real one, so bounds stay sound.
"""
import sys
from math import gcd

ATOM, CAT, ANY = 0, 1, 2


def run(b, n, m, maxlen, verbose=True, mult=None):
    mult = b if mult is None else mult
    assert gcd(mult, n) == 1
    off = [0]
    for l in range(m + 1):
        off.append(off[-1] + b ** l)
    seglen = [b ** l for l in range(m + 1)]
    segmask = [(1 << seglen[l]) - 1 for l in range(m + 1)]
    EPS = 1

    def cat(x, y):
        r = 0
        for l1 in range(m + 1):
            s1 = (x >> off[l1]) & segmask[l1]
            if not s1:
                continue
            for l2 in range(m + 1 - l1):
                s2 = (y >> off[l2]) & segmask[l2]
                if not s2:
                    continue
                base_off = off[l1 + l2]
                sh = seglen[l2]
                u = 0
                t = s1
                while t:
                    low = (t & -t).bit_length() - 1
                    u += low
                    r |= s2 << (base_off + u * sh)
                    t >>= low + 1
                    u += 1
        return r

    def star(x):
        s = EPS
        while True:
            s2 = s | cat(s, x)
            if s2 == s:
                return s
            s = s2

    delta = lambda q, d: (mult * q + d) % n
    # target: all non-empty closed walks at 0 of length <= m
    tgt = 0
    for l in range(1, m + 1):
        for v in range(b ** l):
            q, ds = 0, []
            x = v
            for _ in range(l):
                ds.append(x % b)
                x //= b
            for d in reversed(ds):
                q = delta(q, d)
            if q == 0:
                tgt |= 1 << (off[l] + v)

    # store[cls][(i,j)] = list of (cost, lang, text); bylen[cls][cost][(i,j)] = list of (lang, text)
    store = [dict() for _ in range(3)]
    bylen = [[dict() for _ in range(maxlen + 1)] for _ in range(3)]

    def add(cls, i, j, cost, lang, text):
        for c in range(cls, 3):
            lst = store[c].setdefault((i, j), [])
            dominated = False
            for (_, l2, _) in lst:
                if l2 | lang == l2:
                    dominated = True
                    break
            if dominated:
                continue
            # drop same-cost entries that the new one dominates
            lst[:] = [e for e in lst if not (e[0] == cost and e[1] | lang == lang)]
            lst.append((cost, lang, text))
            cur = bylen[c][cost].setdefault((i, j), [])
            cur[:] = [e for e in cur if not (e[0] | lang == lang)]
            cur.append((lang, text))

    classes = {}
    for d in range(b):
        classes.setdefault(d % n, []).append(d)

    for L in range(1, maxlen + 1):
        if L == 1:
            for d in range(b):
                for i in range(n):
                    add(ATOM, i, delta(i, d), 1, 1 << (off[1] + d), str(d))
        for c, ds in classes.items():
            if len(ds) + 2 == L and len(ds) >= 2:
                lang = 0
                for d in ds:
                    lang |= 1 << (off[1] + d)
                for i in range(n):
                    add(ATOM, i, delta(i, c), L, lang, "[" + "".join(map(str, ds)) + "]")
        if L == 2:
            for i in range(n):
                add(ATOM, i, i, 2, EPS, "()")
        if L >= 3:
            for (i, j), lst in list(bylen[ANY][L - 2].items()):
                for lang, text in list(lst):
                    add(ATOM, i, j, L, lang, "(" + text + ")")
        if L >= 2:
            for (i, j), lst in list(bylen[ATOM][L - 1].items()):
                if i != j:
                    continue
                for lang, text in list(lst):
                    add(ATOM, i, i, L, star(lang), text + "*")
                    # X+ and X? are dominated by X* (same cost, superset)
        for a in range(1, L):
            for (i, k), xs in list(bylen[CAT][a].items()):
                for j in range(n):
                    ys = bylen[ATOM][L - a].get((k, j))
                    if not ys:
                        continue
                    for x, tx in list(xs):
                        for y, ty in list(ys):
                            add(CAT, i, j, L, cat(x, y), tx + ty)
        for a in range(1, L - 1):
            for (i, j), xs in list(bylen[ANY][a].items()):
                ys = bylen[CAT][L - 1 - a].get((i, j))
                if not ys:
                    continue
                for x, tx in list(xs):
                    for y, ty in list(ys):
                        add(ANY, i, j, L, x | y, tx + "|" + ty)
        if L >= 2:
            for (i, j), xs in list(bylen[ANY][L - 1].items()):
                if i == j:
                    for x, tx in list(xs):
                        add(ANY, i, i, L, x | EPS, tx + "|")
        hit = None
        for (cost, lang, text) in store[ANY].get((0, 0), []):
            if lang & tgt == tgt:
                hit = text
        if verbose:
            sizes = [sum(len(v) for v in store[c].values()) for c in range(3)]
            print(f"cost {L}: kept atom/cat/any = {sizes}", ("HIT " + hit) if hit else "", flush=True)
        if hit:
            return L, hit
    return None, None


if __name__ == "__main__":
    b, n, m, maxlen = map(int, sys.argv[1:5])
    mult = int(sys.argv[5]) if len(sys.argv) > 5 else None
    print(run(b, n, m, maxlen, mult=mult))
