"""Lower bounds on the number of POSITIONS (literal/bracket occurrences) of a
regex, by typed search with dominance (see LOWER_BOUNDS.md).

Operators and parentheses are free here, so:
  * a loop-typed entry may always be replaced by its star (free, superset);
  * entries are compared only by (number of positions, language).
The number of positions is a lower bound on the length in characters.

Graph: vertices 0..n-1, letters 0..b-1, delta(q, d) = (mult*q + d) % n with
gcd(mult, n) = 1.  Each letter counts as one position (class-level, unit
cost).  Languages are truncated to words of length <= m.

Usage: width_search.py b n m maxwidth [mult] [i j Tmask]
With i j Tmask the target is P(i, T, j): walks i -> j whose intermediate
vertices lie in T (bitmask); default is all closed walks at 0.
"""
import sys
from math import gcd


def run(b, n, m, maxw, mult=None, target=None, verbose=True):
    mult = b if mult is None else mult
    assert gcd(mult, n) == 1
    off = [0]
    for l in range(m + 1):
        off.append(off[-1] + b ** l)
    seglen = [b ** l for l in range(m + 1)]
    segmask = [(1 << seglen[l]) - 1 for l in range(m + 1)]
    EPS = 1
    delta = lambda q, d: (mult * q + d) % n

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

    # target language (truncated)
    ti, tj, tmask = (0, 0, (1 << n) - 1) if target is None else target
    tgt = 0
    for l in range(1, m + 1):
        for v in range(b ** l):
            ds, x = [], v
            for _ in range(l):
                ds.append(x % b)
                x //= b
            q, ok = ti, True
            for idx, d in enumerate(reversed(ds)):
                q = delta(q, d)
                if idx < l - 1 and not (tmask >> q) & 1:
                    ok = False
                    break
            if ok and q == tj:
                tgt |= 1 << (off[l] + v)

    store = {}                                   # (i,j) -> list of (w, lang, text)
    bylen = [dict() for _ in range(maxw + 1)]    # w -> (i,j) -> list of (lang, text)

    def add(i, j, w, lang, text):
        if i == j:
            lang = star(lang)
            text = "(" + text + ")*"
        lst = store.setdefault((i, j), [])
        for (_, l2, _) in lst:
            if l2 | lang == l2:
                return
        lst[:] = [e for e in lst if not (e[0] == w and e[1] | lang == lang)]
        lst.append((w, lang, text))
        cur = bylen[w].setdefault((i, j), [])
        cur[:] = [e for e in cur if not (e[0] | lang == lang)]
        cur.append((lang, text))

    for w in range(1, maxw + 1):
        if w == 1:
            for d in range(b):
                for i in range(n):
                    j = delta(i, d)
                    if target is not None:
                        # only edges a walk of P(ti, T, tj) can use
                        if not (i == ti or (tmask >> i) & 1):
                            continue
                        if not (j == tj or (tmask >> j) & 1):
                            continue
                    add(i, j, 1, 1 << (off[1] + d), str(d))
        for a in range(1, w):
            # concatenation
            for (i, k), xs in list(bylen[a].items()):
                for j in range(n):
                    ys = bylen[w - a].get((k, j))
                    if not ys:
                        continue
                    for x, tx in list(xs):
                        for y, ty in list(ys):
                            add(i, j, w, cat(x, y), tx + ty)
            # alternation (a <= w - a suffices by commutativity)
            if a <= w - a:
                for (i, j), xs in list(bylen[a].items()):
                    ys = bylen[w - a].get((i, j))
                    if not ys:
                        continue
                    for x, tx in list(xs):
                        for y, ty in list(ys):
                            add(i, j, w, x | y, "(" + tx + "|" + ty + ")")
        hit = None
        for (_, lang, text) in store.get((ti, tj), []):
            if lang & tgt == tgt:
                hit = text
        if verbose:
            print(f"width {w}: kept {sum(len(v) for v in store.values())}",
                  ("HIT " + hit) if hit else "", flush=True)
        if hit:
            return w, hit
    return None, None


if __name__ == "__main__":
    a = list(map(int, sys.argv[1:]))
    b, n, m, maxw = a[:4]
    mult = a[4] if len(a) > 4 else None
    target = tuple(a[5:8]) if len(a) >= 8 else None
    print(run(b, n, m, maxw, mult, target))
