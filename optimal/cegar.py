"""Counterexample-guided lower-bound search for binary divisibility by n.

Runs tsearch/factors on a list of test words.  Every hit below the target cost
is a regular expression that spells all test words; if it is not a correct
expression, some multiple of n is missing from it, and the shortest such
words are added to the tests.  The loop ends when either no expression below
`maxcost + 1` spells all tests (a lower bound, given the proved shortcuts), or
a hit turns out to match all multiples up to `--verify` bits (a candidate).

usage: uv run --no-project python cegar.py n maxcost testfile [threads] [init_len]
"""
import os
import re
import subprocess
import sys

BIN = os.path.join(os.path.dirname(os.path.abspath(__file__)), "tsearch/target/release/factors")
VERIFY = 22


def missing(rx, n, limit, want):
    """shortest multiples of n (as bit strings, leading zeros allowed) that rx does not match"""
    for l in range(1, limit + 1):
        out = []
        for v in range(0, 1 << l, n):
            w = format(v, "0%db" % l)
            if not rx.fullmatch(w):
                out.append(w)
                if len(out) >= want:
                    break
        if out:
            return out
    return []


def main():
    n = int(sys.argv[1])
    maxcost = int(sys.argv[2])
    testfile = sys.argv[3]
    threads = sys.argv[4] if len(sys.argv) > 4 else "8"
    init_len = int(sys.argv[5]) if len(sys.argv) > 5 else 5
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
        out = subprocess.run(["nice", BIN, str(n), str(maxcost), threads, testfile], capture_output=True, text=True).stdout
        lines = out.strip().split("\n")
        hits = [l[4:] for l in lines if l.startswith("HIT ")]
        costs = [l for l in lines if l.startswith("cost ")]
        if not hits:
            print(f"round {rnd}: tests {len(tests)}: {lines[0]}; {costs[-1]}; NO HIT up to {maxcost}", flush=True)
            return
        cost = int(costs[-1].split()[1].rstrip(":"))
        new = []
        good = []
        for h in hits:
            rx = re.compile(h)
            ms = missing(rx, n, VERIFY, 2)
            if not ms:
                good.append(h)
            for w in ms:
                if w not in seen:
                    seen.add(w)
                    new.append(w)
        print(f"round {rnd}: tests {len(tests)}: {lines[0]}; {costs[-1]}; hit cost {cost}, {len(hits)} hits, {len(new)} new tests, longest {max(map(len, new), default=0)}", flush=True)
        if good:
            print("CANDIDATES (match all multiples up to %d bits):" % VERIFY)
            for g in good:
                print(len(g), g)
            return
        assert new, "hits without new counterexamples"
        tests.extend(new)


if __name__ == "__main__":
    main()
