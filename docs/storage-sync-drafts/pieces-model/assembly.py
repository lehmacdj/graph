#!/usr/bin/env python3
"""Model of assembling a large entry from byte pieces (change-hierarchy-2026-12).

Each piece segment carries [index, length, piece hash list, bytes]; the entry
hash is the hash of the length and the list, computed by the reader, not
stored. A reader checks each piece alone (its bytes hash to list[index], and
the list holds as many hashes as the length needs), drops pieces
that fail as junk, deduplicates by (entry hash, index), and assembles an entry
hash once every index is held.

The model enumerates every subset of a small bucket and every order in which a
reader can fetch it, and checks:

  safe     an assembled entry is always the bytes its writer encoded;
  live     a reader that has fetched a complete good set of pieces has
           assembled it, whatever junk and duplicates it also fetched;
  order    what a reader ends with depends only on the set of objects, not on
           the order it fetched them.

It runs the same bucket under the round-4 rule (pieces carry only the entry
hash; two different pieces for one index make the reader wait) to show the
repair that rule can't do. hashlib's blake2b, truncated to 8 bytes, stands in for BLAKE3. Names are
labels only; the bounds on names, counts and lengths are not modelled. The
self-consistent wrong piece is one piece of a 3-piece encoding, so it never
completes: the model holds no complete self-consistent wrong set, which would
be an entry judged after assembly like any other. Uploads, compaction and
heads are not modelled.
"""
import hashlib
import itertools

P = 4


def h(b):
    return hashlib.blake2b(b, digest_size=8).digest()


def cut(entry):
    return [entry[i:i + P] for i in range(0, len(entry), P)]


def pieces(entry, tag):
    """The pieces a correct writer uploads, under names ending in tag."""
    parts = cut(entry)
    plist = [h(p) for p in parts]
    eh = h(len(entry).to_bytes(8, "big") + b"".join(plist))
    return [(f"{i}-{tag}", eh, tuple(plist), i, len(entry), p)
            for i, p in enumerate(parts)]


E = b"entry-bytes!"                  # 3 pieces of 4
T = b"trimmed!"                     # another encoding of the seq: 2 pieces
good = pieces(E, "a")
trim = pieces(T, "t")
dup = [(n.replace("-a", "-b"), *rest) for (n, *rest) in good[1:2]]
# a writer bug: piece 2 with wrong bytes, under the true hash and list
bad = [("2-x", good[2][1], good[2][2], 2, len(E), b"JUNK")]
# a writer bug that is self-consistent: wrong bytes, list and hash agree
wrong = pieces(b"entry-byt3s!", "w")[1:2]
writers = {p[1]: E for p in good}
writers.update({p[1]: T for p in trim})
writers.update({p[1]: b"entry-byt3s!" for p in wrong})
BUCKET = good + dup + bad + trim + wrong


def read_new(order):
    held = {}
    assembled = {}
    # the format stores no entry hash: element 1 is used only by read_old
    for (_, _stored, plist, i, length, b) in order:
        count = -(-length // P)
        if (len(plist) != count or not 0 <= i < count
                or h(b) != plist[i]):
            continue                              # junk: an invalid segment
        eh = h(length.to_bytes(8, "big") + b"".join(plist))
        held.setdefault(eh, {})[i] = b
        if len(held[eh]) == count and eh not in assembled:
            assembled[eh] = b"".join(held[eh][k] for k in range(count))
    return assembled


def read_old(order):
    held = {}
    stuck = set()
    assembled = {}
    for (_, eh, _plist, i, length, b) in order:
        count = -(-length // P)
        slot = held.setdefault(eh, {})
        if i in slot and slot[i] != b:
            stuck.add(eh)                          # reports and waits
        slot.setdefault(i, b)
        if eh not in stuck and len(slot) == count and eh not in assembled:
            whole = b"".join(slot[k] for k in range(count))
            if h(length.to_bytes(8, "big")
                 + b"".join(h(p) for p in cut(whole))) == eh:
                assembled[eh] = whole
    return assembled


def check():
    stats = {"subsets": 0, "orders": 0, "old_blocked": 0}
    for k in range(len(BUCKET) + 1):
        for subset in itertools.combinations(BUCKET, k):
            stats["subsets"] += 1
            results = set()
            for order in itertools.permutations(subset):
                stats["orders"] += 1
                got = read_new(order)
                for eh, b in got.items():
                    assert writers[eh] == b, "unsafe"
                # live: every hash with a complete good set is assembled
                for p in subset:
                    eh = p[1]
                    if eh in writers and all(
                        any(q[1] == eh and q[3] == i and q[5] == part
                            for q in subset)
                        for i, part in enumerate(cut(writers[eh]))):
                        assert eh in got, "not live"
                results.add(frozenset(got))
            assert len(results) <= 1, "order-dependent"
            if (all(p in subset for p in good) and bad[0] in subset):
                old = {frozenset(read_old(o))
                       for o in itertools.permutations(subset)}
                if any(good[0][1] not in r for r in old):
                    stats["old_blocked"] += 1
    return stats


if __name__ == "__main__":
    s = check()
    print(f"bucket objects: {len(BUCKET)} (3 good pieces, 1 duplicate under "
          "another name, 1 bad piece under the true hash, 2 pieces of a "
          "trimmed form, 1 self-consistent wrong piece)")
    print(f"subsets checked: {s['subsets']}, fetch orders checked: "
          f"{s['orders']}")
    print("new rule: safe, live and order-independent in every case")
    print(f"round-4 rule: subsets holding the bad piece and a complete good "
          f"set that some fetch order never assembles: {s['old_blocked']}")
