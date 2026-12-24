#!/usr/bin/env python3
"""Generate cbor-and-clocks.json, the shared test vectors of the deterministic
CBOR and the hybrid logical clock that docs/storage-sync-next/ builds on.

The encodings are written out by hand and the clock's rules are repeated here,
independent of both implementations. Run:
./generate-cbor-and-clocks.py > cbor-and-clocks.json
"""

import json
import sys

U32_MAX = 2**32 - 1
MAX_DRIFT = 60_000


def nested_arrays(depth, inner):
    return "81" * (depth - 1) + inner


INVALID_CBOR = [
    ("indefinite-array", "9f01ff", "Indefinite-length array."),
    ("indefinite-bytes", "5f4101ff", "Indefinite-length byte string."),
    ("indefinite-map", "bf0001ff", "Indefinite-length map."),
    ("non-shortest-uint", "1817", "23 encoded with a one-byte argument."),
    ("non-shortest-length", "780161", "Text of length 1 with a one-byte length."),
    ("non-shortest-uint64", "1b00000000ffffffff", "2^32-1 in eight bytes."),
    ("non-shortest-negative", "3800", "-1 encoded with a one-byte argument."),
    ("non-shortest-tag", "d80100", "Tag 1 encoded with a one-byte argument."),
    ("non-shortest-float32", "fa3f800000",
     "1.0 as a single-precision float; the half-precision f93c00 is shortest."),
    ("non-shortest-float64", "fb3ff8000000000000",
     "1.5 as a double; the half-precision f93e00 is shortest."),
    # NaNs: a shorter form exists when the mantissa bits that the shorter
    # width drops are all zero (docs/storage-sync.md, phase 1 of Decoding);
    # converting a signalling NaN in hardware would quiet it
    ("non-shortest-nan-quiet-float32", "fa7fc00000",
     "The quiet NaN as a single-precision float; f97e00 is shortest."),
    ("non-shortest-nan-signalling-float32", "fa7f802000",
     "A signalling NaN as a single-precision float whose dropped 13 bits are "
     "zero; the half-precision signalling NaN f97c01 is shortest."),
    ("non-shortest-nan-quiet-float64", "fb7ff8000000000000",
     "The quiet NaN as a double; fa7fc00000 (and f97e00) are shorter."),
    ("non-shortest-nan-signalling-float64", "fb7ff0000020000000",
     "A signalling NaN as a double whose dropped 29 bits are zero; the "
     "single-precision signalling NaN fa7f800001 is shortest."),
    ("non-shortest-nan-signalling-float64-negative", "fbfff0000020000000",
     "A negative signalling NaN as a double; faff800001 is shortest."),
    ("non-shortest-nan-signalling-float64-half", "fb7ff0040000000000",
     "A signalling NaN as a double whose payload fits a half-precision "
     "float; f97c01 is shortest."),
    ("two-byte-simple-below-32", "f814",
     "The simple value 20 (false) in two bytes, which is not well-formed."),
    ("unsorted-keys", "a2020001 00".replace(" ", ""), "Map keys 2 then 1."),
    ("duplicate-keys", "a201000101", "Map key 1 twice."),
    ("mixed-keys-length-first", "a26161021903e801",
     "Map keys \"a\" then 1000: sorted shortest encoding first (RFC 7049), "
     "not by the bytes of the encodings (1903e8 before 6161)."),
    ("break", "ff", "A break code outside an indefinite-length item."),
    ("trailing-bytes", "0000", "Two items where one is expected."),
    ("truncated", "8201", "Array of two items with one present."),
    ("truncated-argument", "19ff", "Two-byte argument with one byte."),
    ("reserved-info", "1c", "Additional information 28."),
    ("reserved-info-simple", "fc", "Additional information 28 in major type 7."),
    ("invalid-utf8", "62c328", "Text that is not UTF-8."),
    ("utf8-overlong-2", "62c0af", "U+002F in two bytes."),
    ("utf8-overlong-3", "63e080af", "U+002F in three bytes."),
    ("utf8-overlong-4", "64f08080af", "U+002F in four bytes."),
    ("utf8-overlong-nul", "62c080", "U+0000 in two bytes."),
    ("utf8-overlong-highest", "63e09fbf", "U+07FF in three bytes."),
    ("utf8-surrogate-first", "63eda080", "The surrogate U+D800."),
    ("utf8-surrogate-last", "63edbfbf", "The surrogate U+DFFF."),
    ("utf8-surrogate-pair", "66eda081edb080",
     "U+10400 as a pair of surrogates of three bytes each."),
    ("utf8-above-largest", "64f4908080", "U+110000, above the largest."),
    ("utf8-lone-continuation", "6180", "A continuation byte alone."),
    ("utf8-cut", "62e282", "The first two bytes of U+20AC."),
    ("utf8-split", "82" + "61c3" + "61a9",
     "Two texts that are UTF-8 only when joined."),
    ("depth-17", nested_arrays(17, "80"),
     "Arrays nested 17 deep (the limit is 16)."),
    ("depth-17-tags", "c1" * 16 + "80",
     "Sixteen tags around an array: 17 levels."),
]

# Well-formed deterministic CBOR of types and shapes outside what version 1
# writes. Phase 1 of decoding accepts them (and re-encodes them to the same
# bytes); none is an operation.
WELL_FORMED_CBOR = [
    ("negative-int", "20", "Negative integer -1."),
    ("negative-int-min", "3bffffffffffffffff", "The negative integer -2^64."),
    ("float16", "f93c00", "Half-precision 1.0."),
    ("float32", "fa47c35000", "Single-precision 100000.0."),
    ("float64", "fb3ff199999999999a", "Double-precision 1.1."),
    ("nan-quiet-float16", "f97e00", "The half-precision quiet NaN."),
    ("nan-signalling-float16", "f97c01", "A half-precision signalling NaN."),
    ("nan-quiet-float32", "fa7fc00001",
     "A single-precision quiet NaN with a payload bit that half precision "
     "drops."),
    ("nan-signalling-float32", "fa7f800001",
     "A single-precision signalling NaN with a payload bit that half "
     "precision drops."),
    ("nan-quiet-float64", "fb7ff8000000000001",
     "A double quiet NaN with a payload bit that single precision drops."),
    ("nan-signalling-float64", "fb7ff0000000000001",
     "A double signalling NaN with a payload bit that single precision "
     "drops (converting it would quiet it, but it has no shorter form)."),
    ("nan-signalling-float64-high-drop", "fb7ff0000010000000",
     "A double signalling NaN whose highest dropped bit is set."),
    ("false", "f4", "The simple value false."),
    ("true", "f5", "The simple value true."),
    ("undefined", "f7", "The simple value undefined."),
    ("simple-32", "f820", "The simple value 32, in two bytes."),
    ("tag", "c11a514b67b0", "Tag 1 (epoch time)."),
    ("text-around-surrogates", "66ed9fbfee8080", "U+D7FF and U+E000."),
    ("text-largest", "67efbfbff48fbfbf", "U+FFFF and U+10FFFF."),
    ("text-shortest-forms", "69c280e0a080f0908080",
     "The smallest characters of two, three and four bytes."),
    ("uint64-max", "1bffffffffffffffff", "2^64-1."),
    ("mixed-keys", "a21903e8026161" + "01",
     "Map keys 1000 then \"a\", sorted by the bytes of their encodings."),
    ("depth-16", nested_arrays(16, "8100"),
     "Arrays nested 16 deep, the limit (the integer inside adds no level)."),
]


# --- HLC ------------------------------------------------------------------


def successor(w, c):
    return (w + 1, 0) if c == U32_MAX else (w, c + 1)


def local_event(state, now):
    w, c = state
    return (now, 0) if now > w else successor(w, c)


def receive(state, remote, now):
    if remote[0] > now + MAX_DRIFT:
        return "defer"
    return max((now, 0), successor(*state), successor(*remote))


HLC_CASES = [
    ("local-clock-ahead", "local", (100, 5), None, 200),
    ("local-clock-behind", "local", (300, 5), None, 200),
    ("local-equal", "local", (200, 5), None, 200),
    ("local-counter-overflow", "local", (300, U32_MAX), None, 200),
    ("local-before-1970", "local", (-300, 5), None, -200),
    ("receive-now-largest", "receive", (100, 1), (150, 9), 1000),
    ("receive-local-largest", "receive", (2000, 1), (1500, 9), 1000),
    ("receive-remote-largest", "receive", (100, 1), (1500, 9), 1000),
    ("receive-same-wall", "receive", (1500, 4), (1500, 9), 1000),
    ("receive-remote-overflow", "receive", (100, 1), (1500, U32_MAX), 1000),
    ("receive-before-1970", "receive", (-300, 1), (-200, 9), -1000),
    ("receive-smallest", "receive", (0, 0), (-2**63, 0), 1000),
    ("receive-at-drift-limit", "receive", (0, 0), (1000 + MAX_DRIFT, 0), 1000),
    ("receive-beyond-drift", "receive", (0, 0), (1001 + MAX_DRIFT, 0), 1000),
]


def hlc_json(name, event, state, remote, now):
    if event == "local":
        result = local_event(state, now)
    else:
        result = receive(state, remote, now)
    out = {"name": name, "event": event, "state": list(state), "now": now}
    if remote is not None:
        out["remote"] = list(remote)
    out["result"] = result if result == "defer" else list(result)
    return out


def main():
    vectors = {
        "_comment": "Generated by generate-cbor-and-clocks.py; see README.md. "
                    "Do not edit by hand.",
        "maxDrift": MAX_DRIFT,
        "wellFormedCBOR": [{"name": n, "cbor": h, "description": d}
                           for n, h, d in WELL_FORMED_CBOR],
        "invalidCBOR": [{"name": n, "cbor": h, "description": d}
                        for n, h, d in INVALID_CBOR],
        "hlc": [hlc_json(*c) for c in HLC_CASES],
    }
    json.dump(vectors, sys.stdout, indent=2, ensure_ascii=False)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
