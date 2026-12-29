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
    ("simple-1-two-bytes", "f801", "The simple value 1 in two bytes."),
    ("simple-24-two-bytes", "f818", "The simple value 24, which has no encoding."),
    ("simple-31-two-bytes", "f81f", "The simple value 31, which has none either."),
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
    ("keys-both-zeros", "a2f9000000f9800001",
     "Map keys 0.0 and -0.0. Two keys are the same only if their encodings are."),
    ("keys-1-true-1.0", "a30100f501f93c0002", "Map keys 1, true and 1.0."),
    ("depth-16", nested_arrays(16, "8100"),
     "Arrays nested 16 deep, the limit (the integer inside adds no level)."),
]


# --- HLC ------------------------------------------------------------------
#
# "The hybrid logical clock" in docs/storage-sync-next/identifiers-and-clocks.md,
# whose exact steps are `edit` and `receive` in verification/lean/Clock.lean.
# Each result is worked out by hand from their comments, and the rules below must give
# the same.

MIN, MAX = -2**63, 2**63 - 1
# The edit is refused with the code clock-at-its-end.
REFUSED = "refused"


def far_ahead(wall, now):
    return wall > now + MAX_DRIFT


def advanced(wall, counter):
    """One step further, or None at the very end of the range."""
    if counter < U32_MAX:
        return (wall, counter + 1)
    return (wall + 1, 0) if wall < MAX else None


def local_event(state, now):
    if far_ahead(state[0], now) or now > state[0]:
        return (now, 0)
    return advanced(*state) or REFUSED


def receive(state, remote, now):
    steps = [advanced(*t) for t in (state, remote) if not far_ahead(t[0], now)]
    return max([(now, 0), *(s for s in steps if s)])


FULL = U32_MAX
D = MAX_DRIFT
T = 1_760_000_000_000
TEN_YEARS = 315_576_000_000

# name, state, now, new state
LOCAL = [
    ("clock-ahead", (100, 5), 200, (200, 0)),
    ("clock-behind", (300, 5), 200, (300, 6)),
    ("equal", (200, 5), 200, (200, 6)),
    ("before-1970", (-300, 5), -200, (-200, 0)),
    ("first-edit", (0, 0), T, (T, 0)),
    ("first-edit-before-1970", (0, 0), -1000, (0, 1)),
    ("first-edit-long-before-1970", (0, 0), -D - 1, (-D - 1, 0)),
    ("counter-full", (T + 5, FULL), T, (T + 6, 0)),
    ("counter-one-below-full", (T + 5, FULL - 1), T, (T + 5, FULL)),
    ("counter-full-clock-equal", (T, FULL), T, (T + 1, 0)),
    ("at-the-limit", (T + D, 0), T, (T + D, 1)),
    ("at-the-limit-counter-7", (T + D, 7), T, (T + D, 8)),
    ("at-the-limit-counter-full", (T + D, FULL), T, (T + D + 1, 0)),
    ("1-ms-too-far", (T + D + 1, 0), T, (T, 0)),
    ("1-ms-too-far-counter-full", (T + D + 1, FULL), T, (T, 0)),
    ("ten-years-ahead", (T + TEN_YEARS, 5), T, (T, 0)),
    ("largest-clock-largest", (MAX, 0), MAX, (MAX, 1)),
    ("near-largest-clock-largest", (MAX - 5, 3), MAX, (MAX, 0)),
    ("largest-clock-near-largest", (MAX, 0), MAX - 10, (MAX, 1)),
    ("largest-at-the-limit", (MAX, 0), MAX - D, (MAX, 1)),
    ("largest-1-ms-too-far", (MAX, 0), MAX - D - 1, (MAX - D - 1, 0)),
    ("largest-clock-smallest", (MAX, 0), MIN, (MIN, 0)),
    ("largest-clock-ordinary", (MAX, 0), T, (T, 0)),
    ("smallest-clock-smallest", (MIN, 0), MIN, (MIN, 1)),
    ("smallest-counter-full", (MIN, FULL), MIN, (MIN + 1, 0)),
    ("near-smallest-clock-smallest", (MIN + 5, 3), MIN, (MIN + 5, 4)),
    ("smallest-clock-largest", (MIN, 0), MAX, (MAX, 0)),
    ("smallest-clock-ordinary", (MIN, 0), T, (T, 0)),
    ("end-one-below-full", (MAX, FULL - 1), MAX, (MAX, FULL)),
    ("end-clock-at-the-end", (MAX, FULL), MAX, REFUSED),
    ("end-clock-near-the-end", (MAX, FULL), MAX - 10, REFUSED),
    ("end-at-the-limit", (MAX, FULL), MAX - D, REFUSED),
    ("end-1-ms-too-far", (MAX, FULL), MAX - D - 1, (MAX - D - 1, 0)),
    ("end-clock-ordinary", (MAX, FULL), T, (T, 0)),
]

# name, state, received time, now, new state
RECEIVED = [
    ("now-largest", (100, 1), (150, 9), 1000, (1000, 0)),
    ("state-largest", (2000, 1), (1500, 9), 1000, (2000, 2)),
    ("remote-largest", (100, 1), (1500, 9), 1000, (1500, 10)),
    ("before-1970", (-300, 1), (-200, 9), -1000, (-200, 10)),
    ("first-before-1970", (0, 0), (-2000, 3), -1000, (0, 1)),
    ("first-long-before-1970", (0, 0), (-D - 5, 3), -D - 1, (-D - 1, 0)),
    # equal walls
    ("all-equal-remote-counter-larger", (T, 0), (T, 4), T, (T, 5)),
    ("all-equal-state-counter-larger", (T, 9), (T, 4), T, (T, 10)),
    ("same-wall-remote-counter-larger", (T + 9, 4), (T + 9, 9), T, (T + 9, 10)),
    ("same-wall-state-counter-larger", (T + 9, 9), (T + 9, 4), T, (T + 9, 10)),
    ("state-equals-now", (T, 3), (T - 9, 8), T, (T, 4)),
    ("remote-equals-now", (T - 9, 8), (T, 3), T, (T, 4)),
    # full counters
    ("state-full", (T + 5, FULL), (T, 2), T, (T + 6, 0)),
    ("state-one-below-full", (T + 5, FULL - 1), (T, 2), T, (T + 5, FULL)),
    ("remote-full", (T, 0), (T + 5, FULL), T, (T + 6, 0)),
    ("remote-one-below-full", (T, 0), (T + 5, FULL - 1), T, (T + 5, FULL)),
    # maxDrift: the state
    ("state-at-the-limit", (T + D, 0), (T, 0), T, (T + D, 1)),
    ("state-at-the-limit-counter-7", (T + D, 7), (T, 0), T, (T + D, 8)),
    ("state-at-the-limit-full", (T + D, FULL), (T, 0), T, (T + D + 1, 0)),
    ("state-1-ms-too-far", (T + D + 1, 0), (T, 5), T, (T, 6)),
    ("state-1-ms-too-far-full", (T + D + 1, FULL), (T, 5), T, (T, 6)),
    ("state-ten-years-ahead", (T + TEN_YEARS, 5), (T - 9, 5), T, (T, 0)),
    # the received time
    ("remote-at-the-limit", (T, 0), (T + D, 0), T, (T + D, 1)),
    ("remote-at-the-limit-counter-7", (T, 0), (T + D, 7), T, (T + D, 8)),
    ("remote-at-the-limit-full", (T, 0), (T + D, FULL), T, (T + D + 1, 0)),
    ("remote-1-ms-too-far", (T, 0), (T + D + 1, 0), T, (T, 1)),
    ("remote-1-ms-too-far-full", (T, 0), (T + D + 1, FULL), T, (T, 1)),
    ("remote-ten-years-ahead", (T - 9, 0), (T + TEN_YEARS, 5), T, (T, 0)),
    # both
    ("both-at-the-limit", (T + D, 3), (T + D, 7), T, (T + D, 8)),
    ("both-at-the-limit-full", (T + D, FULL), (T + D, FULL), T, (T + D + 1, 0)),
    ("both-1-ms-too-far", (T + D + 1, 3), (T + D + 1, 7), T, (T, 0)),
    ("both-ten-years-ahead", (T + TEN_YEARS, 5), (T + TEN_YEARS, 9), T, (T, 0)),
    ("only-the-state-too-far", (T + D + 1, 0), (T + D, 7), T, (T + D, 8)),
    ("only-the-remote-too-far", (T + D, 7), (T + D + 1, 0), T, (T + D, 8)),
    # the ends of the range
    ("all-largest", (MAX, 0), (MAX, 4), MAX, (MAX, 5)),
    ("near-largest", (MAX - 5, 1), (MAX, 2), MAX - 3, (MAX, 3)),
    ("largest-remote-clock-ordinary", (T, 3), (MAX, 0), T, (T, 4)),
    ("largest-remote-clock-before-1970", (-1000, 3), (MAX, 0), -1000, (-1000, 4)),
    ("largest-remote-clock-smallest", (MIN, 3), (MAX, 0), MIN, (MIN, 4)),
    ("largest-state-clock-ordinary", (MAX, 4), (T - 1, 0), T, (T, 0)),
    ("largest-state-clock-before-1970", (MAX, 0), (-2000, 0), -1000, (-1000, 0)),
    ("largest-state-clock-smallest", (MAX, 4), (MIN, 2), MIN, (MIN, 3)),
    ("largest-state-smallest-remote", (MAX, 0), (MIN, 0), MAX, (MAX, 1)),
    ("all-smallest", (MIN, 0), (MIN, 4), MIN, (MIN, 5)),
    ("smallest-remote-clock-ordinary", (T, 3), (MIN, 0), T, (T, 4)),
    ("smallest-state-clock-ordinary", (MIN, 0), (T - 9, 0), T, (T, 0)),
    ("smallest-clock-largest", (MIN, 1), (MIN, 2), MAX, (MAX, 0)),
    # the very end with a full counter
    ("end-remote", (MAX - 5, 3), (MAX, FULL), MAX - 10, (MAX - 5, 4)),
    ("end-state", (MAX, FULL), (MAX - 5, 3), MAX - 10, (MAX - 5, 4)),
    ("end-both", (MAX, FULL), (MAX, FULL), MAX, (MAX, 0)),
    ("end-both-clock-near-the-end", (MAX, FULL), (MAX, FULL), MAX - 10,
     (MAX - 10, 0)),
    ("end-remote-clock-ordinary", (T, 0), (MAX, FULL), T, (T, 1)),
    ("end-state-clock-ordinary", (MAX, FULL), (T, 3), T, (T, 4)),
]


def hlc_json():
    for name, state, now, result in LOCAL:
        assert local_event(state, now) == result, name
        yield {"name": "local-" + name, "event": "local", "state": state,
               "now": now, "result": result}
    for name, state, remote, now, result in RECEIVED:
        assert receive(state, remote, now) == result, name
        yield {"name": "receive-" + name, "event": "receive", "state": state,
               "now": now, "remote": remote, "result": result}


def main():
    vectors = {
        "_comment": "Generated by generate-cbor-and-clocks.py; see README.md. "
                    "Do not edit by hand.",
        "maxDrift": MAX_DRIFT,
        "wellFormedCBOR": [{"name": n, "cbor": h, "description": d}
                           for n, h, d in WELL_FORMED_CBOR],
        "invalidCBOR": [{"name": n, "cbor": h, "description": d}
                        for n, h, d in INVALID_CBOR],
        "hlc": list(hlc_json()),
    }
    json.dump(vectors, sys.stdout, indent=2, ensure_ascii=False)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
