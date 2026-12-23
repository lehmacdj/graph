#!/usr/bin/env python3
"""Requests for a synthetic year: 124,000 changes in 72,926 uploads by four
devices, about 230 bytes each. Uploads and sizes are spread at random, so this
isn't a measurement of the owner's graph. Status reads come on top.

Segments are found by their positions, which cost what seqs cost, since the
names hold the same ranges. Merged blocks have 16, 256, ... positions and stay
below 4 MiB. "Added" keeps the small segments beside the merged ones, and
each merged one lists the names of all that it holds.
"""
import random

CHANGES, UPLOADS, SIZE, NAME = 124_000, 72_926, 230, 40
SHARES = .55, .25, .15, .05
FAN, CAP, PAGE = 16, 4 << 20, 1000
SECONDS = 0.085  # For each request, as choices-made-by-agents.md assumes


def year():
    rng = random.Random(1)
    logs = [[] for _ in SHARES]
    for i in range(UPLOADS):
        rng.choices(logs, SHARES)[0].append([365 * i / UPLOADS, 1])
    uploads = [u for log in logs for u in log]
    for _ in range(CHANGES - UPLOADS):
        rng.choice(uploads)[1] += 1
    result = []
    for log in logs:
        segments, count = [], 0
        for day, n in log:
            segments.append((count + 1, count + n, day))
            count += n
        result.append(segments)
    return result


def merged(segments):
    """The largest blocks, then the small segments after them"""
    count, at, blocks = segments[-1][1], 0, []
    while True:
        span = max((FAN ** k for k in range(1, 9) if at % FAN ** k == 0 and
                    at + FAN ** k <= count and FAN ** k * SIZE <= CAP),
                   default=0)
        if not span:
            return blocks + [s[:2] for s in segments if s[1] > at]
        blocks.append((at + 1, at + span))
        at += span


def pages(n):
    return max(1, -(-n // PAGE))


def main():
    logs = year()
    print("segments", sum(map(len, logs)), "merged",
          sum(len(merged(log)) for log in logs))
    for name, day in ("one upload", 365 - 548 / UPLOADS), \
            ("a day offline", 364), ("a week offline", 358), ("joins", -1):
        for way in "small", "merged", "added":
            lists = gets = size = 0
            for log in logs:
                had = max([s[1] for s in log if s[2] <= day], default=0)
                if had == log[-1][1]:
                    continue
                small = [s for s in log if s[1] > had]
                read = small if way == "small" else [
                    s for s in merged(log) if s[1] > had]
                listed = read if way == "merged" else small
                lists += pages(len(listed))
                gets += len(read)
                size += sum(s[1] - s[0] + 1 for s in read) * SIZE
                if way == "added":
                    ends = {s[1] for s in log}
                    size += sum(NAME * sum(s[0] <= e <= s[1] for e in ends)
                                for s in read if s[1] - s[0] >= FAN - 1)
            waits = ", ".join(f"{lists * SECONDS + gets * SECONDS / n:.0f} s"
                              f" with {n}" for n in (6, 16, 64))
            print(f"{name:15} {way:7} {lists:3} listings {gets:6} GETs "
                  f"{size / 1e6:6.2f} MB  {waits}")


if __name__ == "__main__":
    main()
