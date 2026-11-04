#!/usr/bin/env python3
"""Measure how media types and extensions show up in a node-file graph.

Read only: reads <id>.json and the first bytes of <id>.data (through
file(1)). Usage: python3 -I measure.py <graph-dir> <out.json>
"""
import collections
import json
import os
import re
import subprocess
import sys
import time
from urllib.parse import urlsplit

FILE_EXTENSIONS = "zsBuPkn5mh8F"
MIME_TYPES = "927u9Xyky2pC"
FILE_HASHES = "AhQufiPzgyRf"
IMPORT_URLS = "a0fVkm0kR7KE"
SEQUENCE_IDS = "VEfLhuTgZ88Z"
SYSTEM = "0daCJjMrQel8"
EXT_RE = re.compile(r"\.([A-Za-z0-9]{1,5})$")


def ext_of(text):
    m = EXT_RE.search(text)
    return m.group(1).lower() if m else None


def main():
    graph, out = sys.argv[1], sys.argv[2]
    started = time.monotonic()
    names = os.listdir(graph)
    data_ids = {n[:-5] for n in names if n.endswith(".data")}
    incoming = collections.defaultdict(list)
    for n in names:
        if not n.endswith(".json"):
            continue
        with open(os.path.join(graph, n), "rb") as f:
            node = json.load(f)
        for e in node.get("outgoing", []):
            incoming[e["n"]].append((node["id"], e["t"]))
    sizes = {i: os.path.getsize(os.path.join(graph, i + ".data"))
             for i in data_ids}
    r = {}
    r["data_nodes"] = len(data_ids)
    r["empty_data_files"] = sum(1 for s in sizes.values() if s == 0)
    r["typed_by_edges"] = {
        "file-extensions_children": len(
            [1 for v in incoming.values() for s, _ in v
             if s == FILE_EXTENSIONS]),
        "mime-types_children": len(
            [1 for v in incoming.values() for s, _ in v if s == MIME_TYPES]),
    }

    # sniff every data file with file(1), in batches
    ids = sorted(i for i in data_ids if sizes[i] > 0)
    mime = {}
    deadline = started + 240
    for k in range(0, len(ids), 500):
        if time.monotonic() > deadline:
            r["sniff_stopped_at_limit"] = k
            break
        batch = ids[k:k + 500]
        p = subprocess.run(
            ["file", "--brief", "--mime-type"]
            + [os.path.join(graph, i + ".data") for i in batch],
            capture_output=True, text=True, check=True)
        for i, line in zip(batch, p.stdout.splitlines()):
            mime[i] = line.strip()
    r["sniffed"] = len(mime)
    r["mime_counts"] = collections.Counter(mime.values()).most_common()

    # where each data node is reached from, and extensions implied there
    url_ext = {}
    label_ext = collections.defaultdict(set)
    reached_by = collections.Counter()
    n_urls = collections.Counter()
    no_hint = 0
    several_hints = 0
    for i in data_ids:
        kinds = set()
        exts = set()
        for src, label in incoming.get(i, []):
            if src == IMPORT_URLS:
                kinds.add("import-urls")
                n_urls[i] += 1
                e = ext_of(urlsplit(label).path)
                if e:
                    exts.add(e)
                    url_ext.setdefault(i, set()).add(e)
            elif src == FILE_HASHES:
                kinds.add("file-hashes")
            elif src == SEQUENCE_IDS:
                kinds.add("sequence-ids")
            else:
                kinds.add("other")
                e = ext_of(label)
                if e:
                    exts.add(e)
                    label_ext[i].add(e)
        reached_by[",".join(sorted(kinds)) or "nothing"] += 1
        if not exts:
            no_hint += 1
        if len(exts) > 1:
            several_hints += 1
    r["reached_by"] = reached_by.most_common()
    r["nodes_with_url"] = len(n_urls)
    r["nodes_with_several_urls"] = sum(1 for c in n_urls.values() if c > 1)
    r["nodes_with_url_extension"] = len(url_ext)
    r["nodes_with_filename_like_label"] = len(label_ext)
    r["nodes_without_extension_hint"] = no_hint
    r["nodes_with_several_extension_hints"] = several_hints
    r["several_hint_examples"] = [
        (i, sorted(url_ext.get(i, set()) | label_ext.get(i, set())), mime.get(i))
        for i in data_ids
        if len(url_ext.get(i, set()) | label_ext.get(i, set())) > 1][:15]

    # does the URL's extension agree with the content?
    agree = {"jpg": {"image/jpeg"}, "jpeg": {"image/jpeg"},
             "png": {"image/png"}, "gif": {"image/gif"},
             "webp": {"image/webp"}, "mp4": {"video/mp4"},
             "webm": {"video/webm"}, "jfif": {"image/jpeg"}}
    pairs = collections.Counter()
    mismatch = collections.Counter()
    for i, es in url_ext.items():
        for e in es:
            m = mime.get(i)
            pairs[(e, m)] += 1
            if e in agree and m not in agree[e]:
                mismatch[(e, m)] += 1
    r["url_ext_vs_content"] = [(f"{e} -> {m}", c)
                               for (e, m), c in pairs.most_common(40)]
    r["url_ext_mismatch_total"] = sum(mismatch.values())
    r["url_ext_mismatch"] = [(f"{e} -> {m}", c)
                             for (e, m), c in mismatch.most_common(20)]
    r["label_ext_counts"] = collections.Counter(
        e for es in label_ext.values() for e in es).most_common(20)

    # small text data: likely notes or labels rather than files
    text = [i for i, m in mime.items() if m.startswith("text/")]
    r["text_nodes"] = len(text)
    r["text_nodes_at_most_1KiB"] = sum(1 for i in text if sizes[i] <= 1024)
    r["seconds"] = round(time.monotonic() - started, 1)
    with open(out, "w") as f:
        json.dump(r, f, indent=1)


main()
