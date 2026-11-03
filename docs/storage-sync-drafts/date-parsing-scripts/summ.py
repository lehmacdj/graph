import sys, json, re
for line in sys.stdin:
    m = re.match(r"\s*([\d.]+) ms  (.*?)  ->  (.*)", line)
    if not m:
        print(line.strip()); continue
    t, s, js = m.groups()
    out = []
    for e in json.loads(js):
        v = e["value"]
        if v["type"] == "value":
            out.append("[%s] %s grain=%s" % (e["body"], v["value"][:10], v["grain"]))
        else:
            fr = v.get("from", {}).get("value", "-")[:10]
            to = v.get("to", {}).get("value", "-")[:10]
            out.append("[%s] %s..%s" % (e["body"], fr, to))
    print("%-28r %5sms  %s" % (s, t, " | ".join(out) or "NO MATCH"))
