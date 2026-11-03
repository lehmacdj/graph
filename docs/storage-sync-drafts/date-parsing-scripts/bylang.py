# Attribute libHSduckling.a member sizes to languages by module name.
import sys, re, collections
data = open(sys.argv[1], 'rb').read()
pos, tot = 8, collections.Counter()
LANGS = set("AF AR BG BN CA CS DA DE EL EN ES ET FA FI FR GA HE HI HR HU ID IS IT JA KA KM KN KO LO ML MN MY NB NE NL PL PT RO RU SK SV SW TA TE TH TR UK VI ZH".split())
while pos < len(data):
    hdr = data[pos:pos+60]; pos += 60
    name = hdr[0:16].decode().strip(); size = int(hdr[48:58].decode().strip())
    body = data[pos:pos+size]; pos += size + (size & 1)
    m = re.search(rb'Duckling((?:zi[A-Za-z0-9]+)+)_', body)
    if not m: tot['?'] += size; continue
    parts = m.group(1).decode().split('zi')[1:]
    lang = next((p for p in parts if p in LANGS), None)
    key = 'EN' if lang == 'EN' else ('other-lang' if lang else 'core:' + (parts[0] if parts else '?'))
    if key.startswith('core:') and parts and parts[0] == 'Ranking' and len(parts) > 2:
        key = 'classifiers-EN' if parts[2].startswith('EN') else 'classifiers-other'
    tot[key] += size
allsz = sum(tot.values())
for k, v in tot.most_common(14): print(f"{k:22} {v/1e6:7.1f} MB {100*v/allsz:5.1f}%")
print("total", allsz/1e6)
