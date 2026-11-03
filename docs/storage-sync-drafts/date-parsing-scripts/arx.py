# Extract every member of a BSD/Darwin ar archive to unique names.
import sys, os
src, dst = sys.argv[1], sys.argv[2]
os.makedirs(dst, exist_ok=True)
data = open(src, 'rb').read()
assert data[:8] == b'!<arch>\n'
pos, i = 8, 0
while pos < len(data):
    hdr = data[pos:pos+60]; pos += 60
    name = hdr[0:16].decode().strip(); size = int(hdr[48:58].decode().strip())
    body = data[pos:pos+size]; pos += size + (size & 1)
    if name.startswith('#1/'):
        n = int(name[3:]); name = body[:n].rstrip(b'\0').decode(); body = body[n:]
    if name.startswith('__.SYMDEF'): continue
    if not body[:4] in (b'\xcf\xfa\xed\xfe',): continue
    open(os.path.join(dst, f'{i:05d}_{os.path.basename(name)}'), 'wb').write(body); i += 1
print(i, 'objects')
