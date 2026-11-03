# Retag Mach-O arm64 object files in an ar archive from macOS to another
# Apple platform by patching LC_BUILD_VERSION / LC_VERSION_MIN_* in place.
# usage: retag.py in.a out.a PLATFORM(2=ios,7=iossim) MINOS(e.g. 17.0)
import sys, struct
src, dst, plat, minos = sys.argv[1], sys.argv[2], int(sys.argv[3]), sys.argv[4]
maj, mnr = (int(x) for x in minos.split('.'))
ver = (maj << 16) | (mnr << 8)
data = bytearray(open(src, 'rb').read())
stats = {'build_version': 0, 'version_min': 0, 'none': 0, 'objs': 0}
def patch(off):
    magic, cpu, sub, ftype, ncmds, size, flags, _ = struct.unpack_from('<IiiIIIII', data, off)
    if magic != 0xfeedfacf: return
    stats['objs'] += 1
    p, found = off + 32, False
    for _ in range(ncmds):
        cmd, cmdsize = struct.unpack_from('<II', data, p)
        if cmd == 0x32:  # LC_BUILD_VERSION: platform, minos, sdk
            struct.pack_into('<II', data, p + 8, plat, ver)
            stats['build_version'] += 1; found = True
        elif cmd in (0x24, 0x25, 0x2f, 0x30):  # LC_VERSION_MIN_*
            # replace with LC_BUILD_VERSION needs more room; same size (16)
            # is too small (24), so use VERSION_MIN_IPHONEOS for ios only
            struct.pack_into('<III', data, p, 0x25, 16, ver)
            stats['version_min'] += 1; found = True
        p += cmdsize
    if not found: stats['none'] += 1
pos = 8
while pos < len(data):
    hdr = data[pos:pos+60]; pos += 60
    name = hdr[0:16].decode().strip(); size = int(hdr[48:58].decode().strip())
    body = pos
    if name.startswith('#1/'): body += int(name[3:])
    patch(body)
    pos += size + (size & 1)
open(dst, 'wb').write(data)
print(stats)
