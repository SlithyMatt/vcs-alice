"""Read and write the simple RGB PNGs that sim.py makes."""
import struct, zlib


def load(fn):
    """Rows of 160 (r, g, b) pixels from a sim.py frame (2 PNG pixels each)."""
    d = open(fn, 'rb').read()
    i = 8
    idat = b''
    while i < len(d):
        n = struct.unpack('>I', d[i:i + 4])[0]
        t = d[i + 4:i + 8]
        if t == b'IHDR':
            w, h = struct.unpack('>II', d[i + 8:i + 16])
        if t == b'IDAT':
            idat += d[i + 8:i + 8 + n]
        i += 12 + n
    raw = zlib.decompress(idat)
    stride = w * 3 + 1
    return [[tuple(raw[r * stride + 1 + j * 6:r * stride + 4 + j * 6]) for j in range(160)]
            for r in range(h)]


def save(fn, rows, sx=1, sy=1):
    """Write rows of (r, g, b) pixels, scaled sx by sy."""
    w = len(rows[0]) * sx
    raw = b''.join(b'\x00' + bytes(v for p in r for _ in range(sx) for v in p)
                   for r in rows for _ in range(sy))
    def chunk(t, d):
        return struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d))
    open(fn, 'wb').write(b'\x89PNG\r\n\x1a\n'
                         + chunk(b'IHDR', struct.pack('>IIBBBBB', w, len(rows) * sy, 8, 2, 0, 0, 0))
                         + chunk(b'IDAT', zlib.compress(raw)) + chunk(b'IEND', b''))
