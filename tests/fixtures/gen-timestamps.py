# Generator for timestamps.txt: msgpack-python's encoding of ext -1 timestamps.
# Run: uv run --with msgpack python tests/fixtures/gen-timestamps.py > tests/fixtures/timestamps.txt
import msgpack
from msgpack import Timestamp

cases = [(0, 0), (1, 0), (2**32 - 1, 0), (2**32, 0), (1, 1), (2**34 - 1, 999999999),
         (2**34, 0), (-1, 0), (-1, 500000000), (-(2**40), 0), (-86400 * 365, 0),
         (2**63 - 1, 999999999), (-(2**63), 0)]
print(f"# msgpack-python {msgpack.version}: seconds nanoseconds hex")
for s, ns in cases:
    print(s, ns, msgpack.packb(Timestamp(s, ns)).hex())
