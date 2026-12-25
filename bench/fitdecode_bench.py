"""Times fitdecode on the files named on the command line."""

import sys
import time

import fitdecode

names = sys.argv[1:]
total = 0
for name in names:
    with open(name, "rb") as f:
        total += len(f.read())
start = time.perf_counter()
for name in names:
    with fitdecode.FitReader(name) as reader:
        for frame in reader:
            pass
taken = time.perf_counter() - start
print("fitdecode, one pass: %.3f s, %.1f MB/s" % (taken, total / taken / 1e6))
