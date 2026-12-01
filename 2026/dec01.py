#!/usr/bin/env -S uv run --script

from collections import defaultdict
import sys

def parse():
    return [line.strip() for line in sys.stdin.readlines() if line.strip()]

def order_by_counts(input):
    counts = defaultdict(lambda: 0)

    for line in input:
        counts[int(line)] +=1

    return [
        k
        for (k, _)
        in sorted(counts.items(), key=lambda kv: kv[1], reverse=True)
    ]


def a(input):
    ordered = order_by_counts(input)
    result = 1
    for id in ordered[:3]:
        result *= id

    return result

def b(input):
    ordered = order_by_counts(input)
    result = 1
    for id in ordered[-3:]:
        result *= id

    return result

def main():
    input = parse()
    print(f"a: {a(input)}")
    print(f"b: {b(input)}")

if __name__ == "__main__":
    main()
