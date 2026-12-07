#!/usr/bin/env -S uv run --script

import itertools
import collections


def works(barcode: str, n: int):
    chunks = list(itertools.batched(barcode, n))
    columns = list(
        map(lambda chunk: (*filter(None, chunk),), itertools.zip_longest(*chunks))
    )

    for col in columns:
        if len(set(col) - {"?"}) > 1:
            return False

    return True


def shortest(barcode: str):
    for n in range(len(barcode)):
        if works(barcode, n + 1):
            return n + 1


def a(barcodes: list[str]):
    return sum(map(shortest, barcodes))


def b(barcodes: list[str]):
    return shortest("".join(barcodes))


with open(0) as f:
    input = f.read().splitlines()

print(f"a: {a(input)}")
print(f"b: {b(input)}")
