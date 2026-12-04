#!/usr/bin/env -S uv run --script

import itertools

waypoints = "roygbv"

def distance(program):
    wps = waypoints*2

    current = "r"
    distance = 0

    for instruction in program:
        start = wps.find(current)
        end = wps.find(str(instruction), start +1)
        distance += end-start
        current = str(instruction)

    return distance

def rearrange(program):
    counts = {k: len(list(g)) for (k,g) in itertools.groupby(sorted(program))}
    wps = list(reversed(waypoints))
    wps = [wps[-1], *wps[:-1]]

    rearranged = ""
    for wp in wps:
        rearranged += counts.get(wp, 0) * wp

    return rearranged

def a(program):
    return distance(program)

def b(program):
    return distance(rearrange(program))

if __name__ == "__main__":
    for line in open(0):
        program = line.strip()

        print(f"a: {a(program)}, b: {b(program)}")
