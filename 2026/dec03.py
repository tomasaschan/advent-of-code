#!/usr/bin/env -S uv run --script


def parse(input: str):
    lines = input.splitlines()
    m = {
        (x, y)
        for (y, line) in enumerate(lines)
        for (x, c) in enumerate(line)
        if c == "#"
    }

    X, Y = len(lines[0]), len(lines)

    return (m, X, Y)


def is_square(x, y, m, dx, dy):
    return (
        (x + dx, y - dy) in m
        and (x + dy, y + dx) in m
        and (x + dx + dy, y + dx - dy) in m
    )


def solve(m, steps_from):
    n = 0
    for x, y in m:
        for dx, dy in steps_from(x, y):
            if is_square(x, y, m, dx, dy):
                n += 1
    return n


def a(input):
    m, X, Y = parse(input)

    return solve(m, lambda x, y: ((s, 0) for s in range(1, min(X - x, Y - y))))


def b(input):
    m, X, Y = parse(input)

    return solve(
        m,
        lambda x, y: (
            (dx, dy) for dy in range(y, -1, -1) for dx in range(1, X - x + 1)
        ),
    )


def show(m, X, Y):
    print(
        "\n".join(
            "".join("#" if (x, y) in m else "." for x in range(X)) for y in range(Y)
        )
    )


if __name__ == "__main__":
    with open(0) as f:
        samples = f.read().split("\n\n")

    for sample in samples:
        print(f"a: {a(sample)}, b: {b(sample)}")
