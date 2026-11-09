#!/usr/bin/env python3
"""Comptage indépendant par masques de lignes, sans construire de ROBDD."""
from collections import defaultdict


def count_knights(n):
    width_mask = (1 << n) - 1
    # Les deux dernières lignes suffisent : un cavalier ne saute pas plus loin.
    states = {(0, 0, 0): 1}
    for _ in range(n):
        next_states = defaultdict(int)
        for (previous, before_previous, count), ways in states.items():
            forbidden = ((previous << 2) | (previous >> 2) |
                         (before_previous << 1) | (before_previous >> 1))
            allowed = width_mask & ~forbidden
            row = allowed
            while True:
                total = count + row.bit_count()
                if total <= n:
                    next_states[row, previous, total] += ways
                if row == 0:
                    break
                row = (row - 1) & allowed
        states = next_states
    return sum(ways for (_, _, count), ways in states.items() if count == n)


assert [count_knights(n) for n in range(5)] == [1, 1, 6, 36, 412]
assert count_knights(8) == 379_978_716
