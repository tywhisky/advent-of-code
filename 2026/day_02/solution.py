COLORS = "roygbv"
pos_map = {c: i for i, c in enumerate(COLORS)}

with open("input.txt", encoding="utf-8") as f:
    program = f.read().strip()

cur = 0 
total = 0

for ch in program:
    nxt = pos_map[ch]
    step = (nxt - cur - 1) % 6 + 1
    total += step
    cur = nxt

print(total)

from collections import Counter

COLORS = "roygbv"
pos_map = {c: i for i, c in enumerate(COLORS)}


def step_dist(cur: int, nxt: int) -> int:
    return (nxt - cur - 1) % 6 + 1


with open("input.txt", encoding="utf-8") as f:
    program = f.read().strip()

counts = Counter(pos_map[ch] for ch in program)
cur = 0  # 起点在 'r'
total = 0

for _ in range(len(program)):
    best_nxt = max(
        (nxt for nxt, cnt in counts.items() if cnt > 0),
        key=lambda nxt: step_dist(cur, nxt),
    )
    total += step_dist(cur, best_nxt)
    counts[best_nxt] -= 1
    cur = best_nxt

print("Part 2:", total)
