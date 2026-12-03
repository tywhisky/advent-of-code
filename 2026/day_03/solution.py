with open("input.txt", encoding="utf-8") as f:
    grid = [line.strip() for line in f if line.strip()]

rows = len(grid)
cols = len(grid[0]) if rows else 0

trees = {
    (r, c)
    for r in range(rows)
    for c in range(cols)
    if grid[r][c] == "#"
}

row_cols = [[] for _ in range(rows)]
for r, c in trees:
    row_cols[r].append(c)

ans = 0
for r in range(rows):
    cs = sorted(row_cols[r])
    n = len(cs)
    for i in range(n):
        c1 = cs[i]
        for j in range(i + 1, n):
            c2 = cs[j]
            d = c2 - c1
            if (r + d, c1) in trees and (r + d, c2) in trees:
                ans += 1

print(ans)


with open("input.txt", encoding="utf-8") as f:
    grid = [line.strip() for line in f if line.strip()]

trees = [
    (r, c)
    for r, row in enumerate(grid)
    for c, ch in enumerate(row)
    if ch == "#"
]
tree_set = set(trees)

count = 0
for r1, c1 in trees:
    for r2, c2 in trees:
        if (r1, c1) == (r2, c2):
            continue
        dr = r2 - r1
        dc = c2 - c1
        p3 = (r2 + dc, c2 - dr)
        p4 = (r1 + dc, c1 - dr)
        if p3 in tree_set and p4 in tree_set:
            count += 1

print("Part 2:", count // 4)
