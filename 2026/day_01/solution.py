from collections import Counter
import math

with open("input.txt", encoding="utf-8") as f:
    lines = f.read().split()
    nums = map(int, lines)

top3 = [val for val, _ in Counter(nums).most_common(3)]
part_1_result = math.prod(top3)

print("Part 1:", part_1_result)


counting = dict()
for val in lines:
    if counting.get(int(val)) != None:
        counting[int(val)] += 1
    else:
        counting[int(val)] = 1


s = dict(sorted(counting.items(), key=lambda item: item[1], reverse=False))


print("Part 2:", math.prod(list(s)[:3]))
