from collections import Counter
import math

with open("input.txt", encoding="utf-8") as f:
    nums = map(int, f.read().split())

top3 = [val for val, _ in Counter(nums).most_common(3)]
part_1_result = math.prod(top3)

print("Part 1:", part_1_result)

