import re

PATTERN_COORDINATE = r"([A-Z]+) is at (\d+),(\d+)"
PATTERN_MOVE       = r"([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)"
PATTERN_BETWEEN    = r"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"

references = set()

with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        match = re.search(PATTERN_COORDINATE, line)
        if match:
            references.add(match.group(1))
        match = re.search(PATTERN_MOVE, line)
        if match:
            references.add(match.group(1))
            references.add(match.group(4))
        match = re.search(PATTERN_BETWEEN, line)
        if match:
            references.add(match.group(1))
            references.add(match.group(2))
            references.add(match.group(3))

references = list(references)
references.sort()

# print(references)
# print(len(references))

locations = "(\n"
for reference in references:
    locations += reference + ",\n"
locations += ")"

# print(locations)

row = 0
with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        row += 1
        match = re.search(PATTERN_COORDINATE, line)
        if match:
            print(f"      -- {line.strip()}")
            print(f"      Input ({row}, {match.group(1)}) := 1.0;")
            print(f"      Input ({row}, COORD_X) := {match.group(2)}.0;")
            print(f"      Input ({row}, COORD_Y) := {match.group(3)}.0;")

        match = re.search(PATTERN_MOVE, line)
        if match:
            print(f"      -- {line.strip()}")
            print(f"      Input ({row}, {match.group(1)}) := 1.0;")
            print(f"      Input ({row}, {match.group(4)}) := -1.0;")
            print(f"      Input ({row}, COORD_X) := {match.group(2)}.0;")
            print(f"      Input ({row}, COORD_Y) := {match.group(3)}.0;")
        match = re.search(PATTERN_BETWEEN, line)
        if match:
            print(f"      -- {line.strip()}")
            print(f"      Input ({row}, {match.group(1)}) := 2.0;")
            print(f"      Input ({row}, {match.group(2)}) := -1.0;")
            print(f"      Input ({row}, {match.group(3)}) := -1.0;")
            print(f"      Input ({row}, COORD_X) := 0.0;")
            print(f"      Input ({row}, COORD_Y) := 0.0;")
