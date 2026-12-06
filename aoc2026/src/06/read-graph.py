
vertices = []
edges = []

with open("input.txt", "r", encoding="utf-8") as file:
    for line in file:
        parts = line.split("-")
        left = parts[0].strip()

        if left not in vertices:
            vertices.append(left)

        for right in parts[1].split(","):
            right = right.strip()
            if right not in vertices:
                vertices.append(right)
            edges.append([left, right])

print("-------------------------")
print(f"{len(vertices)} vertices")

max_vertex = 0
for v in vertices:
    if int(v) > max_vertex:
        max_vertex = int(v)

print(f"max: {max_vertex}")

with open("vertexes.txt", "w", encoding="utf-8") as file:
    for v in vertices:
        file.write(f"{v}\n")

print("-------------------------")
print(f"{len(edges)} edges")

with open("edges.txt", "w", encoding="utf-8") as file:
    for e in edges:
        file.write(f"{e[0]}-{e[1]}\n")

neighbors = {}

for edge in edges:
    v1 = edge[0]
    v2 = edge[1]

    if v1 not in neighbors:
        neighbors[v1] = []
    if v2 not in neighbors:
        neighbors[v2] = []
    
    if v2 not in neighbors[v1]:
        neighbors[v1].append(v2)
    if v1 not in neighbors[v2]:
        neighbors[v2].append(v1)

print("-------------------------")
print("Outer vertices:")

for v in neighbors:
    if len(neighbors[v]) == 2:
        print(f" - {v}")
