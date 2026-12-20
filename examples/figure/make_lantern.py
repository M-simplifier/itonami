"""Rebuild the original Itonami lantern figure with the Python standard library."""

from collections import defaultdict
from math import cos, pi, radians, sin, sqrt
import json
from pathlib import Path
import struct


SIDES = 8
PIVOT = 0.8
COLORS = [
    ("Patina", [0.052, 0.245, 0.205, 1], 0.45, 0.38, [0, 0, 0]),
    ("Brass", [0.71, 0.365, 0.115, 1], 0.70, 0.30, [0, 0, 0]),
    ("Paper glow", [1.0, 0.785, 0.37, 1], 0.0, 0.65, [0.21, 0.11, 0.025]),
    ("Ink enamel", [0.023, 0.050, 0.055, 1], 0.1, 0.38, [0, 0, 0]),
]


def minus(a, b):
    return tuple(x - y for x, y in zip(a, b))


def unit_normal(a, b, c):
    x, y, z = minus(b, a)
    u, v, w = minus(c, a)
    cross = (y * w - z * v, z * u - x * w, x * v - y * u)
    length = sqrt(sum(component**2 for component in cross))
    return tuple(component / length for component in cross)


def make_geometry():
    parts = defaultdict(lambda: {"vertices": [], "indices": []})

    def face(material, corners):
        part = parts[material]
        base = len(part["vertices"])
        normal = unit_normal(*(corner[0] for corner in corners[:3]))
        part["vertices"].extend((position, normal, weight) for position, weight in corners)
        for i in range(1, len(corners) - 1):
            part["indices"].extend((base, base + i, base + i + 1))

    def shell(material, sections):
        rings = []
        for y, rx, rz, hinge_weight in sections:
            ring = []
            for i in range(SIDES):
                theta = (i + 0.5) * 2 * pi / SIDES
                ring.append(((rx * cos(theta), y, rz * sin(theta)), hinge_weight))
            rings.append(ring)
        face(material, rings[0])
        for low, high in zip(rings, rings[1:]):
            for i in range(SIDES):
                j = (i + 1) % SIDES
                face(material, [low[i], high[i], high[j], low[j]])
        face(material, list(reversed(rings[-1])))

    def panel(material, outline, depth):
        face(material, [((x, y, depth), 0) for x, y in outline])

    shell(3, [(0, 0.26, 0.20, 0), (0.045, 0.33, 0.26, 0), (0.12, 0.33, 0.26, 0)])
    shell(1, [(0.12, 0.33, 0.26, 0), (0.14, 0.37, 0.295, 0), (0.18, 0.37, 0.295, 0), (0.21, 0.32, 0.255, 0)])
    shell(0, [(0.20, 0.30, 0.24, 0), (0.30, 0.395, 0.32, 0), (0.60, 0.35, 0.285, 0), (0.72, 0.22, 0.19, 0)])
    panel(1, [(-0.13, 0.38), (0.13, 0.38), (0.17, 0.50), (0.13, 0.60), (-0.13, 0.60), (-0.17, 0.50)], 0.305)
    panel(2, [(-0.108, 0.401), (0.108, 0.401), (0.143, 0.50), (0.108, 0.579), (-0.108, 0.579), (-0.143, 0.50)], 0.309)
    for x in (-0.054, 0.054):
        panel(3, [(x - 0.015, 0.475), (x + 0.015, 0.475), (x + 0.015, 0.524), (x - 0.015, 0.524)], 0.313)

    shell(3, [(0.69, 0.205, 0.176, 0), (0.76, 0.205, 0.176, 0.25), (0.85, 0.215, 0.186, 0.75), (0.91, 0.232, 0.190, 1)])
    shell(1, [(0.878, 0.225, 0.19, 1), (0.93, 0.26, 0.218, 1), (0.965, 0.26, 0.218, 1)])
    shell(2, [(0.955, 0.23, 0.19, 1), (1.03, 0.285, 0.225, 1), (1.25, 0.245, 0.207, 1), (1.30, 0.20, 0.178, 1)])
    shell(0, [(1.24, 0.22, 0.19, 1), (1.28, 0.36, 0.287, 1), (1.335, 0.36, 0.287, 1), (1.39, 0.265, 0.217, 1), (1.515, 0.1, 0.086, 1)])
    shell(1, [(1.50, 0.083, 0.076, 1), (1.552, 0.10, 0.09, 1), (1.607, 0.047, 0.042, 1), (1.635, 0.016, 0.014, 1)])
    return parts


def encode_figure():
    binary = bytearray()
    views = []
    accessors = []

    def view(encoded, **properties):
        binary.extend(b"\0" * (-len(binary) % 4))
        views.append({"buffer": 0, "byteOffset": len(binary), "byteLength": len(encoded), **properties})
        binary.extend(encoded)
        return len(views) - 1

    def accessor(source, component, shape, count, **properties):
        accessors.append({
            "bufferView": source,
            "componentType": component,
            "type": shape,
            "count": count,
            **properties,
        })
        return len(accessors) - 1

    def floats(values, shape, **properties):
        rows = [tuple(row) for row in values]
        packed = b"".join(struct.pack(f"<{len(row)}f", *row) for row in rows)
        return accessor(view(packed), 5126, shape, len(rows), **properties)

    primitives = []
    for material, part in sorted(make_geometry().items()):
        vertices = part["vertices"]
        indices = part["indices"]
        stream = b"".join(struct.pack("<6f", *p, *n) for p, n, _ in vertices)
        interleaved = view(stream, byteStride=24, target=34962)
        axes = list(zip(*(p for p, _, _ in vertices)))
        position = accessor(interleaved, 5126, "VEC3", len(vertices), min=[min(a) for a in axes], max=[max(a) for a in axes])
        normal = accessor(interleaved, 5126, "VEC3", len(vertices), byteOffset=12)
        hinge_weights = [round(255 * amount) for _, _, amount in vertices]
        joints = view(bytes(component for amount in hinge_weights for component in (0, int(amount > 0), 0, 0)), target=34962)
        weights = view(bytes(component for amount in hinge_weights for component in (255 - amount, amount, 0, 0)), target=34962)
        index_stream = view(struct.pack(f"<{len(indices)}H", *indices), target=34963)
        primitives.append({
            "attributes": {
                "POSITION": position,
                "NORMAL": normal,
                "JOINTS_0": accessor(joints, 5121, "VEC4", len(vertices)),
                "WEIGHTS_0": accessor(weights, 5121, "VEC4", len(vertices), normalized=True),
            },
            "indices": accessor(index_stream, 5123, "SCALAR", len(indices), min=[min(indices)], max=[max(indices)]),
            "material": material,
        })

    def inverse_translation(y):
        return [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, -y, 0, 1]

    def time_accessor(times):
        return floats([(time,) for time in times], "SCALAR", min=[min(times)], max=[max(times)])

    inverse_bind = floats([inverse_translation(0), inverse_translation(PIVOT)], "MAT4")
    times_rotation = time_accessor([0, 0.5, 1, 1.5, 2])
    angles = [radians(angle) / 2 for angle in (0, -35, 0, 32, 0)]
    rotations = floats([(0, 0, sin(angle), cos(angle)) for angle in angles], "VEC4")
    times_lift = time_accessor([0, 0.75, 1.5, 2])
    lifts = floats([(0, height, 0) for height in (0, 0.08, 0, 0)], "VEC3")

    materials = [
        {
            "name": name,
            "pbrMetallicRoughness": {
                "baseColorFactor": color,
                "metallicFactor": metal,
                "roughnessFactor": roughness,
            },
            "emissiveFactor": emissive,
        }
        for name, color, metal, roughness, emissive in COLORS
    ]
    document = {
        "asset": {"version": "2.0", "generator": "Itonami lantern example"},
        "scene": 0,
        "scenes": [{"name": "The lantern", "nodes": [0, 2]}],
        "nodes": [
            {"name": "Root", "children": [1]},
            {"name": "Hinge", "translation": [0, PIVOT, 0]},
            {"name": "Lantern", "mesh": 0, "skin": 0},
        ],
        "meshes": [{"name": "Lantern shell", "primitives": primitives}],
        "materials": materials,
        "skins": [{"name": "Lantern rig", "skeleton": 0, "joints": [0, 1], "inverseBindMatrices": inverse_bind}],
        "animations": [{
            "name": "Signal",
            "samplers": [
                {"input": times_rotation, "output": rotations, "interpolation": "LINEAR"},
                {"input": times_lift, "output": lifts, "interpolation": "STEP"},
            ],
            "channels": [
                {"sampler": 0, "target": {"node": 1, "path": "rotation"}},
                {"sampler": 1, "target": {"node": 0, "path": "translation"}},
            ],
        }],
        "buffers": [{"byteLength": len(binary)}],
        "bufferViews": views,
        "accessors": accessors,
    }

    def chunk(tag, payload, pad):
        padded = payload + pad * (-len(payload) % 4)
        return struct.pack("<I4s", len(padded), tag) + padded

    chunks = chunk(b"JSON", json.dumps(document, separators=(",", ":")).encode("utf-8"), b" ")
    chunks += chunk(b"BIN\0", binary, b"\0")
    return struct.pack("<4sII", b"glTF", 2, 12 + len(chunks)) + chunks


if __name__ == "__main__":
    Path(__file__).with_name("lantern.glb").write_bytes(encode_figure())
