"""A binary glTF file (.glb) looked over: its header, its JSON and its numbers, as kit/glb.fx should write them."""
import json, struct

def glb_summary(d):
    """What `d` (a .glb's bytes) holds, as a line; an AssertionError if it is not well made."""
    magic, version, total = struct.unpack("<III", d[:12])
    assert magic == 0x46546C67 and version == 2 and total == len(d), "header"
    jl, jt = struct.unpack("<II", d[12:20])
    assert jt == 0x4E4F534A and jl % 4 == 0, "JSON chunk"
    j = json.loads(d[20:20 + jl]); o = 20 + jl
    bl, bt = struct.unpack("<II", d[o:o + 8])
    assert bt == 0x004E4942 and bl % 4 == 0 and o + 8 + bl == len(d) and j["buffers"][0]["byteLength"] == bl, "binary chunk"
    b = d[o + 8:]
    vertices = triangles = 0
    for m in j["meshes"]:
        pr = m["primitives"][0]
        pa, na, ia = j["accessors"][pr["attributes"]["POSITION"]], j["accessors"][pr["attributes"]["NORMAL"]], j["accessors"][pr["indices"]]
        def numbers(a, fmt, k):
            v = j["bufferViews"][a["bufferView"]]; n = a["count"] * k
            assert v["byteLength"] == n * 4, "a view's length"
            return struct.unpack("<%d%s" % (n, fmt), b[v["byteOffset"]:v["byteOffset"] + v["byteLength"]])
        P, N, I = numbers(pa, "f", 3), numbers(na, "f", 3), numbers(ia, "I", 1)
        assert pa["count"] == na["count"] and len(I) % 3 == 0 and max(I) < pa["count"], "indices"
        for k in range(3):
            assert abs(min(P[k::3]) - pa["min"][k]) < 1e-4 and abs(max(P[k::3]) - pa["max"][k]) < 1e-4, "bounds"
        assert all(abs((N[i] ** 2 + N[i + 1] ** 2 + N[i + 2] ** 2) ** .5 - 1) < 1e-3 for i in range(0, len(N), 3)), "normals of length 1"
        # Each triangle faces the way its corners' normals do: outwards.
        for t in range(0, len(I), 3):
            A, B, C = (P[3 * I[t + i]:3 * I[t + i] + 3] for i in range(3))
            u = [B[i] - A[i] for i in range(3)]; v = [C[i] - A[i] for i in range(3)]
            w = [u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0]]
            n = [sum(N[3 * I[t + c] + i] for c in range(3)) for i in range(3)]
            assert sum(w[i] * n[i] for i in range(3)) > -1e-9, "a triangle faces inwards"
        assert len(j["materials"][pr["material"]]["pbrMetallicRoughness"]["baseColorFactor"]) == 4, "a colour"
        vertices += pa["count"]; triangles += len(I) // 3
    return "a .glb, scene %r: %d meshes, %d vertices, %d triangles" % (j["scenes"][0]["name"], len(j["meshes"]), vertices, triangles)
