import json, struct, sys
b = open(sys.argv[1], "rb").read(); n = struct.unpack("<I", b[12:16])[0]; g = json.loads(b[20:20 + n])
print("nodes", len(g["nodes"]), "meshes", len(g.get("meshes", [])), "skins", len(g.get("skins", [])))
for a in g.get("animations", []):
    acc = g["accessors"][a["samplers"][0]["input"]]
    print("animation", a["name"], "channels", len(a["channels"]), "keys", acc["count"], "duration_s", round(acc["max"][0], 3))
print("joint names", [g["nodes"][i]["name"] for i in g["skins"][0]["joints"]] if g.get("skins") else [n["name"] for n in g["nodes"]][:20])
