"""Cells for the enlarged third reading: the lines with a failed check in solved_VOL.json. Usage: python3 27_recheck_list.py WORKDIR VOL > jobs"""
import json, sys
W, v = sys.argv[1:3]; B = {(b["page"], b["y"]): None for b in json.load(open(f"{W}/blocks_{v}.json"))}; n = {}; ix = {}
for b in json.load(open(f"{W}/blocks_{v}.json")): ix[b["page"], b["y"]] = n.get(b["page"], 0); n[b["page"]] = n.get(b["page"], 0) + 1
want = set()
for o in json.load(open(f"{W}/solved_{v}.json")):
    for f in o["flags"]:
        ls = {("R", 3), ("R", 2)} if f.startswith("women") else {("R", 2)} if f.startswith("seats") else {("L", 0), ("L", 1), ("R", 0), ("R", 1)}
        for side, k in ls:
            i = 0 if side == "L" else 1
            if o["pages"][i]: want.add((o["pages"][i], ix[o["pages"][i], o["y"][i]], k))
for l in open(f"{W}/alljobs_{v}.tsv"):
    q = l.split("\t")
    if (int(q[1]), int(q[2]), int(q[3])) in want: print(l.rstrip("\n"))
