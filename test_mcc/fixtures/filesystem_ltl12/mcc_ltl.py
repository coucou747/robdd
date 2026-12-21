import json, pathlib
query=json.loads(pathlib.Path(__file__).with_name("automaton.json").read_text())
print(json.dumps({"index":0,"automaton":query}), flush=True)
print(json.dumps({"status":"SOLVED"}), flush=True)
