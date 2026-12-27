import csv, sys
import bartmachine as bm
ref = sys.argv[1]
rows = list(csv.DictReader(open(f"{ref}/data.csv")))
X = {"x1": [float(r["x1"]) if r["x1"] else None for r in rows], "x2": [float(r["x2"]) for r in rows], "group": [r["group"] for r in rows]}
want = [float(r["mean"]) for r in csv.DictReader(open(f"{ref}/predictions.csv"))]
model = bm.bart_machine_load(f"{ref}/model.bart")
got = model.predict(X).tolist()
print("python", bm.__file__, "equal:", got == want, len(got))
sys.exit(0 if got == want else 1)
